(ns molsketch-cljs.brackets
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def shapes #{:square :round :curly})

(defn pair [shape [ax ay] [bx by]]
  (let [left (min ax bx) right (max ax bx) top (min ay by) bottom (max ay by)
        lip (/ (- bottom top) (if (= shape :square) 12 6))
        base {:kind :bracket :bracket-type shape}]
    [(assoc base :from [left bottom] :to [left top] :lip [lip 0])
     (assoc base :from [right top] :to [right bottom] :lip [(- lip) 0])]))

(defn add-pair [document shape from to style]
  (when (and (shapes shape) (every? #(> (abs %) 1e-6) (v/displacement from to)))
    (let [id (m/next-id document)
          ids [id (inc id)]
          items (set (map #(vector :objects %) ids))
          marks (map #(cond-> % (seq style) (assoc :style style)) (pair shape from to))]
      (m/group-items (update document :objects into (map vector ids marks)) items))))

(defn selected-pair [document selection]
  (let [items (sort (m/expand-selection document selection))
        marks (map #(get-in document %) items)]
    (when (and (= 2 (count items))
               (every? #(and (= :bracket (:kind %)) (nil? (:bracket-members %))) marks))
      (let [[first-mark second-mark] marks
            [dx dy :as down] (v/normalize (v/displacement (:to first-mark) (:from first-mark)) 1)
            across [dy (- dx)]
            other-axis (v/displacement (:to second-mark) (:from second-mark))
            [first-lip second-lip :as lips] (mapv #(v/inner-product across (:lip %)) marks)
            separation (v/inner-product across (v/displacement (:from first-mark) (:from second-mark)))
            project (fn [point] [(v/inner-product across point) (v/inner-product down point)])
            [l t r b :as box] (v/points-box (map project (mapcat (juxt :from :to) marks)))]
        (when (and (> (- r l) 1e-6) (> (- b t) 1e-6)
                   (pos? (* separation first-lip)) (neg? (* separation second-lip))
                   (< (abs (v/inner-product across other-axis)) (* 0.001 (v/len other-axis))))
          {:items items :axes [across down] :box box :lip-width (reduce + (map abs lips))})))))

(defn annotation-end [{:keys [from to]}]
  (first (sort-by (juxt second (comp - first)) [from to])))

(defn stretch-pair [document {:keys [items axes]} factors pivot]
  (let [stretch (fn [p]
                  (let [delta (v/displacement pivot p)]
                    (reduce v/translate pivot
                            (map (fn [axis factor] (v/scale axis (* factor (v/inner-product axis delta))))
                                 axes factors))))]
    (if (every? #(= 1 %) factors) document
      (reduce #(update-in %1 %2
                          (fn [mark]
                            (let [stretched (-> mark (update :from stretch) (update :to stretch))]
                              (cond-> stretched
                                (:annotation-pos mark)
                                (update :annotation-pos v/translate
                                        (v/displacement (annotation-end mark) (annotation-end stretched)))))))
              document items))))

(defn geometry [{:keys [from to bracket-type lip]}]
  (let [axis (v/displacement from to)
        point (fn [along across] (v/translate from (v/translate (v/scale axis along) (v/scale lip across))))
        a (point 0 1)
        b (point 1 1)]
    (case bracket-type
      :square {:polyline [a from to b]}
      :round {:curves [[a (point 0.24 -0.34) (point 0.76 -0.34) b]]}
      :curly {:curves [[a (point 0 0.50) (point 0.12 0.50) (point 0.25 0.50)]
                        [(point 0.25 0.50) (point 0.38 0.50) (point 0.49 0.50) (point 0.5 0)]
                        [(point 0.5 0) (point 0.51 0.50) (point 0.62 0.50) (point 0.75 0.50)]
                        [(point 0.75 0.50) (point 0.88 0.50) (point 1 0.50) b]]})))

(defn outline [{:keys [polyline curves]}]
  (or polyline (curves/bounds-points curves)))

(defn label-position [{:keys [from to lip]}]
  (let [[x y] (last (sort-by (juxt second first) [from to]))
        clearance (max 1.5 (* 0.55 (v/len lip)))]
    [(+ x clearance (max 0 (first lip))) (+ y clearance)]))

(defn- annotation-owner [document [_ id :as item]]
  (let [{:keys [bracket-peers]} (get-in document item)
        groups (:groups document)
        parents (groups/parent-index groups)
        siblings (get-in groups [(second (parents item))])
        ids (or (seq bracket-peers)
                (when (and (= 2 (count siblings))
                           (every? #(= :bracket (:kind (get-in document %))) siblings))
                  (map second siblings))
                [id])
        marks (:objects document)]
    (last (sort-by (fn [id]
                     (let [{:keys [from to bracket-charge transition-state?]} (marks id)]
                       [(boolean (or bracket-charge transition-state?)) (+ (first from) (first to)) id]))
                   ids))))

(defn annotation-targets [document items]
  (into #{} (keep (fn [[kind :as item]]
                    (when (and (= :objects kind) (= :bracket (:kind (get-in document item))))
                      (annotation-owner document item))))
        items))

(defn- clear-unused-position [mark]
  (if (or (:bracket-charge mark) (:transition-state? mark)) mark (dissoc mark :annotation-pos)))

(defn adjust-charge [document id delta]
  (update-in document [:objects id]
             (fn [mark]
               (let [charge (max -999 (min 999 (+ (:bracket-charge mark 0) delta)))]
                 (if (zero? charge) (clear-unused-position (dissoc mark :bracket-charge))
                   (assoc mark :bracket-charge charge))))))

(defn toggle-transition-state [document id]
  (update-in document [:objects id]
             #(if (:transition-state? %) (clear-unused-position (dissoc % :transition-state?))
                (assoc % :transition-state? true))))

(defn annotation-text [{:keys [bracket-charge transition-state?]}]
  (let [charge (when bracket-charge (str (when (> (abs bracket-charge) 1) (abs bracket-charge))
                                        (if (pos? bracket-charge) "+" "−")))]
    (str (when transition-state? "‡") (when (and transition-state? charge) " ") charge)))
