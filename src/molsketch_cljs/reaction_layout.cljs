(ns molsketch-cljs.reaction-layout
  "Lay out a linked sequence from its painted bounds and existing reaction roles."
  (:require [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(defn atom-items [document atoms]
  (let [ids (set atoms)]
    (when-not (and (seq ids) (every? (:nodes document) ids) (= ids (m/component document (first atoms))))
      (throw (ex-info "Arrange complete connected molecules in each reaction role" {})))
    (into (set (map #(vector :nodes %) ids)) (m/attached-bracket-items document ids))))

(defn object-items [id] #{[:objects id]})

(defn condition-items [document {:keys [atoms object]}]
  (if (seq atoms)
    (atom-items document atoms)
    (do
      (when-not (#{:text :plus} (get-in document [:objects object :kind]))
        (throw (ex-info "Use captions or molecules for reaction conditions" {})))
      (object-items object))))

(defn appearance [document items]
  (let [[l t r b :as box] (arrange/bounds document items)]
    {:items items :box box :center (arrange/center box) :width (- r l) :height (- b t)}))

(defn row [document items gap]
  (let [elements (mapv #(appearance document %) items)]
    {:elements elements
     :width (+ (reduce + (map :width elements)) (* gap (max 0 (dec (count elements)))))
     :height (reduce max 0 (map :height elements))
     :gap gap}))

(defn move-items [document items delta]
  (if (every? #(< (abs %) 1e-8) delta)
    document
    (m/transform-selection document items #(v/translate % delta))))

(defn place-row [document {:keys [elements gap]} x y]
  (first
   (reduce (fn [[document cursor] {:keys [items box center width]}]
             [(move-items document items [(- cursor (first box)) (- y (second center))])
              (+ cursor width gap)])
           [document x] elements)))

(defn sort-in-place [document items]
  (sort-by (fn [entry]
             (conj (arrange/center (arrange/bounds document entry)) (first (sort entry)))) items))

(defn lane-items [document molecules pluses]
  (let [molecules (vec (sort-in-place document (map #(atom-items document %) molecules)))
        centers (map #(first (arrange/center (arrange/bounds document %))) molecules)
        gaps (mapv (fn [[a b]] (/ (+ a b) 2)) (partition 2 1 centers))
        markers (sort-in-place document (map object-items pluses))]
    (when (> (count markers) (count gaps))
      (throw (ex-info "Put linked plus signs between the molecules on the same side of their arrow" {})))
    (let [at (reduce (fn [at marker]
                       (let [x (first (arrange/center (arrange/bounds document marker)))
                             gap (first (sort-by #(abs (- x (gaps %))) (remove at (range (count gaps)))))]
                         (assoc at gap marker))) {} markers)]
      (into [] (mapcat (fn [[index mol]] (cond-> [mol] (at index) (conj (at index)))))
            (map-indexed vector molecules)))))

(defn plus-lanes [document steps]
  (reduce (fn [lanes [index step]]
            (let [{:keys [from to]} (get-in document [:objects (first (:arrows step))])
                  axis (v/displacement from to)
                  center (v/scale (v/translate from to) 0.5)]
              (reduce (fn [lanes id]
                        (let [items (object-items id)
                              point (arrange/center (arrange/bounds document items))
                              lane (if (neg? (v/inner-product axis (v/displacement center point))) index (inc index))]
                          (when-not (reactions/plus-sign? (get-in document [:objects id]))
                            (throw (ex-info "Use plus signs for separators between molecules" {})))
                          (update lanes lane (fnil conj #{}) id)))
                      lanes (:pluses step))))
          {} (map-indexed vector steps)))

(defn distinct-artwork! [rows arrows]
  (let [items (concat (mapcat :items (mapcat :elements rows)) (map #(vector :objects %) arrows))]
    (when-not (apply distinct? items)
      (throw (ex-info "Arrange a route where each molecule or drawing object has one position" {})))))

(defn normalize-shaft [{:keys [from to] :as arrow} length height]
  (let [[dx dy :as unit] (v/normalize (v/displacement from to) 1)
        stretch (/ length (v/distance from to))
        local (fn [p]
                (let [offset (v/displacement from p)]
                  [(* stretch (v/inner-product unit offset))
                   (+ height (v/inner-product [(- dy) dx] offset))]))]
    (assoc (m/transform-object arrow local) :from [0 height] :to [length height])))

(defn place-step [document step {:keys [above below]} x y unit]
  (let [ids (:arrows step)
        gap (* 0.55 unit)
        length (max (* 3 unit) (+ gap (max (:width above) (:width below))))
        shafts (into {} (map-indexed (fn [index id]
                                       [id (normalize-shaft (get-in document [:objects id]) length
                                                            (* gap (- index (/ (dec (count ids)) 2))))])) ids)
        items (into #{} (map #(vector :objects %)) ids)
        local (update document :objects merge shafts)
        [left top right bottom] (arrange/bounds local items)
        center (/ length 2)
        condition-width (max (:width above) (:width below))
        left (min left (- center (/ condition-width 2)))
        right (max right (+ center (/ condition-width 2)))
        dx (- x left)
        place-condition (fn [document row yy]
                          (place-row document row (+ dx center (- (/ (:width row) 2))) yy))]
    [(-> local (move-items items [dx y])
         (place-condition above (- (+ y top) gap (/ (:height above) 2)))
         (place-condition below (+ y bottom gap (/ (:height below) 2))))
     (+ dx right)]))

(defn arrange-horizontal [document steps]
  (let [steps (vec steps)]
    (when-not (seq steps) (throw (ex-info "Add a step before arranging the reaction" {})))
    (doseq [step steps]
      (when-let [error (reactions/step-error document step)] (throw (ex-info error {})))
      (when-not (every? (fn [id]
                          (let [{:keys [from to]} (get-in document [:objects id])]
                            (and from to (> (v/distance from to) 1e-8)))) (:arrows step))
        (throw (ex-info "Give each arrow a tail and head before arranging the reaction" {}))))
    (doseq [[a b] (partition 2 1 steps)]
      (when-not (and (seq (:products a)) (= (set (map set (:products a))) (set (map set (:reactants b)))))
        (throw (ex-info "Horizontal layout requires each step’s products to match the next step’s reactants" {}))))
    (let [unit (:bond-length (drawing/style document {}))
          gap (* 0.6 unit)
          margin (* 0.85 unit)
          pluses (plus-lanes document steps)
          lanes (mapv (fn [index molecules] (row document (lane-items document molecules (pluses index)) gap))
                      (range) (into [(:reactants (first steps))] (map :products) steps))
          conditions (mapv #(into {} (for [side [:above :below]]
                                      [side (row document (sort-in-place document (map (partial condition-items document) (side %))) gap)])) steps)
          arrows (mapcat :arrows steps)
          _ (distinct-artwork! (concat lanes (mapcat vals conditions)) arrows)
          {:keys [from to]} (get-in document [:objects (first arrows)])
          start (if-let [box (get-in lanes [0 :elements 0 :box])] (first box) (min (first from) (first to)))
          first-shafts (map (:objects document) (:arrows (first steps)))
          y (/ (reduce + (mapcat (fn [{:keys [from to]}] [(second from) (second to)]) first-shafts))
               (* 2 (count first-shafts)))]
      (first
       (reduce (fn [[document x] [step captions before after]]
                 (let [lane-end (+ x (:width before))
                       [document arrow-end] (place-step document step captions
                                                        (+ lane-end (if (seq (:elements before)) margin 0)) y unit)
                       next-lane (+ arrow-end margin)]
                   [(place-row document after next-lane y) next-lane]))
               [(place-row document (first lanes) start y) start] (map vector steps conditions lanes (rest lanes)))))))
