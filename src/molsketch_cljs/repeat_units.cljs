(ns molsketch-cljs.repeat-units
  (:require [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def shapes #{:square :round :curly})

(defn crossing-geometry [document atoms]
  (for [[id inner] (m/crossing-bonds document atoms)
        :let [outer (first (remove atoms (m/ends (get-in document [:bonds id]))))
              a (get-in document [:nodes inner :pos]) b (get-in document [:nodes outer :pos])]]
    {:bond id :inner inner :outer outer :midpoint (v/scale (v/translate a b) 0.5)}))

(defn atom-points [document id]
  (let [{:keys [runs box]} (drawing/label-layout document id)]
    (if (seq runs)
      (let [[[l t] [r b]] box] [[l t] [r t] [r b] [l b]])
      [(get-in document [:nodes id :pos])])))

(defn bracket-pair [document atoms crossings shape]
  (let [[left right] crossings
        delta (v/displacement (:midpoint left) (:midpoint right))
        along (v/normalize delta 1)
        across (arrows/normal along)
        x #(v/inner-product % along) y #(v/inner-product % across)
        points (mapcat #(atom-points document %) atoms)
        {:keys [line-width bond-length margin]} (drawing/style document {})
        clearance (max margin line-width)
        lower (min (x (:midpoint left)) (- (apply min (map x points)) clearance))
        upper (max (x (:midpoint right)) (+ (apply max (map x points)) clearance))
        outside (map (fn [{:keys [outer]}] (map x (atom-points document outer))) crossings)
        padding (max clearance (* 0.55 bond-length))
        ys (map y (concat points (map :midpoint crossings)))
        top (- (apply min ys) padding) bottom (+ (apply max ys) padding)
        point (fn [x y] (v/translate (v/scale along x) (v/scale across y)))
        lip (v/scale along (/ (- bottom top) (if (= :square shape) 12 6)))]
    (when-not (and (> (v/len delta) 1e-8)
                   (< (+ (apply max (first outside)) (/ line-width 2)) lower upper
                      (- (apply min (second outside)) (/ line-width 2))))
      (throw (ex-info "Make room between the selected unit and the atoms on either side" {})))
    [{:from (point lower bottom) :to (point lower top) :lip lip}
     {:from (point upper top) :to (point upper bottom) :lip (v/invert lip)}]))

(defn create [document selection shape label]
  (when-not (shapes shape) (throw (ex-info "Choose square, round or curly brackets" {})))
  (when-not (and (string? label) (not (str/blank? label)))
    (throw (ex-info "Enter a repeat label" {})))
  (let [atoms (m/selection-nodes document (m/expand-selection document selection))
        items (m/molecular-items document atoms)
        bonds (into {} (for [[kind id] items :when (= kind :bonds)] [id (get-in document [kind id])]))
        crossings (vec (crossing-geometry document atoms))]
    (when-not (and (seq atoms) (= 2 (count crossings)) (= atoms (m/component {:bonds bonds} (first atoms))))
      (throw (ex-info "Select a connected repeat unit with one bond leaving at each end" {})))
    (let [left (m/next-id document) right (inc left)
          members (into items (map #(vector :bonds (:bond %))) crossings)
          bracket {:kind :bracket :bracket-type shape :bracket-members members
                   :bracket-peers #{left right} :repeat-label (str/trim label)}
          geometry (bracket-pair document atoms crossings shape)]
      (when (some #(= members (:bracket-members %)) (vals (:objects document)))
        (throw (ex-info "This unit already has repeat brackets" {})))
      (-> document
          (update :objects into (map (fn [id placement {:keys [bond inner]}]
                                      [id (assoc (merge bracket placement) :bracket-crossing [[:bonds bond] [:nodes inner]])])
                                    [left right] geometry crossings))
          (update :warnings (fnil conj [])
                  {:kind :unsupported-chemistry :feature :bracketed-group :items items
                   :message "This drawing includes bracketed chemistry. Use CDX or CDXML to retain the repeat unit."})))))
