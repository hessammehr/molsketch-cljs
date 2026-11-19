(ns molsketch-cljs.repeat-units
  (:require [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def shapes #{:square :round :curly})

(defn crossing-geometry [document atoms]
  (for [[id inner] (m/crossing-bonds document atoms)
        :let [outer (first (remove atoms (m/ends (get-in document [:bonds id]))))
              a (get-in document [:nodes inner :pos]) b (get-in document [:nodes outer :pos])]]
    {:bond id :inner inner :outer outer :axis [a b] :midpoint (v/scale (v/translate a b) 0.5)}))

(defn atom-points [document id]
  (let [{:keys [runs box]} (drawing/label-layout document id)]
    (if (seq runs)
      (let [[[l t] [r b]] box] [[l t] [r t] [r b] [l b]])
      [(get-in document [:nodes id :pos])])))

(defn opposed-brackets [along shape lo hi top bottom left right]
  (let [across (arrows/normal along)
        point (fn [x y] (v/translate (v/scale along x) (v/scale across y)))
        lip (v/scale along (/ (- bottom top) (if (= :square shape) 12 6)))]
    [{:from (point lo bottom) :to (point lo top) :lip lip :crossings left}
     {:from (point hi top) :to (point hi bottom) :lip (v/invert lip) :crossings right}]))

(defn linear-brackets [document atoms crossings shape]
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
        top (- (apply min ys) padding) bottom (+ (apply max ys) padding)]
    (when-not (and (> (v/len delta) 1e-8)
                   (< (+ (apply max (first outside)) (/ line-width 2)) lower upper
                      (- (apply min (second outside)) (/ line-width 2))))
      (throw (ex-info "Make room between the selected unit and the atoms on either side" {})))
    (opposed-brackets along shape lower upper top bottom [left] [right])))

(defn bracket-axes [exits]
  (let [midpoints (mapv :midpoint exits)
        directions (for [i (range (count midpoints)) j (range (inc i) (count midpoints))
                         :let [delta (v/displacement (midpoints i) (midpoints j))]
                         :when (> (v/len delta) 1e-8)]
                     (v/normalize delta (if (neg? (first delta)) -1 1)))]
    (concat [[1 0] [0 1]] directions
            (map #(v/rotate-degrees [1 0] %) (range -85 90 5)))))

(defn mark-crosses-bond? [outline [inner outer :as bond]]
  (or (some #(crossings/crossing-point [bond %]) (partition 2 1 outline))
      ;; A bond can meet two adjoining curve samples at their shared endpoint.
      (some #(< (v/distance-line-section inner outer %) 1e-6) outline)))

(defn bracket-outline [shape mark]
  (let [{:keys [polyline curves]} (brackets/geometry (assoc mark :bracket-type shape))]
    (or polyline (curves/samples curves))))

(defn valid-bracket? [shape mark]
  (let [outline (bracket-outline shape mark)]
    (every? #(mark-crosses-bond? outline (:axis %)) (:crossings mark))))

(defn parallel-brackets [points exits along shape clearance padding]
  (let [across (arrows/normal along)
        x #(v/inner-product % along) y #(v/inner-product % across)
        inside (map x points)
        left-limit (- (apply min inside) clearance)
        right-limit (+ (apply max inside) clearance)
        exits (map (fn [exit]
                     (let [outside (map x (:outside exit))
                           left (+ (apply max outside) clearance)
                           right (- (apply min outside) clearance)]
                       (cond (< left left-limit) (assoc exit :side :left :limit left)
                             (> right right-limit) (assoc exit :side :right :limit right)
                             :else exit))) exits)
        {:keys [left right] unresolved nil} (group-by :side exits)]
    (when (and (seq left) (seq right) (empty? unresolved))
      (let [average (fn [links] (/ (reduce + (map (comp x :midpoint) links)) (count links)))
            lo (max (apply max (map :limit left)) (min left-limit (average left)))
            hi (min (apply min (map :limit right)) (max right-limit (average right)))
            cross-point (fn [bound {:keys [axis]}]
                          (let [[inner outer] axis t (/ (- bound (x inner)) (- (x outer) (x inner)))]
                            (curves/interpolate inner outer t)))
            ys (map y (concat points (map #(cross-point lo %) left) (map #(cross-point hi %) right)))
            top (- (apply min ys) padding) bottom (+ (apply max ys) padding)
            marks (opposed-brackets along shape lo hi top bottom left right)]
        (when (every? #(valid-bracket? shape %) marks) marks)))))

(defn branched-brackets [document atoms exits shape]
  (let [{:keys [line-width bond-length margin]} (drawing/style document {})
        clearance (max margin line-width)
        padding (max clearance (* 0.55 bond-length))
        points (vec (mapcat #(atom-points document %) atoms))
        exits (mapv #(assoc % :outside (atom-points document (:outer %))) exits)]
    (or (some #(parallel-brackets points exits % shape clearance padding) (bracket-axes exits))
        (throw (ex-info "Arrange the crossing bonds so two brackets can meet every exit with room for atom labels" {})))))

(defn install [document items geometry {:keys [shape label connectivity head-bonds bond-pairs]}]
  (let [start (m/next-id document)
        ids (vec (range start (+ start (count geometry))))
        crossings (mapcat :crossings geometry)
        members (into items (map #(vector :bonds (:bond %))) crossings)
        bracket (cond-> {:kind :bracket :bracket-type shape :bracket-members members
                         :bracket-peers (set ids) :repeat-label label}
                  connectivity (assoc :repeat-connectivity connectivity)
                  (seq head-bonds) (assoc :repeat-head-bonds head-bonds)
                  (seq bond-pairs) (assoc :repeat-bond-pairs bond-pairs))]
    (when (some #(= members (:bracket-members %)) (vals (:objects document)))
      (throw (ex-info "This unit already has repeat brackets" {})))
    (-> document
        (update :objects into
                (map (fn [id {:keys [crossings] :as placement}]
                       [id (assoc (merge bracket (dissoc placement :crossings))
                                  :bracket-crossings (mapv (fn [{:keys [bond inner]}] [[:bonds bond] [:nodes inner]]) crossings))])
                     ids geometry))
        (update :warnings (fnil conj [])
                {:kind :unsupported-chemistry :feature :bracketed-group :items items
                 :message "This drawing includes bracketed chemistry. Keep the repeat in a drawing or connection-table file."}))))

(defn layout-brackets [document atoms crossings shape]
  ((if (= 2 (count crossings)) linear-brackets branched-brackets) document atoms crossings shape))

(defn create [document selection shape label]
  (when-not (shapes shape) (throw (ex-info "Choose square, round or curly brackets" {})))
  (when-not (and (string? label) (not (str/blank? label)))
    (throw (ex-info "Enter a repeat label" {})))
  (let [atoms (m/selection-nodes document (m/expand-selection document selection))
        items (m/molecular-items document atoms)
        bonds (into {} (for [[kind id] items :when (= kind :bonds)] [id (get-in document [kind id])]))
        crossings (vec (crossing-geometry document atoms))]
    (when-not (and (seq atoms) (<= 2 (count crossings)) (= atoms (m/component {:bonds bonds} (first atoms))))
      (throw (ex-info "Select a connected repeat unit with at least two bonds leaving it" {})))
    (install document items (layout-brackets document atoms crossings shape) {:shape shape :label (str/trim label)})))
