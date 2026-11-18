(ns molsketch-cljs.bridges
  "Fit an equal-bond path between two existing atoms without redrawing the host."
  (:require [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def max-atoms 6)
(defn opposite-side [side] ({:left :right :right :left} side))

(defn segments [points] (mapv vector points (rest points)))

(defn bridge-points [from to bonds sweep side]
  ;; Equal turns give a symmetric arc. One scale fits its two endpoints exactly.
  (let [axis (v/displacement from to)
        turn (* (/ sweep bonds) (if (= side :left) 1 -1))
        directions (mapv #(v/rotate-degrees axis (* turn (- (/ (dec bonds) 2) %))) (range bonds))
        factor (/ (v/len-squared axis) (reduce + (map #(v/inner-product axis %) directions)))]
    (conj (vec (reductions v/translate from (map #(v/scale % factor) (pop directions)))) to)))

(defn point-gap [[a b] point]
  (if (< (v/distance-squared a b) 1e-12) (v/distance a point)
      (v/distance-line-section a b point)))

(defn box-gap [[[l t] [r b]] segment]
  (let [corners [[l t] [r t] [r b] [l b]]
        edges (segments (conj corners (first corners)))]
    (if (or (some (fn [[x y]] (and (<= l x r) (<= t y b))) segment)
            (some #(crossings/crossing-point [segment %]) edges))
      0
      (apply min (concat (map #(point-gap segment %) corners)
                         (for [edge edges point segment] (point-gap edge point)))))))

(defn obstacles [document ends from to length]
  (let [ends (set ends)
        mid (v/scale (v/translate from to) 0.5)
        reach (+ (* 4 (v/distance from to)) (* 3 length))
        pos #(get-in document [:nodes % :pos])
        positions (for [[id node] (:nodes document)
                        :when (and (not (ends id)) (< (v/distance mid (:pos node)) reach))]
                    [id (:pos node)])
        bonds (for [bond (vals (:bonds document))
                    :let [axis (mapv pos (m/ends bond))]
                    :when (< (point-gap axis mid) reach)] axis)]
    {:points (mapv second positions)
     :bonds (vec bonds)
     :labels (into [] (keep (fn [[id]]
                              (when (seq (drawing/atom-runs document id))
                                (:box (drawing/label-layout document id))))) positions)}))

(defn bridge-labels [style points elements]
  (when (some #(not= :C %) elements)
    (let [ids (vec (range (count points)))
          nodes (into {} (map (fn [id point elem] [id {:pos point :elem elem}])
                              ids points (concat [:C] elements [:C])))
          bonds (into {} (map-indexed (fn [id ends] [id {:ends ends :nodes (set ends)}]) (segments ids)))
          local (assoc m/blank :style style :nodes nodes :bonds bonds)]
      (into [] (keep-indexed (fn [i elem] (when (not= :C elem) (:box (drawing/label-layout local (inc i)))))) elements))))

(defn candidate-rank [points elements style {:keys [bonds labels] existing-points :points}]
  (let [geometry (segments points)
        internal (subvec points 1 (dec (count points)))
        length (:bond-length style)
        width (:line-width style)
        distances (concat (for [edge geometry p existing-points] (point-gap edge p))
                          (for [p internal edge bonds] (point-gap edge p))
                          (for [edge geometry box labels] (box-gap box edge))
                          (for [box (bridge-labels style points elements) edge bonds] (box-gap box edge)))
        ;; The clearance penalty tapers to zero at the reference-scale gap.
        penalty (fn [d] (let [shortfall (max 0 (- 1 (/ d (* 0.30 length))))] (* shortfall shortfall)))
        span [(first points) (peek points)]
        rise (/ (reduce max (map #(point-gap span %) internal)) length)
        target-rise (* 0.24 (min 1 (/ (apply v/distance span) (* 2 length))))
        pitch (/ (apply v/distance (first geometry)) length)]
    (when-not (some #(< % (* 0.75 width)) distances)
      [(count (for [edge geometry other bonds :when (crossings/crossing-point [edge other])] edge))
       (js/Math.round (* 1e7 (+ (reduce + 0 (map penalty distances))
                                (* 1.8 (js/Math.pow (- rise target-rise) 2))
                                (js/Math.pow (- pitch 1) 2))))])))

(defn endpoint? [document id]
  (when-let [node (get-in document [:nodes id])]
    (and (atoms/simple-label? node) (not (:abbreviation node))
         (pos? (construction/available-hydrogens document id)))))

(defn refresh-bridgehead [document id]
  (let [node (get-in document [:nodes id])]
    (if (seq (:label-runs node))
      (m/edit-atom document id (atoms/update-node node {:label nil}))
      document)))

(defn bridge
  "Add a bridge of one to six atoms between atoms on the same connected structure."
  [document {:keys [ends length elements side flip?] :or {length 1}}]
  (when-not (and (js/Number.isInteger length) (<= 1 length max-atoms))
    (throw (ex-info "A bridge needs between 1 and 6 new atoms" {})))
  (when-not (and (= 2 (count ends)) (= 2 (count (distinct ends))) (every? (:nodes document) ends))
    (throw (ex-info "Choose two distinct bridgehead atoms" {})))
  (when (and side (not (#{:left :right} side)))
    (throw (ex-info "Bridge side must be left or right" {})))
  (let [[a b] ends
        elements (or elements (vec (repeat length :C)))
        from (get-in document [:nodes a :pos])
        to (get-in document [:nodes b :pos])
        style (drawing/style document {})]
    (when-not (and (= length (count elements)) (every? atoms/atomic-numbers elements))
      (throw (ex-info "Supply one element for each new bridge atom" {})))
    (when (some (fn [element] (< (reduce max 0 (get m/valences element (if (= element :H) [1] [2]))) 2)) elements)
      (throw (ex-info "A bridge atom needs room for two single bonds" {})))
    (when-not ((m/component document a) b)
      (throw (ex-info "Choose two atoms in the same connected structure" {})))
    (when-not (every? #(endpoint? document %) ends)
      (throw (ex-info "Both bridgeheads need room for a single bond" {})))
    (when (< (v/distance from to) 1e-6)
      (throw (ex-info "The bridgeheads occupy the same position" {})))
    (let [obstructions (obstacles document ends from to (:bond-length style))
          candidates (for [side (if side [side] [:left :right]) sweep (range 52 329 12)
                           :let [points (bridge-points from to (inc length) sweep side)
                                 rank (candidate-rank points elements style obstructions)] :when rank]
                       {:side side :points points :rank rank})
          best (first (sort-by :rank candidates))
          {:keys [points side]} (if (and flip? best)
                                  (first (sort-by :rank (filter #(= (opposite-side (:side best)) (:side %)) candidates)))
                                  best)]
      (when-not points
        (throw (ex-info "There is no clear space for this bridge. Try fewer atoms or the other side." {})))
      (let [[document ids] (reduce (fn [[doc ids] [point element]]
                                     (let [[doc id] (m/add-atom doc point {:elem element})]
                                       [doc (conj ids id)]))
                                   [document []] (map vector (subvec points 1 (dec (count points))) elements))
            [document bonds] (reduce (fn [[doc bonds] [a b]]
                                       [(m/connect doc a b) (conj bonds (m/next-id doc))])
                                     [document []] (segments (into [a] (conj ids b))))]
        {:document (reduce refresh-bridgehead document ends) :atoms ids :bonds bonds :side side
         :selection (into (set (map #(vector :nodes %) ids)) (map #(vector :bonds %)) bonds)}))))
