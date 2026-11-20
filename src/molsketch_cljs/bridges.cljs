(ns molsketch-cljs.bridges
  "Fit an equal-bond path between two existing atoms without redrawing the host."
  (:require [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def max-atoms 6)
(def brush-elements [:C :N :O :S])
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

(defn candidate-rank [points elements style {:keys [bonds labels] existing-points :points} arc?]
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
        arc-cost (if arc?
                   (let [span [(first points) (peek points)]
                         rise (/ (reduce max (map #(point-gap span %) internal)) length)
                         target-rise (* 0.34 (min 1 (/ (apply v/distance span) (* 2 length))))]
                     (* 1.8 (js/Math.pow (- rise target-rise) 2)))
                   0)
        pitch (/ (apply v/distance (first geometry)) length)]
    (when-not (some #(< % (* 0.75 width)) distances)
      [(count (for [edge geometry other bonds :when (crossings/crossing-point [edge other])] edge))
       (js/Math.round (* 1e7 (+ (reduce + 0 (map penalty distances))
                                arc-cost
                                (js/Math.pow (- pitch 1) 2))))])))

(defn fitted-paths [from to elements style obstructions sides]
  (sort-by :rank
           (for [side sides sweep (range 52 329 12)
                 :let [points (bridge-points from to (inc (count elements)) sweep side)
                       rank (candidate-rank points elements style obstructions true)] :when rank]
             {:side side :points points :rank rank})))

(defn- departure-directions [document id]
  (when (seq (m/neighbours document id))
    (let [start (get-in document [:nodes id :pos])]
      (mapv #(v/normalize (v/displacement start %) 1) (m/sprout-positions document id 1)))))

(defn- departure-cost [from to directions]
  (if (seq directions)
    (let [direction (v/normalize (v/displacement from to) 1)]
      (- 1 (apply max (map #(v/inner-product direction %) directions))))
    0))

(defn- link-paths [document [a b] from to elements style obstructions sides]
  (let [start-directions (departure-directions document a)
        end-directions (departure-directions document b)]
    (sort-by :cost
             (for [side sides inclination (range 0 61 6)
                   :let [chain (construction/chain-points from (inc (count elements)) 1 0
                                                          (= :left side) inclination)
                         points (construction/fit-chain chain to)
                         [crossings geometry-cost] (candidate-rank points elements style obstructions false)]
                   :when (= 0 crossings)
                   :let [departures (+ (departure-cost from (second points) start-directions)
                                       (departure-cost to (peek (pop points)) end-directions))
                         bends (js/Math.pow (/ (- inclination 30) 30) 2)]]
               {:side side :points points
                :cost (+ geometry-cost (js/Math.round (* 1e7 (+ (* 0.2 departures) (* 0.6 bends)))))}))))

(defn simple-bridge-paths [document ids]
  (let [neighbours (into {} (map #(vector % (m/neighbours document %))) ids)
        [start end :as heads] (sort (filter #(= 3 (count (neighbours %))) ids))]
    (when (and (= 2 (count heads)) (every? #{2 3} (map count (vals neighbours))))
      (let [paths (for [next (sort (neighbours start))]
                    (loop [path [start next]]
                      (let [tip (peek path)]
                        (cond
                          (= tip end) path
                          (= tip start) nil
                          :else (recur (conj path (first (disj (neighbours tip) (peek (pop path))))))))))
            paths (sort-by count paths)]
        (when (#{[3 4 4] [4 4 4] [3 4 5]} (mapv count paths)) paths)))))

(defn regular-layout
  "Depict a simple saturated bridged skeleton with a regular outer ring and a symmetric bridge."
  [document ids length]
  (when (and (<= 7 (count ids) 8)
             (not-any? #(get-in document [:nodes % :mol-parity]) ids)
             (every? #(or (not (every? ids (:nodes %)))
                          (and (m/plain-single-bond? %) (zero? (:mol-stereo % 0))))
                     (vals (:bonds document))))
    (when-let [[inner lower upper] (simple-bridge-paths document ids)]
      ;; Ring points run counterclockwise in mathematical coordinates. Trace
      ;; the lower side first so the longer arc leaves room above the bridge.
      (let [middle (subvec inner 1 (dec (count inner)))
            outline (into lower (reverse (subvec upper 1 (dec (count upper)))))
            element #(get-in document [:nodes % :elem] :C)]
        ;; Labelled perimeter atoms need the toolkit's full-molecule layout.
        (when (every? #(and (= :C (element %)) (empty? (drawing/atom-runs document %))) outline)
          (let [ring (construction/ring-points [0 0] (count outline) length 0)
                end-index (dec (count lower))
                angle (- (v/angle (ring end-index)))
                ring (mapv #(v/rotate-degrees % angle) ring)
                [from to] [(ring 0) (ring end-index)]
                obstacles {:points (keep-indexed #(when-not (#{0 end-index} %1) %2) ring)
                           :bonds (segments (conj ring from))}
                candidates (fitted-paths from to (mapv element middle)
                                         (assoc (drawing/style document {}) :bond-length length) obstacles [:left])
                interior (fn [path] (subvec (:points path) 1 (inc (count middle))))]
            (when-let [bridge (first (filter #(every? (partial v/inside-polygon? (:bonds obstacles)) (interior %))
                                             candidates))]
              (let [points (into ring (interior bridge))
                    delta (v/scale (v/displacement (reduce v/translate points)
                                                    (reduce v/translate (map #(get-in document [:nodes % :pos]) (sort ids))))
                                   (/ 1 (count ids)))]
                (zipmap (into outline middle) (map #(v/translate % delta) points))))))))))

(defn endpoint? [document id]
  (when-let [node (get-in document [:nodes id])]
    (and (atoms/simple-label? node) (not (:abbreviation node))
         (pos? (construction/substitutable-bond-room document id)))))

(defn refresh-bridgehead [document id]
  (let [node (get-in document [:nodes id])]
    (if (seq (:label-runs node))
      (m/edit-atom document id (atoms/update-node node {:label nil}))
      document)))

(defn bridge
  "Fit one to six new atoms between two existing atoms, with both ends fixed."
  [document {:keys [ends length elements side flip?] :or {length 1}}]
  (when-not (and (js/Number.isInteger length) (<= 1 length max-atoms))
    (throw (ex-info "A bridge needs between 1 and 6 new atoms" {})))
  (when-not (and (= 2 (count ends)) (= 2 (count (distinct ends))) (every? (:nodes document) ends))
    (throw (ex-info "Choose two distinct atoms to connect" {})))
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
    (when-not (every? #(endpoint? document %) ends)
      (throw (ex-info "Both atoms need room for a single bond" {})))
    (when (< (v/distance from to) 1e-6)
      (throw (ex-info "The two atoms occupy the same position" {})))
    (let [link? (not ((m/component document a) b))
          obstructions (obstacles document ends from to (:bond-length style))
          sides (if side [side] [:left :right])
          candidates (if link?
                       (link-paths document ends from to elements style obstructions sides)
                       (fitted-paths from to elements style obstructions sides))
          best (first candidates)
          {:keys [points side]} (if (and flip? best)
                                  (first (filter #(= (opposite-side (:side best)) (:side %)) candidates))
                                  best)]
      (when-not points
        (throw (ex-info (if link?
                         "No clear path. Try the other side, a different length or moving one molecule."
                         "There is no clear space for this bridge. Try fewer atoms or the other side.") {})))
      (let [replaced (construction/hydrogen-replacements document (zipmap ends [1 1]))
            [document ids] (reduce (fn [[doc ids] [point element]]
                                     (let [[doc id] (m/add-atom doc point {:elem element})]
                                       [doc (conj ids id)]))
                                   [document []] (map vector (subvec points 1 (dec (count points))) elements))
            [document bonds] (reduce (fn [[doc bonds] [a b]]
                                       [(m/connect doc a b) (conj bonds (m/next-id doc))])
                                     [document []] (segments (into [a] (conj ids b))))]
        {:document (reduce refresh-bridgehead (reduce-kv construction/consume-hydrogens document replaced) ends)
         :atoms ids :bonds bonds :side side :link? link? :replaced-hydrogens replaced
         :selection (into (set (map #(vector :nodes %) ids)) (map #(vector :bonds %)) bonds)}))))
