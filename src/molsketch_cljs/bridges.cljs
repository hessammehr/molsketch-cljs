(ns molsketch-cljs.bridges
  "Fit an equal-bond path between two existing atoms without redrawing the host."
  (:require [clojure.set :as set]
            [molsketch-cljs.atoms :as atoms]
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
  (let [ids (set ids)
        neighbours (into {} (map #(vector % (set/intersection ids (m/neighbours document %)))) ids)
        [start end :as heads] (sort (filter #(= 3 (count (neighbours %))) ids))]
    (when (and (= 2 (count heads)) (every? #{2 3} (map count (vals neighbours))))
      (let [paths (for [next (sort (neighbours start))]
                    (loop [path [start next]]
                      (let [tip (peek path)]
                        (cond
                          (= tip end) path
                          (= tip start) nil
                          :else (recur (conj path (first (disj (neighbours tip) (peek (pop path))))))))))
            paths (vec (sort-by count paths))]
        (when (#{[3 4 4] [4 4 4] [3 4 5]} (mapv count paths)) paths)))))

(defn- core-layout [document [inner lower upper] length labelled?]
  ;; Trace the shorter outer arc first so the other arc leaves room for the bridge.
  (let [middle (subvec inner 1 (dec (count inner)))
        outline (into lower (reverse (subvec upper 1 (dec (count upper)))))
        element #(get-in document [:nodes % :elem] :C)]
    (when (or labelled? (every? #(and (= :C (element %)) (empty? (drawing/atom-runs document %))) outline))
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
        (when-let [bridge (first (filter #(every? (partial v/inside-polygon? (:bonds obstacles)) (interior %)) candidates))]
          [(into outline middle) (into ring (interior bridge))])))))

(defn- centred-layout [positions original order]
  (let [from (reduce v/translate (map positions order))
        to (reduce v/translate (map original (sort order)))
        delta (v/scale (v/displacement from to) (/ 1 (count order)))]
    (update-vals positions #(v/translate % delta))))

(defn- side-branches [document ids core]
  (let [outside (set/difference ids core)
        graph {:nodes (select-keys (:nodes document) outside)
               :bonds (into {} (filter (fn [[_ bond]] (every? outside (:nodes bond)))) (:bonds document))}
        branches (for [atoms (m/components graph)
                       :let [attachments (vec (for [join atoms anchor (filter core (m/neighbours document join))]
                                                 [anchor join]))]]
                   [attachments atoms])]
    (when (every? #(= 1 (count (first %))) branches)
      (reduce (fn [groups [[[anchor join]] atoms]] (update groups anchor (fnil conj []) {:join join :atoms atoms}))
              (sorted-map) branches))))

(defn- geometry-edges [pairs positions]
  (into [] (keep (fn [[a b :as pair]] (when (every? positions pair) (mapv positions [a b])))) pairs))

(defn- clears-drawing? [new-positions fixed moving-edges fixed-edges gap]
  (and (not-any? (fn [edge] (some #(crossings/crossing-point [edge %]) fixed-edges)) moving-edges)
       (every? (fn [p] (every? #(>= (point-gap % p) gap) fixed-edges)) (vals new-positions))
       (every? (fn [p] (every? #(>= (point-gap % p) gap) moving-edges)) (vals fixed))))

(defn- attachment-angle [anchor neighbours original layout]
  (let [unit (fn [points id] (v/normalize (v/displacement (points anchor) (points id)) 1))]
    (v/angle
     (reduce v/translate [0 0]
             (for [id neighbours
                   :let [[x y :as from] (unit original id) [u w :as to] (unit layout id)]]
               [(v/inner-product from to) (- (* x w) (* y u))])))))

(defn- ray [points anchor neighbour]
  (v/displacement (points anchor) (points neighbour)))

(defn- exterior-rotations [anchor neighbours original layout branches]
  (let [outward (fn [points]
                  (v/angle (v/invert (reduce v/translate (map #(v/normalize (ray points anchor %) 1) neighbours)))))
        start (outward original)
        axis (outward layout)
        [first-edge second-edge] (map #(v/angle (ray layout anchor %)) neighbours)
        gap (- 360 (abs (v/signed-angle (- second-edge first-edge))))]
    (map-indexed (fn [i {:keys [join] :as branch}]
                   (let [target (+ axis (* gap (- (/ (inc i) (inc (count branches))) 0.5)))]
                     [branch (v/signed-angle (- target (v/angle (ray original anchor join))))]))
                 (sort-by (juxt #(v/signed-angle (- (v/angle (ray original anchor (:join %))) start)) :join) branches))))

(defn- neighbour-order [positions atom neighbours]
  (let [ordered (sort-by (fn [id] [(v/angle (v/displacement (positions atom) (positions id))) id]) neighbours)
        first-id (apply min ordered)]
    (vec (take (count ordered) (drop-while #(not= first-id %) (cycle ordered))))))

(defn- double-bond-sides [positions from to neighbours]
  (let [[dx dy] (v/displacement (positions from) (positions to))]
    (mapv (fn [id]
            (let [[x y] (v/displacement (positions from) (positions id))]
              (js/Math.sign (- (* dx y) (* dy x))))) neighbours)))

(defn- fit-side-branch [placed {:keys [atoms join]} {:keys [anchor rotation original pairs outline exterior? length]}]
  (let [root (placed anchor)
        direction (v/rotate-degrees (ray original anchor join) rotation)
        join-position (v/translate root (v/normalize direction length))
        move (fn [point]
               (v/translate join-position (v/rotate-degrees (v/displacement (original join) point) rotation)))
        moved (update-vals (select-keys original atoms) move)
        edges (geometry-edges pairs (assoc moved anchor root))]
    (when (and (or (not exterior?) (not-any? #(v/inside-polygon? outline %) (vals moved)))
               (clears-drawing? moved (dissoc placed anchor) edges (geometry-edges pairs placed) (* 0.24 length)))
      (into placed moved))))

(defn- place-side-branches [document ids core core-points original branches perimeter length]
  (let [bonds (vec (filter #(every? ids (:nodes %)) (vals (:bonds document))))
        pairs (mapv m/ends bonds)
        rim-edges (mapcat #(partition 2 1 %) perimeter)
        outline (mapv #(mapv core-points %) rim-edges)
        rim (reduce (fn [adjacent [a b]]
                      (-> adjacent (update a (fnil conj #{}) b) (update b (fnil conj #{}) a))) {} rim-edges)
        protected (into #{} (filter (fn [id] (or (seq (m/stereocentre-bonds document id))
                                                (get-in document [:nodes id :mol-parity])
                                                (m/tetrahedral-order document id)))) core)
        perimeter-doubles (for [bond bonds :when (= 2 (:order bond))
                                :let [at (first (filter core (m/ends bond)))]
                                :when at]
                            [at (first (disj (:nodes bond) at))])
        stereo-ok? (fn [positions atom]
                     (let [neighbours (m/neighbours document atom)]
                       (or (not (every? positions neighbours))
                           (= (neighbour-order original atom neighbours)
                              (neighbour-order positions atom neighbours)))))
        place (fn [layout [anchor branches]]
                (let [neighbours (set/intersection core (m/neighbours document anchor))
                      angles (if-let [outer (rim anchor)]
                               (exterior-rotations anchor outer original layout branches)
                               (let [angle (attachment-angle anchor neighbours original layout)]
                                 (map #(vector % angle) branches)))
                      settings {:anchor anchor :original original :pairs pairs :outline outline
                                :exterior? (contains? rim anchor) :length length}
                      place-with-offset (fn [offset]
                                          (reduce (fn [placed [branch angle]]
                                                    (or (fit-side-branch placed branch (assoc settings :rotation (+ angle offset)))
                                                        (reduced nil)))
                                                  layout angles))
                      rotations (cons 0 (mapcat (fn [a] [(- a) a]) (range 15 181 15)))]
                  (or (some (fn [offset]
                              (when-let [candidate (place-with-offset offset)]
                                (when (or (not (protected anchor)) (stereo-ok? candidate anchor)) candidate)))
                            rotations)
                      (reduced nil))))]
    (when-let [positions (reduce place core-points branches)]
      (when (and (every? #(stereo-ok? positions %) protected)
                 (every? (fn [[from to]]
                           (let [near (sort (disj (m/neighbours document from) to))]
                             (= (double-bond-sides original from to near)
                                (double-bond-sides positions from to near))))
                         perimeter-doubles))
        positions))))

(defn- valid-label-clearances? [document positions]
  (let [projected (reduce-kv #(assoc-in %1 [:nodes %2 :pos] %3) document positions)
        bonds (filter #(every? positions (:nodes %)) (vals (:bonds projected)))
        style (drawing/style projected {})]
    (every? (fn [atom]
              (let [{:keys [runs box]} (drawing/label-layout projected atom)]
                (or (empty? runs)
                    (every? #(or ((:nodes %) atom)
                                 (> (box-gap box (mapv positions (m/ends %))) (* 0.5 (:line-width style))))
                            bonds))))
            (keys positions))))

(defn regular-layout
  "Depict a saturated bridged cage and fit its pendant branches without altering their internal geometry."
  [document ids core length]
  (let [original (into {} (map #(vector % (get-in document [:nodes % :pos]))) ids)
        bare? (= core ids)
        inside (filter #(every? core (:nodes %)) (vals (:bonds document)))]
    (when (and (<= 7 (count core) 8)
               (if bare?
                 (and (not-any? #(get-in document [:nodes % :mol-parity]) ids)
                      (every? #(and (m/plain-single-bond? %) (zero? (:mol-stereo % 0))) inside))
                 (every? #(and (= 1 (:order % 1)) (not (m/dative-bond? %))) inside)))
      (when-let [paths (simple-bridge-paths document core)]
        (if bare?
          (when-let [[order points] (core-layout document paths length false)]
            (centred-layout (zipmap order points) original order))
          (when-let [branches (side-branches document ids core)]
            (let [attachment-count (fn [i] (transduce (map (comp count branches)) + (rest (pop (paths i)))))
                  ranked (sort-by (juxt attachment-count identity) (range (count paths)))
                  layouts (for [i ranked
                                :let [inside (paths i)
                                      perimeter (into (subvec paths 0 i) (subvec paths (inc i)))]
                                :let [[order points] (core-layout document (into [inside] perimeter) length true)]
                                :when order
                                :let [positions (zipmap order points)]
                                candidate [positions (update-vals positions (fn [[x y]] [x (- y)]))]]
                            [candidate perimeter])]
              (when-let [positions
                         (some (fn [[layout perimeter]]
                                 (when-let [positions (place-side-branches document ids core layout original branches perimeter length)]
                                   (when (valid-label-clearances? document positions) positions))) layouts)]
                (centred-layout positions original (sort ids))))))))))

(defn endpoint? [document id]
  (when-let [node (get-in document [:nodes id])]
    (and (atoms/simple-label? node) (not (:abbreviation node))
         (pos? (construction/substitutable-bond-room document id)))))

(defn refresh-bridgehead [document id]
  (let [node (get-in document [:nodes id])]
    (if (seq (:label-runs node))
      (m/edit-atom document id (atoms/update-node node {:label nil}))
      document)))

(defn- build-path [document [a b :as ends] elements {:keys [points side]} link?]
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
     :selection (into (set (map #(vector :nodes %) ids)) (map #(vector :bonds %)) bonds)}))

(defn- bridge-ink [{:keys [document bonds atoms]}]
  (concat (for [id bonds
                [tag {:keys [x1 y1 x2 y2 stroke-width]}] (drawing/bond-primitives (drawing/bond document id))
                :when (= :line tag)
                :let [axis [[x1 y1] [x2 y2]] radius (/ stroke-width 2)]]
            {:axis axis :radius radius :box (v/segment-box axis radius)})
          (for [id atoms :let [{[a b] :box :keys [runs]} (drawing/label-layout document id)]
                :when (seq runs)]
            {:box (into a b)})))

(defn- choose-path [paths build length flip? allow-overlap?]
  (let [paths (map (fn [path]
                     (assoc path :placement
                            (delay (let [result (build path)
                                         marks (bridge-ink result)]
                                     {:result result :marks marks
                                      :artwork (drawing/foreground-artwork-contact (:document result) marks)}))))
                   paths)
        pitch-error (fn [{:keys [points]}] (abs (- (v/distance (first points) (second points)) length)))
        preferred (fn [paths]
                    (when-let [first-path (first paths)]
                      ;; Reroute around artwork within the same crossing count and near the fitted
                      ;; bond length. A large detour would turn a bridge into a different projection.
                      (let [crossings (first (:rank first-path))
                            pitch-limit (+ (pitch-error first-path) (* 0.25 length))
                            comparable (filter #(<= (pitch-error %) pitch-limit)
                                               (take-while #(= crossings (first (:rank %))) paths))]
                        (or (first (remove #(seq (:artwork @(:placement %))) comparable)) first-path))))
        base (if (and allow-overlap? (not flip?)) (first paths) (preferred paths))
        choice (if (and flip? base)
                 (preferred (filter #(= (opposite-side (:side base)) (:side %)) paths))
                 base)]
    (when choice
      (let [{:keys [result marks artwork]} @(:placement choice)]
        (when (and (not allow-overlap?) (seq artwork))
          (throw (ex-info "Bridge would overlap foreground artwork"
                          {:bridge-collision {:marks marks :artwork artwork}})))
        result))))

(defn bridge
  "Fit one to six new atoms between fixed ends. An optional layout function
   prepares each placement before its ink is checked."
  [document {:keys [ends length elements side flip? allow-overlap?] :or {length 1}} & [fit]]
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
          fit (or fit identity)
          obstructions (obstacles document ends from to (:bond-length style))
          sides (if side [side] [:left :right])
          candidates (if link?
                       (link-paths document ends from to elements style obstructions sides)
                       (fitted-paths from to elements style obstructions sides))]
      (or (choose-path candidates #(fit (build-path document ends elements % link?))
                       (:bond-length style) flip? allow-overlap?)
          (throw (ex-info (if link?
                           "No clear path. Try the other side, a different length or moving one molecule."
                           "There is no clear space for this bridge. Try fewer atoms or the other side.") {}))))))
