(ns molsketch-cljs.reaction-layout
  "Lay out linked reactions from their painted bounds and existing roles."
  (:require [clojure.set :as set]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.reaction-network :as network]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(defn atom-items [document atoms]
  (let [ids (set atoms)]
    ;; A connection table can group disconnected ions in one participant.
    (when-not (and (seq ids) (every? (:nodes document) ids)
                   (every? #(every? ids (m/neighbours document %)) ids))
      (throw (ex-info "Arrange complete molecules in each reaction role" {})))
    (into (set (map #(vector :nodes %) ids)) (m/attached-object-items document ids))))

(defn object-items [id] #{[:objects id]})

(defn condition-items [document {:keys [atoms object]}]
  (if (seq atoms)
    (atom-items document atoms)
    (do
      (when-not (reactions/condition-object? (get-in document [:objects object]))
        (throw (ex-info "Use captions or molecules for reaction conditions" {})))
      (object-items object))))

(defn appearance [document primary {:keys [companions width-reserve] :or {width-reserve 0}}]
  (let [[primary-left _ primary-right :as primary-box] (arrange/bounds document primary)
        attached (when (seq companions) (get companions (m/selection-nodes document primary)))
        items (into primary attached)
        [outer-left t outer-right b] (if (seq attached) (arrange/bounds document items) primary-box)
        left (+ primary-left (* width-reserve (- outer-left primary-left)))
        right (+ primary-right (* width-reserve (- outer-right primary-right)))
        [_ y :as center] (arrange/center primary-box)]
    ;; Keep the molecule centred on the arrow while reserving room for the attached artwork.
    {:primary primary :items items :left left :center center :width (- right left)
     :height (if (seq attached) (* 2 (max (- y t) (- b y))) (- b t))}))

(defn row [document items gap & [companions]]
  (let [elements (mapv #(appearance document % companions) items)]
    {:elements elements
     :width (+ (reduce + (map :width elements)) (* gap (max 0 (dec (count elements)))))
     :height (reduce max 0 (map :height elements))
     :gap gap}))

(defn- row-items [row]
  (into #{} (mapcat :items) (:elements row)))

(defn- row-box [document row]
  (if-let [point (:reference-point row)]
    (into point point)
    (arrange/bounds document (row-items row))))

(defn move-items [document items delta]
  (if (every? #(< (abs %) 1e-8) delta)
    document
    (m/transform-selection document items #(v/translate % delta))))

(defn place-row [document {:keys [elements gap]} x y]
  (first
   (reduce (fn [[document cursor] {:keys [items left center width]}]
             [(move-items document items [(- cursor left) (- y (second center))])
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

(defn- points-backward? [step arrow]
  (not= (:layout-left-role step :reactants) (first (reactions/endpoint-roles arrow))))

(defn plus-lanes [document steps]
  (reduce (fn [lanes [index step]]
            (let [{:keys [from to] :as arrow} (get-in document [:objects (first (:arrows step))])
                  axis (if (points-backward? step arrow) (v/displacement to from) (v/displacement from to))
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

(defn normalize-shaft [{:keys [from to] :as arrow} length height backward?]
  (let [[start end] (if backward? [to from] [from to])
        [dx dy :as unit] (v/normalize (v/displacement start end) 1)
        stretch (/ length (v/distance from to))
        local (fn [p]
                (let [offset (v/displacement start p)]
                  [(* stretch (v/inner-product unit offset))
                   (+ height (v/inner-product [(- dy) dx] offset))]))
        [tail head] (if backward? [length 0] [0 length])]
    (assoc (m/transform-object arrow local) :from [tail height] :to [head height])))

(defn parallel-shafts [document step length gap]
  (let [ids (:arrows step)
        middle (/ (dec (count ids)) 2)]
    (into {} (map-indexed (fn [index id]
                           (let [arrow (get-in document [:objects id])]
                             [id (normalize-shaft arrow length (* gap (- index middle))
                                                  (points-backward? step arrow))]))) ids)))

(defn step-conditions [document step gap companions]
  (into {} (for [side [:above :below]]
             [side (row document (sort-in-place document (map (partial condition-items document) (side step))) gap companions)])))

(defn place-step [document step {:keys [above below]} x y unit]
  (let [ids (:arrows step)
        gap (* 0.55 unit)
        length (max (* 3 unit) (+ gap (max (:width above) (:width below))))
        items (into #{} (map #(vector :objects %)) ids)
        local (update document :objects merge (parallel-shafts document step length gap))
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

(defn place-sequence [document steps unit companions]
  (let [gap (* 0.6 unit)
        margin (* 0.85 unit)
        pluses (plus-lanes document steps)
        lanes (mapv (fn [index molecules] (row document (lane-items document molecules (pluses index)) gap companions))
                    (range) (into [(:reactants (first steps))] (map :products) steps))
        conditions (mapv #(step-conditions document % gap companions) steps)
        arrows (mapcat :arrows steps)
        _ (distinct-artwork! (concat lanes (mapcat vals conditions)) arrows)
        {:keys [from to]} (get-in document [:objects (first arrows)])
        start (or (get-in lanes [0 :elements 0 :left]) (min (first from) (first to)))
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
             [(place-row document (first lanes) start y) start] (map vector steps conditions lanes (rest lanes))))))

(defn rank-layers [dependencies message]
  (loop [remaining dependencies layers []]
    (if (empty? remaining)
      layers
      (let [ready (into #{} (keep (fn [[id needs]] (when (empty? needs) id))) remaining)]
        (when (empty? ready) (throw (ex-info message {})))
        (recur (into {} (map (fn [[id needs]] [id (set/difference needs ready)])) (apply dissoc remaining ready))
               (conj layers ready))))))

(defn participant-blocks [sides]
  (reduce (fn [blocks side]
            (let [{joined true separate false} (group-by #(boolean (some side %)) blocks)]
              (conj (vec separate) (reduce set/union side joined)))) [] sides))

(defn ordered-members [members edges block appearances]
  ;; At the left edge of a block, an incoming arrow must meet the members it
  ;; produces. At the right edge, the same rule applies to outgoing reactants.
  (let [needs (reduce (fn [needs [before after]]
                        (reduce #(update %1 %2 set/union before) needs after))
                      (zipmap members (repeat #{}))
                      (concat (for [{:keys [to products]} edges :when (= block to)] [products (set/difference members products)])
                              (for [{:keys [from reactants]} edges :when (= block from)] [(set/difference members reactants) reactants])))
        priority #(conj (:center (appearances %)) %)
        layers (rank-layers needs "Separate co-participants whose reaction arrows need conflicting positions")]
    (vec (mapcat #(sort-by priority %) layers))))

(defn block-items [document members appearances separators]
  (let [pairs (mapv set (partition 2 1 members))
        centers (mapv (fn [[a b]] (/ (+ (first (:center (appearances a))) (first (:center (appearances b)))) 2))
                      (partition 2 1 members))
        slots (reduce (fn [result [id sides]]
                        (let [item (object-items id)
                              x (first (arrange/center (arrange/bounds document item)))
                              options (filter (fn [i] (and (not (contains? result i))
                                                           (every? #(set/subset? (pairs i) %) sides))) (range (count pairs)))]
                          (when (empty? options)
                            (throw (ex-info "Put linked plus signs between the molecules on the same side of their arrow" {})))
                          (assoc result (first (sort-by #(abs (- x (centers %))) options)) item)))
                      {} (sort-by key separators))]
    (into [] (mapcat (fn [[i member]] (cond-> [(:primary (appearances member))] (slots i) (conj (slots i)))))
          (map-indexed vector members))))

(defn- cycle-order [edges]
  (let [n (count edges)
        next-block (into {} (map (juxt :from :to)) edges)]
    (when (and (> n 1) (= n (count next-block)) (= (set (keys next-block)) (set (vals next-block))))
      (let [order (vec (take n (iterate next-block (:from (first edges)))))]
        (when (= n (count (set order))) order)))))

(defn- connected-blocks [edges start]
  (loop [pending [start] seen #{}]
    (if-let [block (peek pending)]
      (if (seen block)
        (recur (pop pending) seen)
        (recur (into (pop pending) (edges block)) (conj seen block)))
      seen)))

(defn- strongly-connected [blocks edges]
  (let [links (fn [from to] (reduce (fn [result edge] (update result (from edge) (fnil conj []) (to edge))) {} edges))
        forwards (links :from :to)
        backwards (links :to :from)]
    (loop [remaining (into (sorted-set) blocks) components []]
      (if-let [start (first remaining)]
        (let [component (set/intersection (connected-blocks forwards start) (connected-blocks backwards start))]
          (recur (reduce disj remaining component) (conj components component)))
        components))))

(defn- unassigned-end [index side]
  ;; Like molecule block keys, these sort as vectors of ids. Atom ids are positive.
  [(- (+ 1 (* 2 index) side))])

(defn- open-end-rows [document edges]
  (into {}
        (for [{:keys [step from to reactants products]} edges
              :let [arrow (get-in document [:objects (first (:arrows step))])
                    [left right] (if (points-backward? step arrow)
                                   ((juxt :to :from) arrow)
                                   ((juxt :from :to) arrow))]
              [id molecules point] [[from reactants left] [to products right]]
              :when (empty? molecules)]
          [id {:elements [] :width 0 :height 0 :gap 0 :reference-point point}])))

(defn route-geometry [document steps unit companions]
  (let [sides (mapv (fn [step] (mapv (fn [role] (into #{} (map #(vec (sort %))) (role step)))
                                    m/reaction-molecule-roles)) steps)
        blocks (into {} (map (fn [members] [(first (sort members)) members]))
                     (participant-blocks (filter seq (mapcat identity sides))))
        owner (into {} (for [[id members] blocks member members] [member id]))
        appearances (into {} (for [member (keys owner)] [member (appearance document (atom-items document member) companions)]))
        gap (* 0.6 unit)
        edges (mapv (fn [index step [left right]]
                      {:step step
                       :from (or (owner (first left)) (unassigned-end index 0))
                       :to (or (owner (first right)) (unassigned-end index 1))
                       :reactants left :products right :conditions (step-conditions document step gap companions)})
                    (range) steps sides)
        separators (reduce (fn [result {:keys [step from to reactants products]}]
                             (let [lanes (plus-lanes document [step])]
                               (reduce (fn [result [block ids side]]
                                        (when (and (seq ids) (empty? side))
                                          (throw (ex-info "Put linked plus signs between the molecules on the same side of their arrow" {})))
                                         (reduce #(update-in %1 [block %2] (fnil conj []) side) result ids))
                                       result [[from (lanes 0) reactants] [to (lanes 1) products]]))) {} edges)
        rows (into (open-end-rows document edges)
                   (for [[id members] blocks
                         :let [order (ordered-members members edges id appearances)]]
                     [id (row document (block-items document order appearances (separators id)) gap companions)]))
        caps (mapcat (comp vals :conditions) edges)
        _ (distinct-artwork! (concat (vals rows) caps) (mapcat :arrows steps))]
    {:rows rows :edges edges :caption-height (reduce max 0 (map :height caps))}))

(defn- column-layout [document {:keys [rows edges] :as geometry}]
  (let [box #(row-box document (rows %))
        needs (reduce (fn [result {:keys [from to]}] (update result to conj from))
                      (zipmap (keys rows) (repeat #{})) edges)
        columns (rank-layers needs "Arrange the steps around a shared intermediate separately")
        columns (mapv #(vec (sort-by (fn [id] [(second (arrange/center (box id))) id]) %)) columns)
        first-rows (map rows (first columns))
        items (into #{} (mapcat row-items) first-rows)
        origin (if (seq items)
                 (arrange/bounds document items)
                 (v/points-box (map :reference-point first-rows)))]
    (assoc geometry :columns columns :origin origin)))

(defn- column-height [rows ids gap]
  (+ (reduce + (map (comp :height rows) ids)) (* gap (dec (count ids)))))

(defn column-heights [rows ids center gap]
  (first (reduce (fn [[heights top] id]
                   (let [height (:height (rows id))]
                     [(assoc heights id (+ top (/ height 2))) (+ top height gap)]))
                 [{} (- center (/ (column-height rows ids gap) 2))] ids)))

(defn arrow-ports [edges rows heights side opposite unit]
  (into {}
        (for [[id connected] (group-by (comp side second) (map-indexed vector edges))
              :let [n (count connected)
                    gap (min (* 1.1 unit) (/ (max (* 0.95 unit) (:height (rows id))) n))]
              [position [index _]] (map-indexed vector (sort-by (juxt (comp heights opposite second) first) connected))]
          [index (+ (heights id) (* gap (- position (/ (dec n) 2))))])))

(defn place-route-step [document {:keys [step conditions]} from to unit & [normal-offset?]]
  (let [length (v/distance from to)
        [cosine sine] (v/normalize (v/displacement from to) 1)
        gap (* 0.62 unit)
        shafts (parallel-shafts document step length gap)
        items (into #{} (map #(vector :objects %)) (:arrows step))
        [_ top _ bottom] (arrange/bounds (update document :objects merge shafts) items)
        into-drawing (fn [[x y]] (v/translate from [(+ (* cosine x) (* (- sine) y)) (+ (* sine x) (* cosine y))]))
        [cx cy] (into-drawing [(/ length 2) 0])
        normal [(- sine) cosine]
        above-side (if (or (< cosine -1e-8) (and (< (abs cosine) 1e-8) (pos? sine))) 1 -1)
        place-caption (fn [document [role {:keys [width height] :as caption}]]
                        (let [side (if (= role :above) above-side (- above-side))
                              extent (+ (* (abs sine) (/ width 2)) (* (abs cosine) (/ height 2)))
                              clearance (+ gap extent (if (neg? side) (- top) bottom))
                              [x y] (if normal-offset?
                                      (v/translate [cx cy] (v/scale normal (* side clearance)))
                                      [cx (+ cy (* side (/ clearance cosine)))])]
                          (place-row document caption (- x (/ width 2)) y)))]
    (reduce place-caption
            (update document :objects merge (update-vals shafts #(m/transform-object % into-drawing)))
            conditions)))

(defn- column-ranks [columns]
  (into {} (for [[i ids] (map-indexed vector columns) id ids] [id i])))

(defn- column-positions [{:keys [rows edges columns origin caption-height bypass]} unit spacing]
  (let [[left _ :as origin] origin
        center (second (arrange/center origin))
        lane-gap (* spacing (+ (* 2.5 unit) (* 3.5 caption-height)))
        bypass-gap (* spacing 1.5 (+ unit caption-height))
        heights (into {} (for [[rank ids] (map-indexed vector columns)
                               :let [offset (if (contains? (:ranks bypass) rank)
                                              (* (:side bypass) (+ (/ (column-height rows ids lane-gap) 2) bypass-gap))
                                              0)]
                               entry (column-heights rows ids (+ center offset) lane-gap)]
                           entry))
        from-y (arrow-ports edges rows heights :from :to unit)
        to-y (arrow-ports edges rows heights :to :from unit)
        ranks (column-ranks columns)
        column-gap (fn [rank]
                     (reduce max (* 5 unit)
                             (for [[i {:keys [from to conditions]}] (map-indexed vector edges)
                                   :when (<= (ranks from) rank (dec (ranks to)))
                                   :let [width (reduce max (map :width (vals conditions)))]]
                               (max (+ width (* 3 unit)) (* 1.3 (abs (- (from-y i) (to-y i))))))))
        widths (mapv #(reduce max (map (comp :width rows) %)) columns)
        starts (vec (reductions + left (map-indexed #(+ %2 (* spacing (column-gap %1))) widths)))
        positions (update-vals ranks (fn [rank] (starts rank)))]
    {:lefts positions :heights heights :from-y from-y :to-y to-y}))

(defn- place-column-rows [document rows {:keys [lefts heights]}]
  (reduce (fn [doc [id x]] (place-row doc (rows id) x (heights id))) document lefts))

(defn- route-chords [{:keys [rows edges]} {:keys [lefts from-y to-y]} unit]
  (let [margin (* unit 0.9)]
    (mapv (fn [i {:keys [from to]}]
            [[(+ (lefts from) (:width (rows from)) margin) (from-y i)]
             [(- (lefts to) margin) (to-y i)]])
          (range) edges)))

(defn place-route [document {:keys [rows edges] :as geometry} unit spacing]
  (let [positions (column-positions geometry unit spacing)
        placed (place-column-rows document rows positions)]
    (reduce (fn [doc [edge [tail head]]] (place-route-step doc edge tail head unit))
            placed (map vector edges (route-chords geometry positions unit)))))

(defn- route-crossings [geometry unit]
  ;; Use the actual ports, so steps spanning more than one column count too.
  (let [chords (route-chords geometry (column-positions geometry unit 1) unit)
        segments (map-indexed (fn [i chord] {:axis chord :id i :depth i :nodes #{}}) chords)]
    (transduce (map count) + (vals (crossings/intersections segments)))))

(defn- column-order-fractions [column]
  (into {} (map-indexed (fn [i id] [id (/ (+ i 0.5) (count column))])) column))

(defn- sweep-column-order [columns edges forwards?]
  (let [[near far] (if forwards? [:from :to] [:to :from])
        neighbours (group-by far edges)
        indices (range (count columns))]
    (first
     (reduce (fn [[ordered ranks] i]
               (let [ids (columns i)
                     position (fn [id]
                                (if-let [positions (seq (keep (comp ranks near) (neighbours id)))]
                                  (/ (reduce + positions) (count positions))
                                  (ranks id)))
                     updated (vec (sort-by position ids))]
                 [(assoc ordered i updated) (into ranks (column-order-fractions updated))]))
             [columns (into {} (mapcat column-order-fractions) columns)]
             (if forwards? indices (reverse indices))))))

(defn- adjacent-column-orders [columns]
  ;; Prefer to keep the order of earlier stages when either swap works.
  (for [rank (reverse (range (count columns)))
        :let [column (columns rank)]
        i (range (dec (count column)))
        :let [j (inc i)]]
    (assoc columns rank (assoc column i (column j) j (column i)))))

(defn- fewer-crossings [{:keys [columns edges] :as geometry} unit]
  (let [score #(route-crossings (assoc geometry :columns %) unit)
        improve (fn [start]
                  (loop [order start n (score start)]
                    (if-let [[reordered crossings]
                             (when (pos? n)
                               (some (fn [candidate]
                                       (let [crossings (score candidate)]
                                         (when (< crossings n) [candidate crossings])))
                                     (adjacent-column-orders order)))]
                      (recur reordered crossings)
                      [n order])))
        best (reduce (fn [[crossings :as best] forwards?]
                       (if (zero? crossings)
                         (reduced best)
                         (let [[n :as candidate] (improve (sweep-column-order columns edges forwards?))]
                           (if (< n crossings) candidate best))))
                     (improve columns) [true false])]
    (assoc geometry :columns (second best))))

(defn- route-bypass [document {:keys [rows edges columns]}]
  (let [ranks (column-ranks columns)
        spans (for [{:keys [from to step]} edges
                    :let [skipped (range (inc (ranks from)) (ranks to))]
                    :when (seq skipped)]
                [skipped (get-in document [:objects (first (:arrows step))])])]
    (when (seq spans)
      (let [lean (reduce + (for [[skipped {:keys [from to]}] spans
                                 :let [[left right] (sort-by first [from to])
                                       axis (v/normalize (v/displacement left right) 1)]
                                 rank skipped id (columns rank) item (:elements (rows id))]
                             (crossings/cross axis (v/displacement left (:center item)))))]
        {:ranks (into #{} (mapcat first) spans) :side (if (neg? lean) -1 1)}))))

(defn- cycle-directions [centres]
  (let [n (count centres)]
    (if (= n 2)
      [[-1 0] [1 0]]
      (let [area (reduce + (map (fn [[[x y] [u v]]] (- (* x v) (* y u)))
                                (partition 2 1 (conj centres (first centres)))))
            step (/ (* (if (< area -1e-8) -2 2) js/Math.PI) n)]
        (mapv (fn [i] (let [angle (* i step)] [(js/Math.sin angle) (- (js/Math.cos angle))])) (range n))))))

(defn- row-radius [{:keys [width height]} axis]
  (v/inner-product [(/ width 2) (/ height 2)] (mapv abs axis)))

(defn- cycle-geometry [document {:keys [rows] :as geometry} cycle]
  (assoc geometry :cycle cycle
         :centres (mapv #(arrange/center (arrange/bounds document (row-items (rows %)))) cycle)))

(defn- loop-ports [{:keys [rows edges]} directions unit]
  (let [margin (* 0.85 unit)]
    (mapv (fn [{:keys [from to conditions] :as edge}]
            (let [chord (v/displacement (directions from) (directions to))
                  axis (v/normalize chord 1)
                  tail (+ margin (row-radius (rows from) axis))
                  head (+ margin (row-radius (rows to) axis))
                  label-width (reduce max 0 (map #(* 2 (row-radius % axis)) (vals conditions)))]
              (assoc edge :axis axis :tail tail :head head
                     :radius (/ (+ tail head (max (* 3 unit) (+ label-width unit))) (v/len chord)))))
          edges)))

(defn- cycle-layout [{:keys [cycle centres] :as geometry} unit rotation]
  (let [directions (zipmap cycle (map #(v/rotate-degrees % rotation) (cycle-directions centres)))
        ports (loop-ports geometry directions unit)
        lanes (if (= 2 (count cycle))
                (let [first-row (first cycle)
                      inside (for [{:keys [from conditions]} ports
                                   :let [role (if (= from first-row) :below :above)]]
                               (:height (conditions role)))
                      gap (+ (* 0.7 unit) (reduce max 0 inside))]
                  (mapv (fn [{:keys [from]}] [0 (if (= from first-row) (- gap) gap)]) ports))
                (vec (repeat (count ports) [0 0])))]
    {:directions directions :centre (v/scale (reduce v/translate centres) (/ 1 (count cycle)))
     :radius (reduce max (map :radius ports)) :ports ports :lanes lanes}))

(defn overlap? [gap [l1 t1 r1 b1] [l2 t2 r2 b2]]
  (and (< l1 (+ r2 gap)) (< l2 (+ r1 gap)) (< t1 (+ b2 gap)) (< t2 (+ b1 gap))))

(defn route-clear? [document {:keys [rows edges cycle separate-shafts?]} unit]
  (let [gap (* 0.22 unit)
        boxes (vec (for [row (concat (vals rows) (mapcat (comp vals :conditions) edges))
                         :when (seq (:elements row))]
                     (arrange/bounds document (into #{} (mapcat :primary) (:elements row)))))
        ink (mapv (fn [{:keys [step]}] (into [] (mapcat #(drawing/object-ink-boxes document %)) (:arrows step))) edges)]
    (and (not-any? true? (for [i (range (count boxes)) j (range (inc i) (count boxes))]
                           (overlap? gap (boxes i) (boxes j))))
         (not-any? (fn [box] (some #(overlap? gap box %) boxes)) (mapcat identity ink))
         (or (not (or cycle separate-shafts?))
             (not-any? true? (for [i (range (count ink)) j (range (inc i) (count ink))
                                   a (ink i) b (ink j)]
                               (overlap? gap a b)))))))

(defn- loop-orientations [directions external angles & [authored]]
  (let [ports (concat (for [{:keys [from]} external :when (directions from)] [from 1])
                      (for [{:keys [to]} external :when (directions to)] [to -1]))
        score (fn [angle]
                (let [facing (map (fn [[id side]] (* side (first (v/rotate-degrees (directions id) angle)))) ports)
                      alignment (reduce + (for [[id axis] authored]
                                            (v/inner-product axis (v/rotate-degrees (v/normalize (directions id) 1) angle))))]
                  [(- (reduce min 1 facing)) (- (reduce + facing)) (- alignment) (abs angle)]))]
    (vec (sort-by score angles))))

(def ^:private loop-angles [0 30 -30 60 -60 90 -90 120 -120 150 -150 180])

(defn- loop-lanes [ports unit]
  (into {}
        (for [entries (vals (group-by (fn [[_ {:keys [from to]}]] (set [from to])) (map-indexed vector ports)))
              :let [[x y] (:axis (second (first entries)))
                    normal [(- y) x]
                    clearance (reduce max 0 (for [[_ {:keys [conditions]}] entries row (vals conditions)]
                                              (* 2 (row-radius row normal))))
                    gap (+ (* 0.9 unit) clearance)
                    middle (/ (dec (count entries)) 2)]
              [i [id _]] (map-indexed vector entries)]
          [id (v/scale normal (* gap (- i middle)))])))

(defn- place-loop [document {:keys [rows]} {:keys [directions centre ports radius lanes]} unit spacing]
  (let [positions (update-vals directions #(v/translate centre (v/scale % (* spacing radius))))
        placed (reduce-kv (fn [doc id [x y]]
                            (let [row (rows id)] (place-row doc row (- x (/ (:width row) 2)) y)))
                          document positions)]
    (reduce (fn [doc [i {:keys [from to axis tail head] :as edge}]]
              (let [lane (v/scale (lanes i) spacing)
                    end (fn [id offset]
                          (v/translate (positions id) (v/translate lane (v/scale axis offset))))]
                (place-route-step doc edge (end from tail) (end to (- head)) unit true)))
            placed (map-indexed vector ports))))

(defn- cycle-options [document geometry cycle external unit]
  (let [{:keys [centres] :as geometry} (cycle-geometry document geometry cycle)
        directions (zipmap cycle (cycle-directions centres))
        angles (loop-orientations directions external (if (= 2 (count cycle)) [0 180] loop-angles))]
    {:geometry geometry :poses (mapv #(cycle-layout geometry unit %) angles)}))

(defn- network-options [document {:keys [rows edges] :as geometry} external unit]
  (when (some #(= (:from %) (:to %)) edges)
    (throw (ex-info "Separate co-participants whose reaction arrows need conflicting positions" {})))
  (let [centres (update-vals rows #(arrange/center (row-box document %)))
        centre (v/scale (reduce v/translate (vals centres)) (/ 1 (count centres)))
        authored (update-vals centres #(v/normalize (v/displacement centre %) 1))
        positions (vec (network/positions centres edges))
        poses (for [pose positions
                    angle (loop-orientations pose external loop-angles authored)
                    :let [directions (update-vals pose #(v/rotate-degrees % angle))
                          ports (loop-ports geometry directions unit)]]
                {:centre centre :directions directions :ports ports
                 :radius (reduce max (map :radius ports)) :lanes (loop-lanes ports unit)})]
    {:geometry geometry :poses (vec poses)}))

(defn- connected-layout [document {:keys [rows edges]} components unit]
  (let [owners (into {} (for [component components :let [owner (first (sort component))] id component] [id owner]))
        {:keys [internal external]} (group-by (fn [{:keys [from to]}]
                                                (if (= (owners from) (owners to)) :internal :external)) edges)
        cycles (into {} (for [[id edges] (group-by (comp owners :from) internal)
                              :let [members (into #{} (mapcat (juxt :from :to)) edges)
                                    geometry {:rows (select-keys rows members) :edges edges}]]
                          [id (if-let [cycle (cycle-order edges)]
                                (cycle-options document geometry cycle external unit)
                                (network-options document geometry external unit))]))]
    {:owners owners :cycles cycles :external (vec external)}))

(defn- clear-row-end [row centre port axis unit]
  (v/translate port (v/scale axis (+ (* 0.85 unit) (row-radius row axis)
                                     (v/inner-product axis (v/displacement port centre))))))

(defn- place-external-steps [document rows edges {:keys [lefts heights]} unit]
  (let [centres (into {} (for [[id row] rows]
                          [id (if (:reference-point row)
                                [(lefts id) (heights id)]
                                (arrange/center (row-box document row)))]))
        heights (update-vals centres second)
        from-y (arrow-ports edges rows heights :from :to unit)
        to-y (arrow-ports edges rows heights :to :from unit)]
    (reduce (fn [doc [i {:keys [from to] :as edge}]]
              (let [source [(first (centres from)) (from-y i)]
                    destination [(first (centres to)) (to-y i)]
                    axis (v/normalize (v/displacement source destination) 1)]
                (place-route-step doc edge
                                  (clear-row-end (rows from) (centres from) source axis unit)
                                  (clear-row-end (rows to) (centres to) destination (v/invert axis) unit)
                                  unit true)))
            document (map-indexed vector edges))))

(defn- place-connected [document {:keys [rows caption-height]} {:keys [owners cycles external]} unit spacing candidate]
  ;; Place each loop once. Its full drawn extent controls column spacing,
  ;; while each branch still connects to the actual participant inside it.
  (let [local (reduce (fn [doc {:keys [geometry poses]}]
                        (place-loop doc geometry (poses (mod candidate (count poses))) unit spacing))
                      document (vals cycles))
        blocks (into {} (for [[id members] (group-by owners (keys rows))]
                          [id (if-let [{:keys [geometry]} (cycles id)]
                                (let [items (concat (map row-items (vals (:rows geometry)))
                                                    (map row-items (mapcat (comp vals :conditions) (:edges geometry)))
                                                    [(into #{} (map #(vector :objects %)) (mapcat (comp :arrows :step) (:edges geometry)))])]
                                  (row local [(into #{} cat items)] 0))
                                (rows (first members)))]))
        edges (mapv #(-> % (update :from owners) (update :to owners)) external)
        columns (column-layout local {:rows blocks :edges edges :caption-height caption-height})
        positions (column-positions columns unit spacing)
        placed (place-column-rows local blocks positions)]
    (place-external-steps placed rows external positions unit)))

(defn arrange-route [document steps unit companions clear?]
  (let [{:keys [rows edges] :as geometry} (route-geometry document steps unit companions)
        cycle (cycle-order edges)
        components (when-not cycle (strongly-connected (keys rows) edges))
        loops? (or cycle (some #(> (count %) 1) components))
        try-spacing (fn [positions options verify]
                      (some (fn [args] (let [drawing (apply positions args)]
                                         (when (and (route-clear? drawing verify unit) (clear? drawing))
                                           drawing))) options))
        spacings [1 1.25 1.6 2 2.6]]
    (cond
      cycle (let [geometry (cycle-geometry document geometry cycle)
                  loop (cycle-layout geometry unit 0)]
              (try-spacing #(place-loop document geometry loop unit %) (map vector spacings) geometry))
      loops? (let [layout (connected-layout document geometry components unit)
                   choices (map (comp count :poses) (vals (:cycles layout)))
                   attempts (reduce max 0 choices)
                   turns (count loop-angles)]
               (when (every? pos? choices)
                 (try-spacing #(place-connected document geometry layout unit %1 %2)
                              ;; Give a balanced layout room to clear long captions before trying another perimeter.
                              (for [start (range 0 attempts turns) spacing spacings
                                    candidate (range start (min attempts (+ start turns)))]
                                [spacing candidate])
                              (assoc geometry :cycle true))))
      :else (let [columns (column-layout document geometry)
                  orderings #(distinct [(fewer-crossings % unit) %])
                  place #(place-route document %1 unit %2)]
              (or (try-spacing place (for [layout (orderings columns) spacing [1 1.25 1.6]] [layout spacing]) geometry)
                  (when-let [{:keys [side] :as bypass} (route-bypass document columns)]
                    ;; A direct step can span an otherwise centred intermediate.
                    ;; Move the skipped columns to either side of the spanning shaft.
                    (let [layouts (mapcat #(orderings (assoc columns :bypass (assoc bypass :side %))) [side (- side)])]
                      (try-spacing place (for [spacing spacings layout layouts] [layout spacing])
                                   (assoc geometry :separate-shafts? true)))))))))

(defn sequence? [steps]
  (let [members (fn [side] (set (map set side)))
        lanes (into [(:reactants (first steps))] (map :products) steps)]
    (and (apply distinct? (map set (mapcat identity lanes)))
         (every? (fn [[a b]] (and (seq (:products a)) (= (members (:products a)) (members (:reactants b)))))
                 (partition 2 1 steps)))))

(defn- rectangular-ink? [{:keys [box contours]}]
  (and (= 1 (count contours))
       (= (set (first contours)) (set (v/box-corners box)))))

(defn- layout-object-ink [document [id {:keys [kind filled? dashed?] :as object}]]
  (when-not (m/background-artwork? document id)
    (let [regions (if (= :arrow kind) (drawing/arrow-paint-regions document object)
                    (drawing/object-ink-regions document id))]
      (cond
        (= :arrow kind)
        (map #(if (rectangular-ink? %) (select-keys % [:box]) %) regions)

        (and (= :shape kind) filled? (not dashed?) (rectangular-ink? (first regions)))
        [{:box (first (drawing/object-ink-boxes document id))}]

        (= :svg-artwork kind)
        (map (fn [{:keys [box] :as region}]
               (if (rectangular-ink? region)
                 (let [[frame & others] (drawing/object-ink-boxes document id)]
                   ;; Preserve exact document coordinates for a solid rectangular panel.
                   {:box (if (and frame (not (seq others))
                                  (every? #(<= (abs %) (/ 1 polygon/precision)) (map - frame box)))
                           frame box)})
                 region))
             regions)

        :else (map #(if (rectangular-ink? %) (select-keys % [:box]) %) regions)))))

(defn- moving-object-ink [document [id object :as entry]]
  ;; Shafts already have short stroke boxes. Reuse these when fitting the
  ;; full route so a long curve does not need polygon sweeps at every offset.
  (if (= :arrow (:kind object))
    (map #(hash-map :box %) (drawing/object-ink-boxes document id))
    (layout-object-ink document entry)))

(defn- placement-ink [document base items]
  (let [atoms (m/selection-nodes document items)
        ownership (fn [[id {:keys [anchors]}]]
                    (if (items [:objects id]) :moving
                      (let [ends (map #(m/selection-nodes document [(:item %)]) (vals anchors))]
                        (cond
                          (and (= 2 (count ends)) (every? #(and (seq %) (every? atoms %)) ends)) :moving
                          (some #(some atoms %) ends) :attached
                          :else :stationary))))
        objects (group-by ownership (:objects document))
        components (m/components document)
        molecules (group-by #(if (some atoms %) :moving :stationary) components)
        owners (into {} (for [ids components id ids] [id ids]))
        bonds (reduce-kv (fn [by-molecule id bond]
                           (update by-molecule (owners (first (:nodes bond))) (fnil conj []) id))
                         {} (:bonds document))
        molecule-boxes (fn [role]
                         (mapv #(drawing/bounds-with-bond-ink document % [] (bonds %) base) (molecules role)))]
    (mapv (fn [[role ink]]
            (into (mapv #(hash-map :box %) (molecule-boxes role))
                  (mapcat #(ink document %)) (objects role)))
          [[:moving moving-object-ink] [:stationary layout-object-ink]])))

(defn- collision-offsets [[l t r b] [x y xx yy] gap]
  [(- x r gap) (- y b gap) (+ (- xx l) gap) (+ (- yy t) gap)])

(defn- clear-offset-on-ray [boxes direction limit]
  (let [end (v/scale direction limit)
        intervals (sort-by first (keep #(v/segment-box-interval [0 0] end %) boxes))]
    (loop [position 0 [[enter leave] & more] intervals]
      (if (or (nil? enter) (> enter position))
        (when (<= 0 position 1) (v/scale end position))
        (recur (max position (+ leave (/ 0.01 limit))) more)))))

(defn- ordinate-coverage [ordinates]
  ;; Each tree node counts intervals covering its full range. Its best
  ;; ordinate is the free one nearest zero, or the sentinel if fully covered.
  (let [n (count ordinates)
        size (loop [p 1] (if (< p n) (recur (* 2 p)) p))
        ys (js/Float64Array.from (into-array (conj ordinates js/Infinity)))
        cover (js/Int32Array. (* 2 size))
        best (js/Int32Array. (* 2 size))
        nearest (fn [node]
                  (let [left (aget best (* 2 node)) right (aget best (inc (* 2 node)))]
                    (if (< (abs (aget ys left)) (abs (aget ys right))) left right)))]
    (dotimes [i size] (aset best (+ size i) (min i n)))
    (doseq [node (range (dec size) 0 -1)] (aset best node (nearest node)))
    (letfn [(change [node left right from to difference]
              (if (and (<= from left) (<= right to))
                (aset cover node (+ (aget cover node) difference))
                (let [mid (quot (+ left right) 2)]
                  (when (< from mid) (change (* 2 node) left mid from to difference))
                  (when (> to mid) (change (inc (* 2 node)) mid right from to difference))))
              (aset best node (cond (pos? (aget cover node)) n
                                    (= (inc left) right) left
                                    :else (nearest node))))]
      {:update! (fn [from to difference] (change 1 0 size from to difference))
       :nearest (fn [] (aget ys (aget best 1)))})))

(defn- refine-clear-offset [boxes seed]
  (let [radius (v/len seed)
        nearby (filterv #(v/boxes-intersect? % [(- radius) (- radius) radius radius]) boxes)
        ys (vec (sort (into #{0} (mapcat (juxt second peek)) nearby)))
        indices (zipmap ys (range))
        {:keys [update! nearest]} (ordinate-coverage ys)
        events (for [[l t r b] nearby
                     :let [from (inc (indices t)) to (indices b)]
                     :when (< from to)
                     [x difference] [[l 1] [r -1]]]
                 [x difference from to])
        columns (partition-by first (sort-by first (cons [0 0 0 0] events)))]
    ;; At an edge, a rectangle ending or beginning there leaves the edge free.
    (reduce (fn [best column]
              (let [x (ffirst column)]
                (doseq [[_ difference from to] column :when (neg? difference)] (update! from to difference))
                (let [candidate [x (nearest)]
                      closest (if (< (v/len-squared candidate) (v/len-squared best)) candidate best)]
                  (doseq [[_ difference from to] column :when (pos? difference)] (update! from to difference))
                  closest)))
            seed columns)))

(defn- box-clear-offset [blockers limit]
  (let [directions [[0 1] [0 -1] [1 0] [-1 0] [1 1] [-1 1] [1 -1] [-1 -1]]
        seed (first (sort-by v/len-squared
                             (keep #(clear-offset-on-ray blockers (v/normalize % 1) limit) directions)))]
    (refine-clear-offset blockers seed)))

(defn- pad-box [box padding]
  (mapv + box [(- padding) (- padding) padding padding]))

(defn- reflect-box [[l t r b]] [(- r) (- b) (- l) (- t)])

(defn- translate-contours [contours offset]
  (mapv #(mapv (partial v/translate offset) %) contours))

(defn- offset-collides? [[moving stationary] offset padding]
  (let [{moving-box :box moving-ink :contours} moving
        {fixed-box :box fixed-ink :contours} stationary
        projected (v/offset-box moving-box offset)]
    (when (overlap? padding projected fixed-box)
      (cond
        (and moving-ink fixed-ink)
        (polygon/padded-overlap? (translate-contours moving-ink offset) fixed-ink padding)

        fixed-ink (drawing/ink-contact? {:box (pad-box projected padding)} stationary)
        moving-ink (let [local (v/offset-box fixed-box (v/scale offset -1))]
                     (drawing/ink-contact? moving {:box (pad-box local padding)}))
        :else true))))

(defn- forbidden-offset [[{a :box a-ink :contours} {b :box b-ink :contours}] padding]
  (if a-ink
    (let [reflected (mapv #(mapv (fn [p] (v/scale p -1)) %) a-ink)]
      (if b-ink [:paint [b-ink reflected padding]]
        [:outline [reflected (pad-box b padding)]]))
    [:outline [b-ink (reflect-box (pad-box a padding))]]))

(defn- nearby-clear-offset [moving stationary unit]
  (let [gap (* 0.32 unit)
        pairs (for [m moving s stationary] [m s])]
    (if-not (some #(offset-collides? % [0 0] gap) pairs) [0 0]
      (let [[l t r b] (v/points-box (mapcat (comp v/box-corners :box) moving))
            [x y xx yy] (v/points-box (mapcat (comp v/box-corners :box) stationary))
            ;; At least one cardinal direction can clear the full stationary envelope.
            limit (+ unit gap (min (- xx l) (- r x) (- yy t) (- b y)))
            ;; A fraction of a point protects the gap on rounded native exports.
            padding (+ gap 0.01)
            relevant (filter (fn [[m s]] (overlap? (+ padding limit) (:box m) (:box s))) pairs)
            {outlined true rectangular false} (group-by (fn [pair] (boolean (some :contours pair))) relevant)
            bounds (fn [[m s]] (collision-offsets (:box m) (:box s) padding))
            rectangles (mapv bounds rectangular)
            offset (if (seq rectangles) (box-clear-offset rectangles limit) [0 0])]
        ;; Preserve the exact rectangular solution when it also clears the painted contours.
        (if (some #(offset-collides? % offset padding) outlined)
          (let [outer (into rectangles (map bounds) outlined)
                ;; A clear move computed from boxes bounds the polygon search.
                radius (+ 0.01 (v/len (box-clear-offset outer limit)))
                near (filter (fn [[m s]] (overlap? (+ padding radius) (:box m) (:box s))) outlined)
                blockers (group-by first (map #(forbidden-offset % padding) near))]
            (polygon/nearest-clear-offset rectangles (map second (:outline blockers)) (map second (:paint blockers))))
          offset)))))

(defn- retain-arrow-endpoints [before after steps]
  (reduce (fn [document id]
            (reduce (fn [document end]
                      (let [path [:objects id end]
                            original (get-in before path)]
                        (if (< (v/distance-squared original (get-in document path)) 1e-16)
                          (assoc-in document path original) document)))
                    document [:from :to]))
          after (mapcat :arrows steps)))

(defn- omit-shared-conditions [document steps scheme]
  (let [ids (into #{} (keep :id) steps)
        arrows (into #{} (mapcat :arrows) steps)
        outside (remove #(or (ids (:id %)) (every? arrows (:arrows %)))
                        (mapcat val (dissoc (:schemes document) scheme)))
        uses (frequencies (mapcat reactions/step-item-claims (concat steps outside)))
        shared? (fn [{:keys [atoms object]}]
                  (if (seq atoms)
                    (some #(> (get uses [:nodes %] 0) 1) atoms)
                    (> (get uses [:objects object] 0) 1)))]
    ;; A shared caption or reagent has one position. Its roles stay in the draft.
    (mapv (fn [step]
            (reduce (fn [step role] (update step role #(into [] (remove shared?) %)))
                    step m/reaction-condition-roles))
          steps)))

(defn- layout-participants [steps]
  (into #{} (map set)
        (concat (mapcat #(mapcat % m/reaction-molecule-roles) steps)
                (keep :atoms (mapcat #(mapcat % m/reaction-condition-roles) steps)))))

(defn- grouped-artwork [{:keys [groups schemes] :as document} steps participants]
  (when (seq groups)
    (let [assigned (into #{} (map #(vector :objects %))
                         (mapcat m/step-objects (concat steps (mapcat val schemes))))]
      (reduce (fn [by-participant id]
                (let [members (groups/leaves groups [:groups id])
                      atoms (m/selection-nodes document members)
                      [owner & others] (filter #(some atoms %) participants)
                      artwork (filter (fn [[kind :as item]]
                                        (and (= :objects kind) (m/layerable-artwork? (get-in document item))))
                                      members)]
                  ;; Nested groups can carry their own captions even inside a group
                  ;; that spans several independently placed parts of the route.
                  (if (and owner (empty? others) (every? owner atoms) (not-any? assigned members) (seq artwork))
                    (update by-participant owner (fnil into #{}) artwork)
                    by-participant)))
              {} (keys groups)))))

(defn- grouped-ink-clear? [document participants route-objects companions unit]
  (let [gap (* 0.22 unit)
        artwork (into {} (for [[owner items] companions]
                           [owner (vec (mapcat #(layout-object-ink document [(second %) (get-in document %)]) items))]))
        chemistry (for [atoms participants]
                    (let [box (arrange/bounds document (atom-items document atoms))]
                      [atoms [{:box (mapv + box [(- gap) (- gap) gap gap])}]]))
        obstacles (concat chemistry artwork [[nil (mapcat #(layout-object-ink document [% (get-in document [:objects %])])
                                                          route-objects)]])]
    (not-any? true?
              (for [[owner regions] artwork
                    [other ink] obstacles :when (not= owner other)
                    region regions
                    obstacle ink]
                (drawing/ink-contact? region obstacle)))))

(defn- tighten-companion-reserve [place]
  (when-let [clear (place 1)]
    ;; Keep a known clear result while narrowing the extra width. Recheck the
    ;; painted geometry at each size since conditions move with their shafts.
    (loop [lower 0 upper 1 clear clear checks 8]
      (if (zero? checks) clear
        (let [middle (/ (+ lower upper) 2)]
          (if-let [candidate (place middle)]
            (recur lower middle candidate (dec checks))
            (recur middle upper clear (dec checks))))))))

(defn- arrange-steps [document steps unit companions clear?]
  (let [linear? (sequence? steps)
        place (if linear?
                (fn [reserve]
                  (let [candidate (place-sequence document steps unit {:companions companions :width-reserve reserve})]
                    (when (clear? candidate) candidate)))
                #(arrange-route document steps unit {:companions companions :width-reserve %} clear?))]
    ;; Try chemical widths first so artwork outside the shafts can use the
    ;; gaps between molecules. Widen the layout if painted regions meet.
    (or (place 0)
        (when (seq companions) (if linear? (tighten-companion-reserve place) (place 1)))
        (throw (ex-info "This route still overlaps after arrangement. Move the crossing part of the drawing manually." {})))))

(defn- route-unit [document steps]
  (let [atoms (into #{} (comp (mapcat #(mapcat % m/reaction-molecule-roles)) cat) steps)
        scales (for [[kind id] (m/molecular-items document atoms) :when (= kind :bonds)]
                 (:bond-length (drawing/style document (get-in document [:bonds id]))))
        arrow-scales (keep #(get-in document [:objects % :style :bond-length]) (mapcat :arrows steps))
        unit #(v/median (filter (fn [value] (and (js/Number.isFinite value) (pos? value))) %))
        standard (:bond-length (drawing/style document {}))
        authored (or (unit scales) (unit arrow-scales) standard)]
    ;; Use bond styles so unusually long bonds and auxiliary artwork do not
    ;; change the intended gaps between the participating molecules.
    (if (< (abs (- authored standard)) 1e-8) standard authored)))

(defn preview-reaction [document steps & [scheme]]
  (let [steps (vec steps)]
    (when-not (seq steps) (throw (ex-info "Add a step before arranging the reaction" {})))
    (doseq [step steps]
      (when-let [error (reactions/step-error document step)] (throw (ex-info error {})))
      (when-not (every? (fn [id]
                          (let [{:keys [from to]} (get-in document [:objects id])]
                            (and from to (> (v/distance from to) 1e-8)))) (:arrows step))
        (throw (ex-info "Give each arrow a tail and head before arranging the reaction" {}))))
    (let [unit (route-unit document steps)
          layout-steps (omit-shared-conditions document steps scheme)
          ;; Lay out a retrosynthetic route target-first while keeping the stored chemical roles.
          layout-steps (if (every? #(reactions/retrosynthetic? (get-in document [:objects %])) (mapcat :arrows steps))
                         (mapv #(assoc % :reactants (:products %) :products (:reactants %) :layout-left-role :products)
                               (rseq layout-steps))
                         layout-steps)
          participants (layout-participants layout-steps)
          companions (grouped-artwork document steps participants)
          route-arrows (into #{} (comp (mapcat :arrows) (map #(vector :objects %))) steps)
          {base :document with-attachments :restore} (mechanism-arrows/defer-anchored-arrows document route-arrows)
          route-objects (when (seq companions)
                          (into #{} (keep (fn [[kind id]] (when (= :objects kind) id)))
                                (reactions/scoped-items document layout-steps)))
          clear? (if (seq companions)
                   #(grouped-ink-clear? (with-attachments %) participants route-objects companions unit)
                   (constantly true))
          arranged (arrange-steps base layout-steps unit companions clear?)
          items (into (into #{} cat (vals companions)) (mapcat reactions/step-items) layout-steps)
          items (into items (m/attached-object-items arranged (m/selection-nodes arranged items)))
          positioned (with-attachments arranged)
          [moving stationary] (placement-ink positioned document items)
          offset (nearby-clear-offset moving stationary unit)
          placed (if (= [0 0] offset) positioned (with-attachments (move-items arranged items offset)))
          fitted (mechanism-arrows/refit-translated-anchors document placed)]
      {:document (retain-arrow-endpoints document fitted steps)
       :items (into (reactions/scoped-items document steps) items)
       :offset offset})))

(defn arrange-reaction [document steps]
  (:document (preview-reaction document steps)))
