(ns molsketch-cljs.construction
  (:require [clojure.set :as set]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.circle-style :as circle-style]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.pick-bounds :as pick-bounds]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]))

(def max-chain-bonds 128)
(def min-ring-size 3)
(def max-ring-size 64)

(defn ring-size? [size]
  (and (js/Number.isInteger size) (<= min-ring-size size max-ring-size)))

(defn ring-radius [size length]
  (/ length (* 2 (js/Math.sin (/ js/Math.PI size)))))

(defn ring-points [anchor size length angle]
  (let [axis (v/rotate-degrees [(ring-radius size length) 0] angle)
        center (v/translate anchor axis)]
    (mapv #(v/translate center (v/rotate-degrees (v/invert axis) (* % (/ 360 size)))) (range size))))

(defn- bond-angles [document atom]
  (let [start (get-in document [:nodes atom :pos])
        position #(get-in document [:nodes % :pos])]
    (sort (map #(mod (v/angle (v/displacement start (position %))) 360)
               (m/neighbours document atom)))))

(defn- angular-gaps [angles]
  (map vector angles (concat (rest angles) [(+ 360 (first angles))])))

(defn open-direction [document atom]
  (if-let [angles (seq (bond-angles document atom))]
    (let [[a b] (apply max-key (fn [[a b]] (- b a)) (angular-gaps angles))]
      (mod (/ (+ a b) 2) 360)) 0))

(defn branch-positions
  "Place the arms of the branch shortcut together in one open sector."
  [document atom]
  (let [position (get-in document [:nodes atom :pos])
        length (get-in document [:style :bond-length])
        angles (bond-angles document atom)
        directions (case (count angles)
                     0 [-90]
                     1 (let [[axis] angles] [(- axis 120) (+ axis 120)])
                     (let [[a b] (apply max-key (fn [[a b]] (js/Math.round (* 1e6 (- b a))))
                                        (reverse (angular-gaps angles)))
                           center (/ (+ a b) 2)
                           half (min 30 (/ (- b a) 3))]
                       [(- center half) (+ center half)]))]
    (mapv #(v/translate position (v/rotate-degrees [length 0] %)) directions)))

(defn polygon-from-edge [start end size side]
  (let [edge (v/displacement start end)
        turn (* (if (= side :left) 1 -1) (/ 360 size))]
    (when (< (v/len edge) 1e-6) (throw (ex-info "A ring cannot be fused onto a zero-length bond" {})))
    (loop [points [start] edge edge]
      (if (= size (count points)) points
        (recur (conj points (v/translate (peek points) edge)) (v/rotate-degrees edge turn))))))

(defn fused-points [document bond size side]
  (let [[a b] (m/ends (get-in document [:bonds bond]))]
    (polygon-from-edge (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos]) size side)))

(defn- unshared-pairs [vertices seams]
  (keep-indexed (fn [i pair] (when-not (contains? seams i) pair)) (v/polygon-edges vertices)))

(defn new-ring-edges [{:keys [points link seams]}]
  (let [exposed (unshared-pairs points seams)]
    (cond->> exposed link (cons link))))

(defonce ^:private bond-axis-indexes (js/WeakMap.))

(defn- bond-axis-index [{:keys [nodes bonds] :as document}]
  (or (.get bond-axis-indexes document)
      (let [axes (map (fn [[id bond]] [id (mapv #(get-in nodes [% :pos]) (m/ends bond))]) bonds)
            index (pick-bounds/index #(v/segment-box (second %) 0) axes)]
        (.set bond-axis-indexes document index)
        index)))

(defn- crossing-bonds
  ([document edges shared-bond] (crossing-bonds document edges shared-bond nil 0))
  ([document edges shared-bond new-atoms radius]
   (let [index (bond-axis-index document)]
     (into (into #{} (for [edge edges
                           [id axis] (pick-bounds/overlapping index (v/segment-box edge 0))
                           :when (and (not= id shared-bond) (crossings/crossing-point [axis edge]))]
                       id))
           (for [point new-atoms
                 [id [a b]] (pick-bounds/nearby index point radius)
                 :when (and (not= id shared-bond) (< (v/distance-line-section a b point) radius))]
             id)))))

(defn- ring-strokes [document edges]
  (let [radius (/ (:line-width (drawing/style document nil)) 2)]
    (map #(vector % radius) edges)))

(defn- existing-artwork [before draft preview]
  (cond-> before
    (not (identical? (:nodes draft) (:nodes preview)))
    (assoc :nodes (select-keys (:nodes preview) (keys (:nodes before))))
    (not (identical? (:objects before) (:objects preview)))
    (assoc :objects (:objects preview))))

(defn- atoms-on-edges [document edges attachments radius]
  (let [index (pick-bounds/atom-index (:nodes document))]
    (into #{}
          (for [edge edges
                [id {:keys [pos]}] (pick-bounds/overlapping index (v/segment-box edge radius))
                :when (and (not (attachments id))
                           (v/stroke-intersects-box? edge radius (v/segment-box [pos pos] 0)))]
            id))))

(defn- enclosed-atoms [document points attachments]
  (let [edges (partition 2 1 (conj points (first points)))
        [left top right bottom] (v/points-box points)]
    (into #{}
          (for [[id {[x y :as point] :pos}] (:nodes document)
                :when (and (not (attachments id)) (<= left x right) (<= top y bottom)
                           (v/inside-polygon? edges point))]
            id))))

(defn- ring-atom-obstacles [document enclosure edges bond attachments]
  (let [radius (/ (:line-width (drawing/style document nil)) 2)
        enclosed (if enclosure (enclosed-atoms document enclosure attachments) #{})
        seam (when (and bond (seq enclosed)) (subvec enclosure 0 2))
        ;; A molecule that already crosses the retained seam can stay in place.
        ;; Its atoms still have to clear the new edges.
        spanning (when seam
                   (reduce (fn [atoms crossing]
                             (into atoms (m/component document (first (m/ends (get-in document [:bonds crossing]))))))
                           #{} (crossing-bonds document [seam] bond)))
        enclosed (set/difference enclosed spanning)
        touching (into (atoms-on-edges document edges attachments radius)
                       (drawing/atom-labels-across document (map #(vector % radius) edges) attachments))]
    (cond-> {}
      (seq enclosed) (assoc :enclosed-atoms enclosed)
      (seq touching) (assoc :colliding-atoms touching))))

(defn side-toward [document bond point]
  (let [[a b] (m/ends (get-in document [:bonds bond]))
        start (get-in document [:nodes a :pos])
        [ex ey] (v/displacement start (get-in document [:nodes b :pos]))
        [px py] (v/displacement start point)
        cross (- (* ex py) (* ey px))]
    (when (> (abs cross) 1e-6) (if (pos? cross) :right :left))))

(defn edge-id [document a b]
  (first (keep (fn [[id bond]] (when (= #{a b} (set (:nodes bond))) id)) (:bonds document))))

(defn- extend-ring-seam [document points tolerance shared previous indices]
  (loop [shared shared previous previous indices indices]
    (if-let [index (first indices)]
      (if (shared index) shared
        (if-let [id (->> (m/neighbours document previous)
                         (remove (set shared))
                         (keep (fn [id]
                                 (let [distance (v/distance-squared (points index) (get-in document [:nodes id :pos]))]
                                   (when (<= distance tolerance) [distance id]))))
                         sort first second)]
          (recur (assoc shared index id) id (next indices))
          shared))
      shared)))

(defn- fused-layout [document bond size side]
  (let [points (fused-points document bond size side)
        [a b] (m/ends (get-in document [:bonds bond]))
        drift (* 0.05 (v/distance (points 0) (points 1)))
        ;; Follow a connected path from each end of the seam. Nearby unrelated
        ;; atoms remain stationary obstacles instead of joining the new ring.
        extend (partial extend-ring-seam document points (* drift drift))
        shared (-> (into [a b] (repeat (- size 2) nil))
                   (extend b (range 2 size))
                   (extend a (range (dec size) 1 -1)))
        seams (into #{} (keep-indexed (fn [i [a b]] (when (and a b (edge-id document a b)) i))) (v/polygon-edges shared))]
    {:points (mapv #(if %2 (get-in document [:nodes %2 :pos]) %1) points shared)
     :shared shared :seams seams}))

(defn consume-hydrogens [document id order]
  (let [{:keys [hydrogen-count] :as node} (get-in document [:nodes id])]
    (if (and (pos? order) (pos? (or hydrogen-count 0)) (atoms/simple-label? node))
      (m/edit-atom document id
                   (atoms/update-node node {:hydrogen-count (max 0 (- hydrogen-count (js/Math.ceil order)))}))
      document)))

(defn- inferred-bond-charge [document id added replaced]
  (let [{:keys [elem charge valence radical hydrogen-count abbreviation]
         :or {charge 0 hydrogen-count 0} :as node} (get-in document [:nodes id])
        candidate ({:B -1 :N 1 :O 1} elem)]
    (when (and (pos? added) candidate (zero? charge) (nil? valence) (nil? abbreviation)
               (zero? (or radical 0)) (atoms/simple-label? node))
      (let [before (+ (m/covalent-bond-order document id) hydrogen-count)
            after (+ before added (- replaced))
            neutral-limit (peek (m/valences elem))]
        (when (and (<= before neutral-limit) (> after neutral-limit)
                   (some #{after} (m/charged-valences [elem candidate])))
          candidate)))))

(defn- set-inferred-charge [document id charge]
  (m/edit-atom document id (atoms/update-node (get-in document [:nodes id]) {:charge charge})))

(defn- add-valence [before document id added covalent?]
  (let [changed (consume-hydrogens document id added)
        replaced (- (get-in before [:nodes id :hydrogen-count] 0)
                    (get-in changed [:nodes id :hydrogen-count] 0))
        charge (when covalent? (inferred-bond-charge before id added replaced))]
    (cond-> changed charge (set-inferred-charge id charge))))

(defn restore-hydrogens [before document id increase]
  (let [{:keys [elem hydrogen-count radical] :as node} (get-in before [:nodes id])]
    (if (and (neg? increase) (int? increase) (or (some? hydrogen-count) (= elem :N))
             (not (pos? (or radical 0))) (atoms/simple-label? node))
      (let [order (m/covalent-bond-order before id)
            hydrogen-count (or hydrogen-count
                               ;; MOL files may specify only the total valence of a substituted aromatic N.
                               (when (and (= elem :N) (= -1 increase) (= 3 order) (= 4 (m/bond-order before id))
                                          (= [1.5 1.5] (mapv :order (m/incident-bonds document id))))
                                 0))]
        (if (and (some? hydrogen-count) (some #{(+ order hydrogen-count)} (m/allowed-valences node)))
          (m/edit-atom document id (atoms/update-node node {:hydrogen-count (- hydrogen-count increase)}))
          document))
      document)))

(defn delete-items
  "Remove drawing items and refresh the hydrogen labels at surviving bond ends."
  [document items & [{:keys [prune-carbons?]}]]
  (let [remove-items (if prune-carbons? m/erase-selection m/delete-selection)
        removed (remove-items document items)
        endpoints (into #{} (comp (remove (comp (:bonds removed) key))
                                  (mapcat (comp :nodes val)) (filter (:nodes removed)))
                        (:bonds document))
        restored (reduce (fn [after atom]
                           (restore-hydrogens document after atom
                                              (- (m/bond-order removed atom) (m/bond-order document atom))))
                         removed endpoints)]
    (drawing/reflow-imported-labels document restored endpoints)))

(defn clear-planar-carbon-stereo [before document endpoints]
  (let [already-multiple (into #{} (comp (filter #(> (:order % 1) 1)) (mapcat :nodes)) (vals (:bonds before)))
        centers (into #{} (filter (fn [id]
                                    (let [node (get-in before [:nodes id])]
                                      (and (= :C (:elem node :C)) (not (:abbreviation node))
                                           (atoms/simple-label? node) (not (already-multiple id)))))) endpoints)
        stale (keep (fn [[id bond]] (when (centers (m/wedged-atom bond)) id)) (:bonds document))
        native? (or (:cdx-source before) (seq (:cdx-imports before)))]
    (m/retain-warnings
     (reduce (fn [doc id]
               (update-in doc [:nodes id]
                          (fn [node]
                            (cond-> (dissoc node :mol-parity :tetrahedral-order :stereo-group :stereo-label :stereo-label-hidden?)
                              native? (assoc :clear-source-stereo? true)))))
             (reduce #(m/edit-bond %1 %2 {:display :solid}) document stale) centers))))

(defn draw-bond [document a b properties]
  (let [connected (m/connect document a b properties)]
    (if (= connected document)
      document
      (let [order (:order properties 1)
            bond (get-in connected [:bonds (m/next-id document)])
            changed (reduce #(add-valence document %1 %2 (m/bond-valence bond %2) (not (m/dative-bond? bond)))
                            connected [a b])]
        (if (> order 1) (clear-planar-carbon-stereo document changed [a b]) changed)))))

(defn unpainted-bond-ends [document id]
  (when-not (seq (drawing/bond-primitives (drawing/bond document id)))
    (get-in document [:bonds id :nodes])))

(defn extend-bond [document atom endpoint properties space?]
  (let [[extended terminal] (m/add-atom document endpoint)
        connected (draw-bond extended atom terminal properties)
        extended (drawing/reflow-imported-labels document connected [atom])]
    (cond-> extended space? (drawing/space-new-bond atom terminal))))

(defn sprout-branches [document atom]
  (let [properties {:order 1 :display :solid}
        [branched tips] (reduce (fn [[doc tips] point]
                                  [(extend-bond doc atom point properties false)
                                   (conj tips (m/next-id doc))])
                                [document []] (branch-positions document atom))]
    {:document (reduce #(drawing/space-new-bond %1 atom %2) branched tips)
     :atoms tips
     :bonds (mapv #(edge-id branched atom %) tips)}))

(defn bond-obstacles [document candidate id]
  (let [paint (vec (drawing/bond-paint-regions candidate id))
        ends (:nodes (get-in candidate [:bonds id]))]
    {:nodes (drawing/atom-label-contact document paint ends)
     :objects (drawing/foreground-artwork-contact document paint)
     :mechanism-arrows (drawing/mechanism-arrow-contact document paint ends)}))

(defn- sprout-obstructed? [{:keys [nodes bonds style] :as document} candidate atom terminal]
  (let [start (:pos (nodes atom))
        end (get-in candidate [:nodes terminal :pos])
        axis [start end]
        clearance (* 0.15 (:bond-length style))]
    (or (some (fn [[id {:keys [pos]}]]
                (and (not= atom id) (< (v/distance-line-section start end pos) clearance)))
              nodes)
        (some (fn [bond]
                (and (not (contains? (:nodes bond) atom))
                     (crossings/crossing-point [axis (mapv (comp :pos nodes) (m/ends bond))])))
              (vals bonds))
        (some seq (vals (bond-obstacles document candidate (edge-id candidate atom terminal)))))))

(defn sprout-bond
  "Choose the clear terminal continuation after spacing the new bond from its label."
  [document atom properties & [{:keys [allow-overlap?]}]]
  (let [[preferred alternate] (m/sprout-positions document atom (:order properties 1))
        extend #(extend-bond document atom % properties true)
        first-choice (extend preferred)]
    (if (and alternate (not allow-overlap?))
      (let [terminal (m/next-id document)]
        (if (sprout-obstructed? document first-choice atom terminal)
          (let [second-choice (extend alternate)]
            (if (sprout-obstructed? document second-choice atom terminal) first-choice second-choice))
          first-choice))
      first-choice)))

(defn multiple-bond-displays [order]
  (case order
    1.5 #{:solid :dash :bold}
    2 #{:solid :dash :bold :wavy}
    #{:solid :dash}))

(defn display-for-order [order display]
  (if (and (> order 1) (not ((multiple-bond-displays order) (or display :solid))))
    :solid
    display))

(defn- change-bond-shape [document id properties]
  (let [before (get-in document [:bonds id])
        order (:order properties (:order before 1))
        display (:display properties (:display before))
        compatible (display-for-order order display)
        properties (cond-> properties
                     (and (or (contains? properties :order) (contains? properties :display))
                          (not= compatible display))
                     (assoc :display compatible))]
    (m/edit-bond document id properties)))

(defn change-bonds [document ids properties]
  (let [ids (distinct (seq ids))
        changed (reduce #(change-bond-shape %1 %2 properties) document ids)
        valences (reduce (fn [updates id]
                           (let [before (get-in document [:bonds id])
                                 after (get-in changed [:bonds id])
                                 shape [:order :double-side :display :display2]
                                 shape-changed? (not= (select-keys before shape) (select-keys after shape))]
                             (reduce (fn [updates atom]
                                       (let [delta (- (m/bond-valence after atom) (m/bond-valence before atom))]
                                         (cond-> (update-in updates [atom :delta] (fnil + 0) delta)
                                           shape-changed? (assoc-in [atom :shape-changed?] true)
                                           (and (pos? delta) (not (m/dative-bond? after)))
                                           (assoc-in [atom :covalent?] true))))
                                     updates (m/ends before))))
                         {} ids)
        ;; Adjacent order changes can offset one another. Adjust each atom from the final bond orders.
        adjusted (reduce-kv (fn [doc atom {:keys [delta covalent?]}]
                              (cond
                                (pos? delta) (add-valence document doc atom delta covalent?)
                                (neg? delta) (restore-hydrogens document doc atom delta)
                                :else doc))
                            changed valences)
        adjusted (drawing/reflow-imported-labels document adjusted
                                               (keep (fn [[id {:keys [delta shape-changed?]}]]
                                                       (when (or shape-changed? (not (zero? delta))) id)) valences))
        planar (into #{} (mapcat (fn [id]
                                   (when (and (= 1 (get-in document [:bonds id :order] 1))
                                              (> (get-in changed [:bonds id :order] 1) 1))
                                     (m/ends (get-in changed [:bonds id]))))) ids)]
    (if (seq planar) (clear-planar-carbon-stereo document adjusted planar) adjusted)))

(defn change-bond [document id properties]
  (change-bonds document [id] properties))

(defn join-identity [node]
  (assoc (select-keys node [:isotope :valence :mass-difference :atom-map])
         :elem (:elem node :C) :charge (:charge node 0) :radical (:radical node 0)))

(defn joinable-single-bond?
  "A single bond can participate in an atom join if any wedge starts at the other end."
  [atom bond]
  (or (m/plain-single-bond? bond)
      (when-let [centre (m/wedged-atom bond)]
        (and (nil? (:query-order bond)) (not= atom centre)))))

(defn join-placeholder?
  "Whether a carbon end can stand for the receiving atom in a join."
  [document atom]
  (let [node (get-in document [:nodes atom])
        bonds (m/incident-bonds document atom)]
    (and (= (join-identity {}) (join-identity node)) (nil? (:hydrogen-count node))
         (<= (count bonds) 1) (every? #(joinable-single-bond? atom %) bonds))))

(defn incident-bonds [document id]
  (into {} (map (fn [bond] [(first (disj (:nodes bond) id)) bond]))
        (m/incident-bonds document id)))

(defn- inferred-hydrogens [document id]
  (m/hydrogens (update-in document [:nodes id] dissoc :hydrogen-count) id))

(defn available-hydrogens [document id]
  (let [fixed (get-in document [:nodes id :hydrogen-count])]
    (if (some? fixed)
      (max 0 (- (inferred-hydrogens document id) fixed))
      (m/hydrogens document id))))

(defn substitutable-bond-room [document id]
  (let [node (get-in document [:nodes id])]
    (if (and (some? (:hydrogen-count node)) (atoms/simple-label? node))
      (inferred-hydrogens document id)
      (available-hydrogens document id))))

(defn- explicit-hydrogens-to-replace [document id added]
  (let [{:keys [hydrogen-count abbreviation] :as node} (get-in document [:nodes id])]
    (when (and (pos? (or hydrogen-count 0)) (nil? abbreviation) (atoms/simple-label? node))
      (let [replaced (- added (available-hydrogens document id))]
        (when (pos? replaced) (min hydrogen-count (js/Math.ceil replaced)))))))

(defn hydrogen-replacements [document attachments]
  (into {} (keep (fn [[id added]]
                   (when-let [replaced (explicit-hydrogens-to-replace document id added)] [id replaced])))
        attachments))

(defn- compatible-join-hydrogens? [document from to]
  (let [counts (map #(get-in document [:nodes % :hydrogen-count]) [from to])]
    (or (apply = counts)
        (every? true? (map (fn [id count]
                             (or (nil? count) (= count (inferred-hydrogens document id))))
                           [from to] counts)))))

(defn- check-join-bonds [document from to]
  (let [source (get-in document [:nodes from])
        target (get-in document [:nodes to])
        outgoing (incident-bonds document from)
        incoming (incident-bonds document to)
        touched #{[:nodes from] [:nodes to]}]
    (when (or (some #(or (:mol-parity %) (:tetrahedral-order %)) [source target])
              (some #(#{from to} (m/wedged-atom %)) (concat (vals outgoing) (vals incoming))))
      (throw (ex-info "Join at an atom without assigned tetrahedral stereochemistry" {})))
    (when (some #(and (#{:unsupported-chemistry :unsupported-mol} (:kind %))
                      (or (nil? (:items %)) (some touched (:items %)))) (:warnings document))
      (throw (ex-info "Resolve the source atom annotations before joining" {})))
    (when (or (and (outgoing to) (not (m/plain-single-bond? (outgoing to))))
              (some (fn [[neighbour bond]]
                      (when-let [existing (incoming neighbour)]
                        (not (and (m/plain-single-bond? bond) (m/plain-single-bond? existing)))))
                    outgoing))
      (throw (ex-info "The join would discard a multiple or stereochemical bond" {})))))

(defn- merge-at-site [document from to {:keys [substitute? infer-charge?]}]
  (check-join-bonds document from to)
  (let [joined (m/join-atoms document from to)
        added (- (m/bond-order joined to) (m/bond-order document to))
        replaced (when substitute? (explicit-hydrogens-to-replace document to added))
        charge (when infer-charge? (inferred-bond-charge document to added (or replaced 0)))
        joined (cond-> (consume-hydrogens joined to (or replaced 0))
                 charge (set-inferred-charge to charge))
        node (get-in joined [:nodes to])
        valences (or (m/allowed-valences node) (when (= :H (:elem node)) [1]))
        order (+ (m/covalent-bond-order joined to) (or (:hydrogen-count node) 0) (m/radical-valence node))]
    (when (and (seq valences) (> order (apply max valences)))
      (throw (ex-info "The join would exceed the atom’s valence" {:atom to})))
    (when (and (:abbreviation node) (not (abbreviations/replaceable? joined to)))
      (throw (ex-info "Expand the abbreviation before adding more attachments" {:atom to})))
    (drawing/reflow-imported-labels document joined #{to})))

(defn drop-atom
  "The dragged atom supplies the chemistry. Its destination supplies the position and bonds."
  [document source target moving]
  (let [a (get-in document [:nodes source])
        b (get-in document [:nodes target])
        delta (v/displacement (:pos a) (:pos b))
        placed (if (= [0 0] delta) document (m/transform-selection document moving #(v/translate % delta)))
        ;; Keep the host vertex for an ordinary skeletal join, including a spiro junction.
        [discard vertex] (if (and (m/skeletal-carbon? a) (m/skeletal-carbon? b))
                           [source target] [target source])
        joined (merge-at-site (abbreviations/remove-shell placed discard) discard vertex
                              {:substitute? true :infer-charge? true})]
    {:document (mechanism-arrows/refit-merged-anchors document joined #{vertex}) :vertex vertex}))

(defn join-atoms
  "Share matching atoms for an explicit join or template placement, keeping the target ID."
  [document from to & [moving]]
  (let [source (get-in document [:nodes from])
        target (get-in document [:nodes to])]
    (when-not (and source target (not= from to))
      (throw (ex-info "Choose two different atoms to join" {})))
    (when-not (every? #(and (atoms/simple-label? %) (nil? (:abbreviation %))) [source target])
      (throw (ex-info "Expand abbreviations or resolve display labels before joining atoms" {})))
    (let [placeholder? (join-placeholder? document from)
          bonded? (seq (m/incident-bonds document to))]
      (when-not (or placeholder? (and (= (join-identity source) (join-identity target))
                                      (compatible-join-hydrogens? document from to)))
        (throw (ex-info "The atoms have different chemical properties" {:reason :incompatible-atoms})))
      (let [component (m/component document from)
            moving (or moving (if (component to) #{[:nodes from]} (m/molecular-items document component)))
            offset (v/displacement (:pos source) (:pos target))
            placed (m/transform-selection document moving #(v/translate % offset))
            joined (merge-at-site placed from to {:substitute? (or (not placeholder?) bonded?)
                                                  :infer-charge? (and placeholder? bonded?)})]
        (mechanism-arrows/refit-merged-anchors document joined #{to})))))

(defn- ring-attachment-charge [document id added]
  (inferred-bond-charge document id added (or (explicit-hydrogens-to-replace document id added) 0)))

(defn ring-bond-room? [document id bonds]
  (let [{:keys [abbreviation] :as node} (get-in document [:nodes id])]
    (if abbreviation
      (<= (+ (count (m/neighbours document id)) bonds) (count (:ports abbreviation [nil])))
      (or (nil? (m/allowed-valences node))
          (>= (substitutable-bond-room document id) bonds)
          (some? (ring-attachment-charge document id bonds))))))

(defn- ring-attachments [{:keys [atom attach-to]} {:keys [shared seams]}]
  (cond
    atom {atom 2}
    attach-to {attach-to 1}
    shared (frequencies (keep identity (mapcat identity (unshared-pairs shared seams))))
    :else {}))

(defn- blocked-ring-atom [document attachments]
  (some (fn [[id added]] (when-not (ring-bond-room? document id added) id)) attachments))

(defn- ring-chemistry [document attachments]
  (let [replaced (hydrogen-replacements document attachments)
        charges (into {} (keep (fn [[id added]]
                                 (when-let [charge (inferred-bond-charge document id added (get replaced id 0))]
                                   [id charge]))) attachments)]
    (cond-> {}
      (seq replaced) (assoc :replaced-hydrogens replaced)
      (seq charges) (assoc :inferred-charges charges))))

(defn preferred-side [document bond size & [layout-source interior-obstruction]]
  (let [ends (m/ends (get-in document [:bonds bond]))
        faces (ring-fills/edge-faces document ends)
        length (get-in document [:style :bond-length])
        rank (fn [side]
               (let [{:keys [points shared] :as layout} (fused-layout document bond size side)
                     attached (into #{} (keep identity) shared)
                     matching-face? (contains? faces side)
                     blocked? (blocked-ring-atom document (ring-attachments nil layout))
                     source (if (and layout-source (not (or matching-face? blocked?))) (layout-source layout) document)
                     edges (new-ring-edges layout)
                     strokes (ring-strokes source edges)
                     atom-obstacles (ring-atom-obstacles source points edges bond attached)
                     interior (when (and interior-obstruction (not (or matching-face? blocked?)))
                                (interior-obstruction source layout attached))]
                 [(if matching-face? 1 0) (if blocked? 1 0)
                  (+ (count (crossing-bonds source edges bond))
                     (count (drawing/foreground-artwork-across source strokes))
                     (count (drawing/mechanism-arrows-across source strokes attached))
                     (count (into (:enclosed-atoms atom-obstacles #{}) (:colliding-atoms atom-obstacles)))
                     (if interior 1 0))
                  (reduce + 0 (for [[p id] (map vector points shared) :when (nil? id)
                                    [other {:keys [pos]}] (:nodes document) :when (not (attached other))]
                                (/ 1 (+ 0.01 (/ (v/distance-squared p pos) (* length length))))))]))]
    (if (neg? (compare (rank :right) (rank :left))) :right :left)))

(defn alternate-ring [document bonds existing]
  (let [size (count bonds)
        score (fn [doc] (reduce + (map #(get-in doc [:bonds % :order]) bonds)))]
    (reduce (fn [best offset]
              (let [candidate (reduce (fn [doc i]
                                        (let [id (nth bonds (mod i size)) [a b] (m/ends (get-in doc [:bonds id]))]
                                          (if (and (not (existing id)) (pos? (available-hydrogens doc a)) (pos? (available-hydrogens doc b)))
                                            (assoc-in doc [:bonds id :order] 2) doc)))
                                      document (range offset (+ offset (* 2 (quot size 2))) 2))]
                (if (> (score candidate) (score best)) candidate best)))
            document (range (if (even? size) 2 size)))))

(defn ring-link-angle [document atom]
  (v/angle (v/displacement (get-in document [:nodes atom :pos]) (m/sprout-position document atom 1))))

(defn- occupied-ring? [{:keys [nodes] :as document} [start next-point :as points]]
  (let [tolerance (* 0.05 (v/distance start next-point))
        tolerance-squared (* tolerance tolerance)
        matches-vertex? (fn [id point] (<= (v/distance-squared (get-in nodes [id :pos]) point) tolerance-squared))]
    (letfn [(follows-outline? [start-id id remaining]
              (let [neighbours (m/neighbours document id)]
                (if-let [vertex (first remaining)]
                  (some #(and (matches-vertex? % vertex) (follows-outline? start-id % (next remaining))) neighbours)
                  (contains? neighbours start-id))))]
      (some #(and (matches-vertex? % start) (follows-outline? % % (next points))) (keys nodes)))))

(defn- atom-ring-layout [origin size length angle link?]
  (let [anchor (if link? (v/translate origin (v/rotate-degrees [length 0] angle)) origin)]
    (cond-> {:points (ring-points anchor size length angle)}
      link? (assoc :link [origin anchor]))))

(defn- alternative-ring-angles [document atom origin size direction link?]
  (let [incident (map #(v/angle (v/displacement origin (get-in document [:nodes % :pos])))
                      (m/neighbours document atom))
        ;; A shared ring must leave space for both new edges and the full interior wedge.
        clearance (+ 30 (if link? 0 (- 90 (/ 180 size))))
        other-sprouts (when link?
                        (map #(v/angle (v/displacement origin %))
                             (rest (m/sprout-positions document atom 1))))
        nearby (map #(+ direction %) [30 -30 60 -60 90 -90 120 -120 150 -150 180])]
    (filter (fn [angle] (every? #(<= (- clearance 1e-6) (abs (v/signed-angle (- angle %)))) incident))
            (concat other-sprouts nearby))))

(declare add-ring)

(defn ring-interior-ink [before {:keys [document bonds atoms]}]
  (if-let [circle (when-not (identical? (:aromatic before) (:aromatic document))
                    (:shape (circle-style/site document atoms)))]
    {:circle circle}
    {:double-strokes
     (into [] (keep (fn [id]
                      (when (and (not (get-in before [:bonds id])) (= 2 (get-in document [:bonds id :order])))
                        (second (drawing/bond-primitives (drawing/bond document id))))))
           bonds)}))

(defn- ring-interior-obstruction [source {:keys [points] :as layout} attached draft]
  (let [bounds [{:box (v/points-box points)}]
        artwork (seq (drawing/foreground-artwork-contact source bounds))
        labels (not-empty (drawing/atom-label-contact source bounds attached))
        mechanism (seq (drawing/mechanism-arrow-contact source bounds attached))]
    (when (or artwork labels mechanism)
      (let [{:keys [circle double-strokes] :as ink} (ring-interior-ink source (draft layout))
            paint (if-let [{:keys [cx cy r stroke-width]} (second circle)]
                    (let [shape (shapes/from-corners :oval [(- cx r) (- cy r)] [(+ cx r) (+ cy r)])]
                      (drawing/shape-paint-regions source (assoc-in shape [:style :line-width] stroke-width)))
                    (drawing/bond-shape-regions [:g {} double-strokes]))
            artwork (when artwork (not-empty (drawing/foreground-artwork-contact source paint)))
            labels (when labels (not-empty (drawing/atom-label-contact source paint attached labels)))
            mechanism (when mechanism (not-empty (drawing/mechanism-arrow-contact source paint attached)))]
        (when (or artwork labels mechanism)
          (cond-> ink
            artwork (assoc :overlapping-artwork artwork)
            labels (assoc :colliding-atoms labels)
            mechanism (assoc :mechanism-arrows mechanism)))))))

(defn ring-layout [document {:keys [at atom bond attach-to size angle side reverse-side? allow-crossings? allow-overlap?]
                             :or {size 6} :as options} & [preview]]
  (when-not (ring-size? size)
    (throw (ex-info (str "A ring needs between " min-ring-size " and " max-ring-size " atoms") {:size size})))
  (when-not (= 1 (count (filter some? [at atom bond attach-to])))
    (throw (ex-info "Supply one ring position, shared atom, shared bond, or attachment atom" {})))
  (when (and atom (not (get-in document [:nodes atom]))) (throw (ex-info "The ring's starting atom is missing" {})))
  (when (and attach-to (not (get-in document [:nodes attach-to]))) (throw (ex-info "The ring's attachment atom is missing" {})))
  (when (and bond (not (get-in document [:bonds bond]))) (throw (ex-info "The ring's shared bond is missing" {})))
  (when (and side (not (#{:left :right} side))) (throw (ex-info "Ring side must be left or right" {})))
  (let [layout-chemistry #(ring-chemistry document (ring-attachments options %))
        draft (when (or preview (:alternating? options))
                (memoize #(add-ring document options (merge % (layout-chemistry %)))))
        layout-source (if preview
                        (memoize (fn [layout]
                                   (let [candidate (:document (draft layout))]
                                     (existing-artwork document candidate (preview candidate)))))
                        (constantly document))
        interior-obstruction (when (and (:alternating? options) (not allow-overlap?))
                               #(ring-interior-obstruction %1 %2 %3 draft))
        side (when bond
               (or side (let [preferred (preferred-side document bond size (when preview layout-source)
                                                        interior-obstruction)]
                          (if reverse-side? ({:left :right :right :left} preferred) preferred))))
        anchor-atom (or atom attach-to)
        length (get-in document [:style :bond-length])
        origin (get-in document [:nodes anchor-atom :pos] at)
        direction (or angle (when attach-to (ring-link-angle document attach-to)) (when atom (open-direction document atom)) 0)
        layout-at #(atom-ring-layout origin size length % (some? attach-to))
        layout (if bond (fused-layout document bond size side) (layout-at direction))]
    (when-let [id (blocked-ring-atom document (ring-attachments options layout))]
      (throw (ex-info "This atom has no room for the additional ring bonds; check its charge and explicit hydrogens" {:atom id})))
    (when (occupied-ring? document (:points layout))
      (throw (ex-info "A ring already occupies this position" {})))
    (when (and bond (not allow-overlap?))
      (when-let [face (get (ring-fills/edge-faces document (m/ends (get-in document [:bonds bond]))) side)]
        (throw (ex-info "This side of the bond already bounds a ring"
                        {:ring-collision (assoc layout :occupied-face (:points face))}))))
    (let [automatic? (and anchor-atom (nil? angle))
          attached? (or bond anchor-atom)
          attachment-ids (cond
                           bond (into #{} (keep identity) (:shared layout))
                           anchor-atom #{anchor-atom}
                           :else #{})
          obstruction (fn [candidate]
                        (let [source (layout-source candidate)
                              edges (new-ring-edges candidate)
                              strokes (ring-strokes source edges)]
                          (when-let [blocked (or (when-not allow-crossings?
                                                  (when-let [crossed (not-empty (crossing-bonds source edges bond))]
                                                    {:crossing-bonds crossed}))
                                                (when-not allow-overlap?
                                                  (or (when-let [crossed (not-empty (drawing/mechanism-arrows-across source strokes
                                                                                                                  attachment-ids))]
                                                        {:mechanism-arrows crossed})
                                                      (when-let [crossed (not-empty (drawing/foreground-artwork-across source strokes))]
                                                        {:overlapping-artwork crossed})
                                                      ;; Free rings can surround guests. Their edges still need clear ink.
                                                      (not-empty (ring-atom-obstacles source (when attached? (:points candidate))
                                                                                      edges bond attachment-ids))
                                                      (when interior-obstruction
                                                        (interior-obstruction source candidate attachment-ids)))))]
                            (assoc blocked :document source))))
          blocked (obstruction layout)
          adjusted (when (and blocked automatic?)
                     (some (fn [direction]
                             (let [{:keys [points] :as candidate} (layout-at direction)]
                               (when (and (not (obstruction candidate)) (not (occupied-ring? document points)))
                                 candidate)))
                           (alternative-ring-angles document anchor-atom origin size direction (some? attach-to))))]
      (when (and blocked (nil? adjusted))
        (throw (ex-info (cond
                          (:crossing-bonds blocked) "Ring would cross existing bonds"
                          (:mechanism-arrows blocked) "Ring would cross a mechanism arrow"
                          (:overlapping-artwork blocked) "Ring would overlap foreground artwork"
                          (:enclosed-atoms blocked) "Ring would enclose existing atoms"
                          :else "Ring would touch an atom or its label")
                        {:ring-collision (merge layout blocked)})))
      (let [chosen (or adjusted layout)
            source (layout-source chosen)]
        (cond-> (merge chosen (layout-chemistry chosen))
          (not (identical? document source)) (assoc :clearance-document source))))))

(defn- benzenoid-face? [document atoms bond-ids]
  (let [double-ends (frequencies (mapcat :nodes (filter #(= 2 (:order %)) (map (:bonds document) bond-ids))))]
    (and (= 6 (count atoms))
         (every? (fn [id]
                   (let [{:keys [elem charge radical valence hydrogen-count] :or {elem :C} :as node} (get-in document [:nodes id])]
                     (and (= :C elem) (zero? (or charge 0)) (zero? (or radical 0))
                          (nil? valence) (not (:abbreviation node)) (atoms/simple-label? node)
                          (= 1 (double-ends id)) (<= (+ (m/bond-order document id) (or hydrogen-count 0)) 4)
                          (every? #(and (#{1 2} (:order % 1)) (not (:query-order %)) (not (m/dative-bond? %)))
                                  (m/incident-bonds document id))))) atoms))))

(defn- keep-fused-circles [before after atoms bonds]
  (let [ring-bonds (set bonds)
        systems (filterv #(some ring-bonds (:bonds %)) (mapcat :systems (m/aromatic-entries before)))
        prior-atoms (into #{} (mapcat #(into (:seams %) (:boundary %))) systems)
        reused (filter (:nodes before) atoms)]
    (if (and (seq systems) (every? prior-atoms reused))
      (let [new-bonds (remove (:bonds before) bonds)
            old-and-new (into ring-bonds (mapcat :bonds) systems)]
        (cond
          ;; With just new single bonds, the original pi circuit stays intact.
          (every? (fn [id]
                    (let [{:keys [nodes order]} (get-in after [:bonds id])]
                      (and (= 1 (or order 1)) (not-every? (:nodes before) nodes)))) new-bonds)
          (circle-style/replace-systems after systems systems)

          (benzenoid-face? after atoms old-and-new)
          (circle-style/fuse-systems after [atoms] (mapv #(hash-map :document before :system % :node-id identity) systems))

          :else after))
      after)))

(defn- add-ring [before {:keys [atom attach-to alternating?]}
                 {:keys [points shared replaced-hydrogens inferred-charges] :as layout}]
  (let [existing-bonds (:bonds before)
        shared (or shared (when atom [atom]))
        [document ids] (reduce (fn [[doc ids] [i p]]
                                 (if-let [id (get shared i)] [doc (conj ids id)]
                                   (let [[doc id] (m/add-atom doc p)] [doc (conj ids id)])))
                               [before []] (map-indexed vector points))
        [document bonds] (reduce (fn [[doc bonds] [a b]]
                                   (if-let [id (edge-id doc a b)] [doc (conj bonds id)]
                                     [(m/connect doc a b) (conj bonds (m/next-id doc))]))
                                 [document []] (v/polygon-edges ids))
        attachment (when attach-to (m/next-id document))
        document (reduce-kv consume-hydrogens document replaced-hydrogens)
        document (cond-> (reduce-kv set-inferred-charge document inferred-charges)
                   attach-to (m/connect attach-to (first ids))
                   alternating? (alternate-ring bonds existing-bonds))
        document (if (and (:seams layout) (seq (:aromatic before)) (empty? inferred-charges))
                   (keep-fused-circles before document ids bonds) document)]
    (cond-> (assoc layout :document document :atoms ids :bonds bonds
                          :selection (into (set (map #(vector :nodes %) ids))
                                           (map #(vector :bonds %) (cond-> bonds attachment (conj attachment)))))
      attachment (assoc :attachment attachment))))

(defn ring
  "Place a regular ring sharing an atom or bond, or adding one attachment bond.
  An optional preview lays out surrounding artwork for the clearance check."
  [document options & [preview]]
  (add-ring document options (ring-layout document options preview)))

(defn chain-points
  ([start bonds length angle flip?] (chain-points start bonds length angle flip? 30))
  ([start bonds length angle flip? inclination]
   (let [turn (if flip? inclination (- inclination))]
     (vec (reductions v/translate start
                      (for [i (range bonds)]
                        (v/rotate-degrees [length 0] (+ angle (if (even? i) turn (- turn))))))))))

(defn drag-parameters [start toward length free? flip?]
  (let [angle (v/angle (v/displacement start toward))]
    {:bonds (max 1 (min max-chain-bonds (js/Math.round (/ (v/distance start toward) (* length (js/Math.cos (/ js/Math.PI 6)))))))
     :angle (if free? angle (* 30 (js/Math.round (/ angle 30))))
     :flip? (boolean flip?)}))

(defn preferred-flip? [document atom angle]
  (if-not atom false
    (let [start (get-in document [:nodes atom :pos])
          neighbours (map #(v/normalize (v/displacement start (get-in document [:nodes % :pos])) 1)
                          (m/neighbours document atom))
          penalty (fn [flip?]
                    (let [edge (second (chain-points [0 0] 1 1 angle flip?))]
                      (reduce + 0 (map #(js/Math.pow (+ 0.5 (v/inner-product edge %)) 2) neighbours))))]
      ;; Prefer the 120° continuation over a straight extra segment.
      (< (penalty true) (- (penalty false) 1e-9)))))

(defn snap-chain-attachment [document atom toward {:keys [bonds] :as parameters}]
  (let [start (get-in document [:nodes atom :pos])
        aim (v/normalize (v/displacement start toward) 1)
        round #(js/Math.round (* 1e9 %))
        choices (for [end (m/sprout-positions document atom 1)
                      turn [-30 30]
                      :let [first-angle (v/angle (v/displacement start end))
                            axis (- first-angle turn)
                            ;; Each bond contributes cos(30°) along the axis.
                            ;; Only an unmatched first-side step contributes across it.
                            span [(* bonds 0.5 (js/Math.sqrt 3)) (if (odd? bonds) (/ (- turn) 60) 0)]
                            direction (v/normalize (v/rotate-degrees span axis) 1)
                            second-step (v/rotate-degrees [1 0] (- axis turn))]]
                  {:first-angle first-angle :turn turn
                   :rank [(- (round (v/inner-product aim direction)))
                          (round (abs (second second-step)))]})
        {:keys [first-angle turn]} (first (sort-by :rank choices))]
    (assoc parameters :angle (- first-angle turn) :flip? (pos? turn) :keep-first? true)))

(defn flip-chain [{:keys [angle flip? keep-first?] :as layout}]
  (cond-> (assoc layout :flip? (not flip?))
    keep-first? (assoc :angle (+ angle (if flip? 60 -60)))))

(defn fit-chain [points end]
  (let [start (first points)
        span (v/displacement start end)]
    (when (< (v/len span) 1e-8) (throw (ex-info "The chain's endpoints overlap" {})))
    (let [fit (v/xform-from-to (v/displacement start (peek points)) span)]
      (conj (mapv #(v/transform-with-origin fit % start) (pop points)) end))))

(defn- chain-attachment-error [document atom next-point]
  (if (and atom (seq (m/neighbours document atom)))
    (let [origin (get-in document [:nodes atom :pos])
          direction #(v/normalize (v/displacement origin %) 1)
          actual (direction next-point)]
      (apply min (map #(v/distance-squared actual (direction %))
                      (m/sprout-positions document atom 1))))
    0))

(defn- linear-chain-direction [document atom]
  (let [[bond & others] (m/incident-bonds document atom)]
    (when (and (empty? others) (not (:query-order bond))
               (m/linear-continuation? (:order bond) 1))
      (let [peer (first (disj (:nodes bond) atom))
            position #(get-in document [:nodes % :pos])
            direction (v/displacement (position peer) (position atom))]
        (when (> (v/len direction) 1e-8) (v/normalize direction 1))))))

(defn- fitted-bond-length [span fixed zigzag-span nominal-length]
  ;; The two fixed directions consume fixed * length of the full span.
  ;; The remaining zigzag must span zigzag-span * length.
  (let [a (- (v/inner-product fixed fixed) (* zigzag-span zigzag-span))
        b (- (v/inner-product span fixed))
        c (v/inner-product span span)
        discriminant (- (* b b) (* a c))
        roots (cond
                (< (abs a) 1e-9) (when (> (abs b) 1e-9) [(/ (- c) (* 2 b))])
                (>= discriminant 0) (let [root (js/Math.sqrt discriminant)]
                                     [(/ (- root b) a) (/ (- (+ b root)) a)]))]
    ;; Fall back to the ordinary fit if the only straight route needs
    ;; severely distorted bond lengths.
    (->> roots
         (filter #(and (pos? %) (<= (* 0.5 nominal-length) % (* 1.5 nominal-length))))
         (sort-by #(abs (- % nominal-length)))
         first)))

(defn- visible-zigzag-turn? [[before corner after]]
  (let [enter (v/displacement before corner)
        exit (v/displacement corner after)
        turn (abs (v/signed-angle (- (v/angle enter) (v/angle exit))))]
    (<= 10 turn 105)))

(defn- linear-chain-paths [document start end {:keys [atom join bonds]} phases]
  (let [start-direction (linear-chain-direction document atom)
        end-direction (linear-chain-direction document join)
        middle (- bonds (count (keep identity [start-direction end-direction])))]
    (when (and (< middle bonds) (pos? middle))
      (let [unit-path #(chain-points [0 0] middle 1 0 %)
            fixed (v/displacement (or end-direction [0 0]) (or start-direction [0 0]))
            span (v/displacement start end)
            nominal (/ (v/len span) (v/len (peek (chain-points [0 0] bonds 1 0 false))))]
        (when-let [length (fitted-bond-length span fixed (v/len (peek (unit-path false))) nominal)]
          (let [inner-start (if start-direction (v/translate start (v/scale start-direction length)) start)
                inner-end (if end-direction (v/translate end (v/scale end-direction length)) end)]
            (seq (keep (fn [phase]
                         (let [zigzag (fit-chain (mapv #(v/translate inner-start %) (unit-path phase)) inner-end)
                               points (cond-> (if start-direction (into [start] zigzag) zigzag)
                                        end-direction (conj end))]
                           (when (and (or (not start-direction) (visible-zigzag-turn? (take 3 points)))
                                      (or (not end-direction) (visible-zigzag-turn? (take-last 3 points))))
                             points)))
                       phases))))))))

(defn- add-chain-path [before atom join points]
  (let [[document first-id] (if atom [before atom] (m/add-atom before (first points)))
        penultimate (- (count points) 2)
        [document ids] (reduce (fn [[doc ids] [i point]]
                                 (let [[doc id] (if (and join (= i penultimate)) [doc join] (m/add-atom doc point))]
                                   [(draw-bond doc (peek ids) id {}) (conj ids id)]))
                               [document [first-id]] (map-indexed vector (rest points)))]
    {:document (drawing/reflow-imported-labels before document (keep identity [atom join]))
     :atoms ids}))

(defn- chain-obstacles [before {:keys [atoms] draft :document} document]
  (let [source (existing-artwork before draft document)
        bonds (remove (:bonds before) (keys (:bonds document)))
        position #(get-in document [:nodes % :pos])
        edges (mapv #(mapv position (m/ends (get-in document [:bonds %]))) bonds)
        width (:line-width (drawing/style document nil))
        radius (/ width 2)
        anchors (into #{} (filter (:nodes before)) [(first atoms) (peek atoms)])
        new-atoms (map position (remove anchors atoms))
        colliding-atoms (atoms-on-edges source edges anchors radius)
        unpainted-ends (into #{} (mapcat #(unpainted-bond-ends document %)) bonds)
        strokes (for [id bonds
                      :let [[a b] (m/ends (get-in document [:bonds id]))
                            axis (drawing/visible-bond-axis document a b width)]
                      :when axis]
                  [axis radius])]
    {:document source :chain-edges edges :crossing-bonds (crossing-bonds source edges nil new-atoms radius)
     :colliding-atoms colliding-atoms
     :unpainted-ends unpainted-ends
     :overlapping-labels (into (drawing/atom-labels-across source strokes anchors) (filter (:nodes source)) unpainted-ends)
     :overlapping-artwork (drawing/foreground-artwork-across source strokes)
     :mechanism-arrows (drawing/mechanism-arrow-contact source (mapcat #(drawing/bond-paint-regions document %) bonds)
                                                     anchors)}))

(defn- choose-chain [document {:keys [atom join alternate? allow-crossings? allow-overlap?]} paths preview]
  (let [candidate (fn [points]
                    (let [result (add-chain-path document atom join points)
                          {:keys [crossing-bonds colliding-atoms overlapping-labels overlapping-artwork mechanism-arrows unpainted-ends]
                           :as obstacles}
                          (chain-obstacles document result (preview (:document result)))
                          skeleton? (or (seq crossing-bonds) (seq colliding-atoms))
                          labels? (seq overlapping-labels)
                          artwork? (seq overlapping-artwork)
                          error (cond
                                  (seq unpainted-ends) "Move the atoms apart to make the bond visible"
                                  (and skeleton? (not allow-crossings?)) "Chain would cross the existing structure"
                                  (and labels? (not allow-crossings?)) "Chain would cross an existing atom label"
                                  (and (seq mechanism-arrows) (not allow-overlap?)) "Chain would cross a mechanism arrow"
                                  (and artwork? (not allow-overlap?)) "Chain would overlap foreground artwork")]
                      {:result result :error error :obstacles obstacles
                       :rank (cond error 2 (or skeleton? labels? artwork? (seq mechanism-arrows)) 1 :else 0)}))
        first-choice (candidate (first paths))
        second-choice (when (or alternate? (pos? (:rank first-choice)))
                        (when-let [path (second paths)] (candidate path)))
        [preferred alternate] (if (and second-choice (< (:rank second-choice) (:rank first-choice)))
                                 [second-choice first-choice] [first-choice second-choice])
        {:keys [result error obstacles]} (if (and alternate? alternate) alternate preferred)]
    (when error
      (throw (ex-info error {:chain-collision obstacles})))
    result))

(defn- fitted-chain [document start {:keys [atom join bonds flip? free-angle?] :as options} preview]
  (let [end (get-in document [:nodes join :pos])
        phases (if (and (> bonds 1) (nil? flip?)) [false true] [(boolean flip?)])
        paths (or (when-not free-angle? (linear-chain-paths document start end options phases))
                  (map #(fit-chain (chain-points start bonds 1 0 %) end) phases))
        [first-path alternate] paths
        error (fn [points] (+ (chain-attachment-error document atom (points 1))
                             (chain-attachment-error document join (points (dec bonds)))))
        paths (if (and alternate (< (error alternate) (- (error first-path) 1e-9)))
                [alternate first-path] paths)]
    (choose-chain document options paths preview)))

(defn- open-chain [document start {:keys [atom bonds angle flip? auto-flip? allow-crossings? allow-overlap?] :as options} preview]
  (let [phase (if (some? flip?) flip? (preferred-flip? document atom angle))
        layout (assoc options :flip? phase)
        layouts (cond-> [layout]
                  (and (or auto-flip? (nil? flip?)) (or (> bonds 1) (not (:keep-first? layout))))
                  (conj (flip-chain layout)))
        length (get-in document [:style :bond-length])
        points (fn [{:keys [angle flip?]}] (chain-points start bonds length angle flip?))]
    (if (and allow-crossings? allow-overlap? (not auto-flip?)
             (not (and atom (seq (drawing/atom-runs document atom)))))
      (add-chain-path document atom nil (points layout))
      (choose-chain document options (map points layouts) preview))))

(defn chain
  "Build a regular zigzag, optionally fitting it to an endpoint atom.
  Preview the surrounding layout for clearance while returning the chosen chain edit."
  ([document options] (chain document options identity))
  ([document {:keys [at atom bonds join] :as options} preview]
   (when-not (and (js/Number.isInteger bonds) (<= 1 bonds max-chain-bonds))
     (throw (ex-info "A chain needs between 1 and 128 bonds" {})))
   (when (and atom (not (get-in document [:nodes atom])))
     (throw (ex-info "The chain's starting atom is missing" {})))
   (when (and join (or (= atom join) (not (get-in document [:nodes join]))))
     (throw (ex-info "The chain's endpoint must be another existing atom" {})))
   (let [start (if atom (get-in document [:nodes atom :pos]) at)
         {:keys [atoms] :as result}
         (if join
           (fitted-chain document start options preview)
           (open-chain document start (merge {:angle 0} options) preview))]
     (assoc result :selection (into (set/difference (m/all-items (:document result)) (m/all-items document))
                                    (map #(vector :nodes %) atoms))))))

(defn- linker-oxo-atoms [points oxos]
  (vec (mapcat (fn [index [left centre right] count]
                 (let [outward (v/normalize (v/translate (v/displacement left centre)
                                                       (v/displacement right centre))
                                            (v/distance left centre))]
                   (for [angle (case count 1 [0] 2 [-36 36] [])]
                     [(inc index) (v/translate centre (v/rotate-degrees outward angle))])))
               (range) (partition 3 1 points) oxos)))

(defn- linker-frame [document node ends {:keys [elements oxos]} flip?]
  (let [[from to] (mapv #(get-in document [:nodes % :pos]) ends)
        axis (v/displacement from to)
        length (get-in document [:style :bond-length])
        step (v/normalize axis length)
        origin (:pos node)
        local #(v/scale (v/rotate-degrees (v/displacement origin %) (- (v/angle axis))) (/ 1 length))
        points (fit-chain (chain-points from (inc (count elements)) 1 0 flip?) to)
        positions (map local (butlast (rest points)))
        ids (range 1 (inc (count elements)))
        oxygens (linker-oxo-atoms points oxos)
        graph (abbreviations/fragment
               (concat (map #(into [%1] %2) elements positions)
                       (map (fn [[_ point]] (into [:O] (local point))) oxygens))
               (concat (partition 2 1 ids)
                       (map-indexed (fn [index [parent]] [parent (+ (count elements) index 1) 2]) oxygens)))]
    (assoc node :abbreviation-axis (v/translate origin step)
           :abbreviation (assoc graph :ports [{:atom 1 :pos (local from)}
                                             {:atom (count elements) :pos (local to)}])
           :replace-source-atom? true)))

(defn typed-linker
  "Put a two-ended fragment behind a label and bind it to the existing plain bonds."
  [document id node {:keys [label] :as formula}]
  (let [external (abbreviations/linker-attachments document id)
        old (get-in document [:nodes id])]
    (when-not external
      (throw (ex-info "A linker needs two plain single attachment bonds" {:atom id})))
    (when (or (abbreviations/linked-hidden-atoms document #{id})
              (some old [:tetrahedral-order :stereo-group :mol-parity :chemical-symbols]))
      (throw (ex-info "Keep atoms with maps, stereochemistry or electron marks explicit" {:atom id})))
    (let [[a b :as ends] (mapv :peer external)
          before (m/delete-selection document #{[:nodes id]})
          with-ports (reduce (fn [doc [index {bond-id :id}]]
                               (update-in doc [:bonds bond-id] m/set-bond-port id index))
                             document (map-indexed vector external))
          [from to] (mapv #(get-in document [:nodes % :pos]) ends)
          [[dx dy] [ax ay]] [(v/displacement from to) (v/displacement from (:pos node))]
          flip? (pos? (- (* dx ay) (* dy ax)))
          fit (fn [flip?]
                (let [shell (linker-frame document (assoc node :label label) ends formula flip?)
                      folded (m/edit-atom with-ports id shell)
                      [expanded members] (abbreviations/expand-with-members folded id)
                      obstacles (chain-obstacles before {:document expanded :atoms (conj (into [a] (sort members)) b)} expanded)]
                  (when-not (some (comp seq obstacles) [:crossing-bonds :colliding-atoms :overlapping-labels
                                                       :overlapping-artwork :mechanism-arrows])
                    (m/retain-aromatic folded))))]
      (or (fit flip?) (fit (not flip?))
          (throw (ex-info "The expanded linker would overlap nearby artwork" {:atom id}))))))
