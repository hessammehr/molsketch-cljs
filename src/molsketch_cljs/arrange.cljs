(ns molsketch-cljs.arrange
  "Rigid fragment layout and drawing transforms, shared by manual and agent edits."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.embedded-artwork :as artwork]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.selection :as picking]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn bounds [document selection]
  (if (seq selection)
    (drawing/bounds document (m/selection-nodes document selection)
                    (keep (fn [[kind id]] (when (= kind :objects) id)) selection))
    (drawing/bounds document)))
(def center v/box-center)

(defn arrangement-bounds
  "Bounds of arrangement items including their rendered strokes and artwork."
  [document items & [base]]
  (let [by-kind (group-by first items)]
    (drawing/bounds-with-bond-ink document (m/selection-nodes document items)
                                 (map second (:objects by-kind)) (map second (:bonds by-kind)) base)))

(defn- join-overlapping-units [parts items]
  (let [{overlapping true separate false} (group-by #(boolean (some items %)) parts)]
    (conj (vec separate) (into items cat overlapping))))

(defonce ^:private unit-cache (js/WeakMap.))

(defn- drawing-units [document]
  (or (.get unit-cache document)
      (let [groups (:groups document)
          roots (sort (filter #(#{:groups :objects} (first %))
                             (groups/roots groups (m/all-items document))))
          artwork (map #(set (groups/leaves groups %)) roots)
          alternatives (map #(m/expand-selection document #{(:title %)}) (:alternative-definitions document))
          molecules (for [ids (m/components document)]
                      (into (m/molecular-items document ids) (m/attached-object-items document ids)))
          ;; An imported group can contain only part of a connected molecule.
          parts (reduce join-overlapping-units [] (concat artwork alternatives molecules))]
        (.set unit-cache document parts)
        parts)))

(defn units [document selection]
  (when (seq selection)
    (let [selected (m/expand-selection document selection)
          members (groups/selected-members selected)
          rest-of-selection (set/difference selected members)]
      (into (filterv #(some rest-of-selection %) (drawing-units document))
            (map hash-set) (sort members)))))

(defn anchor-coordinate [[l t r b] mode]
  (case mode
    :left l :right r :center (/ (+ l r) 2)
    :top t :bottom b :middle (/ (+ t b) 2)))

(declare include-linked-conditions)

(defn alignment-geometry [document selection]
  (let [ids (m/selection-nodes document selection)
        moving (into (set selection) (m/molecular-items document ids))
        stationary (remove #(some moving %))]
    (when (and (seq moving) (every? #(set/subset? (m/neighbours document %) ids) ids))
      (let [box (arrangement-bounds document moving)]
        {:box box
         :fixed (into [] (comp stationary (map #(arrangement-bounds document %))) (drawing-units document))
         :spacing (delay {:moving moving :box box
                          :fixed (into [] (comp stationary (map #(hash-map :items % :box (arrangement-bounds document %))))
                                       (include-linked-conditions document (drawing-units document)))})}))))

(defn nearest-alignment [box candidates axis tolerance]
  (let [modes (if (zero? axis) [:center :left :right] [:middle :top :bottom])
        across (- 1 axis)]
    (first (sort-by :rank
                    (for [candidate candidates mode modes
                          :let [target (anchor-coordinate candidate mode)
                                shift (- target (anchor-coordinate box mode))
                                gap (max 0
                                         (- (nth box across) (nth candidate (+ across 2)))
                                         (- (nth candidate across) (nth box (+ across 2))))]
                          :when (<= (abs shift) tolerance)]
                      {:axis axis :target target :shift shift :box candidate :rank [(abs shift) gap]})))))

(def translated-box v/offset-box)

(defn- alignment-guide [axis target moving stationary]
  (let [across (- 1 axis)
        start (min (nth moving across) (nth stationary across))
        end (max (nth moving (+ across 2)) (nth stationary (+ across 2)))]
    {:axis axis :ends (if (zero? axis) [[target start] [target end]] [[start target] [end target]])}))

(defn alignment-snap [{:keys [box fixed]} delta axes tolerance]
  (when (seq fixed)
    (let [proposed (translated-box box delta)
          matches (keep #(nearest-alignment proposed fixed % tolerance) axes)
          delta (reduce (fn [delta {:keys [axis shift]}] (update delta axis + shift)) delta matches)
          moved (translated-box box delta)]
      {:delta delta
       :guides (mapv (fn [{:keys [axis target box]}] (alignment-guide axis target moved box))
                     matches)})))

(defn- gap-intervals [boxes axis]
  (mapv (fn [[left right]] [(nth left (+ axis 2)) (nth right axis)]) (partition 2 1 boxes)))

(defn- gap-guides [boxes axis padding]
  (let [across (- 1 axis)
        baseline (+ padding (apply max (map #(nth % (+ across 2)) boxes)))
        point #(assoc [baseline baseline] axis %)]
    (into [] (keep (fn [[from to]] (when (< from to) [(point from) (point to)])))
          (gap-intervals boxes axis))))

(defn- shared-lane? [boxes axis]
  (let [across (- 1 axis)]
    (<= (apply max (map #(nth % across) boxes))
        (apply min (map #(nth % (+ across 2)) boxes)))))

(defn- spacing-match [box fixed axis tolerance]
  (let [nearby (filter #(shared-lane? [box (:box %)] axis) fixed)
        start #(nth (:box %) axis)
        end #(nth (:box %) (+ axis 2))
        before (sort-by end > (filter #(<= (end %) (+ (nth box axis) tolerance)) nearby))
        after (sort-by start (filter #(>= (start %) (- (nth box (+ axis 2)) tolerance)) nearby))
        [left earlier] before
        [right later] after
        parts (cond
                (and left right) [left nil right]
                earlier [earlier left nil]
                later [nil right later])]
    (when parts
      (let [boxes (mapv #(or (:box %) box) parts)
            [[a b] [c d]] (gap-intervals boxes axis)
            delta (- (- b a) (- d c))
            shift (if (and left right) (/ delta -2) delta)
            target (translated-box box (assoc [0 0] axis shift))
            final (mapv #(or (:box %) target) parts)]
        (when (and (<= (abs shift) tolerance) (shared-lane? final axis)
                   (every? (fn [[from to]] (< from to)) (gap-intervals final axis))
                   (not-any? #(and (v/boxes-intersect? target (:box %))
                                   (not (v/boxes-intersect? box (:box %)))) nearby))
          {:axis axis :shift shift :parts parts})))))

(defn- nearest-spacing [{:keys [spacing]} delta aligned axes tolerance]
  (when-let [{:keys [box fixed moving]} (when spacing @spacing)]
    (when (seq fixed)
      (let [matches (keep (fn [axis]
                            (let [probe (assoc aligned axis (nth delta axis))]
                              (spacing-match (translated-box box probe) fixed axis tolerance)))
                          axes)]
        (when-let [match (first (sort-by (comp abs :shift) matches))]
          (assoc match :moving moving))))))

(defn- duplicate-fragment [document selection]
  (when-not (seq selection) (throw (ex-info "Select something to duplicate" {})))
  (m/copy-document document (reaction-geometry/with-conditions document selection)))

(defn duplicate [document selection offset]
  (m/append-document document (duplicate-fragment document selection) offset))

(defn layer-artwork [document selection direction]
  (let [items (m/artwork-layer-items document selection)]
    (when-not items
      (throw (ex-info "Select drawing artwork to change its layer" {})))
    (let [order (drawing/object-paint-order document)
          picked (filter #(contains? items [:objects %]) order)
          layers (m/artwork-layers document)
          front? (= :front direction)
          edge ((if front? take-last take) (count picked) order)
          at-edge? (and (= picked edge)
                        (every? #(and (nil? (get-in document [:objects % :paint-band]))
                                      ((if front? pos? neg?) (get layers % 0))) picked))
          start (if front? (inc (reduce max 0 (vals layers)))
                    (- (reduce min 0 (vals layers)) (count picked)))]
      (if at-edge? document
        (reduce (fn [doc [id layer]] (update-in doc [:objects id] #(assoc (dissoc % :paint-band) :layer layer)))
                document (map vector picked (iterate inc start)))))))

(defn- transform-items [document selection & [stationary]]
  (if (seq selection)
    (reaction-geometry/with-conditions document (set selection) (set stationary))
    (m/all-items document)))

(defn- framed-items [document selection]
  (let [items (transform-items document selection)]
    (into items (m/attached-object-items document (m/selection-nodes document items)))))

(defn selection-bounds [document selection]
  (bounds document (when (seq selection) (framed-items document selection))))

(defn- incident-bonds [document atoms]
  (distinct (mapcat #(m/incident-bonds document %) atoms)))

(defn- translation-boundary-bonds [document atoms]
  (let [boundary (into #{} cat (for [id atoms
                                     neighbour (m/neighbours document id)
                                     :when (not (atoms neighbour))]
                                 [id neighbour]))]
    (incident-bonds document boundary)))

(defn translation [document selection offset & [{:keys [snap-reaction-angle? allow-overlap?]}]]
  (let [items (transform-items document selection)]
    (try
      (let [atoms (m/selection-nodes document items)
            translated (m/transform-selection document items #(v/translate % offset))
            moved (abbreviations/follow-linker-attachments document translated atoms)
            fitted (mechanism-arrows/refit-translated-anchors document moved)
            result (reaction-geometry/reflow-participants document fitted items snap-reaction-angle?)
            covered (when (and (not allow-overlap?) (not= [0 0] offset))
                      (drawing/newly-covered-bond-labels document (:document result)
                                                         (translation-boundary-bonds document atoms)))]
        (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document (:document result)))
        (cond-> result
          (seq covered) (assoc :hidden-bond-error
                               (ex-info "Atom labels would cover the bond" {:feature :hidden-bond-labels :nodes covered}))))
      (catch :default error
        (if (= :mechanism-clearance (:feature (ex-data error)))
          {:document document :mechanism-error error}
          (throw error))))))

(defn translate [document selection offset & [options]]
  (let [{:keys [document mechanism-error hidden-bond-error]} (translation document selection offset options)]
    (if-let [error (or mechanism-error hidden-bond-error)] (throw error) document)))

(defn- realized-spacing [document base {:keys [axis moving parts]} tolerance]
  (let [boxes (mapv #(arrangement-bounds document (:items % moving) base) parts)
        [[a b] [c d]] (gap-intervals boxes axis)
        gap (- b a) next-gap (- d c)]
    ;; A reaction or attached arrow can refit as the selection moves.
    (when (and (pos? gap) (< (abs (- gap next-gap)) 1e-6) (shared-lane? boxes axis)
               (every? (fn [[part box]] (or (nil? part) (= (:box part) box))) (map vector parts boxes)))
      {:axis (if (zero? axis) :x :y) :guides (gap-guides boxes axis (* 2 tolerance))})))

(defn guided-translation [document selection geometry delta axes tolerance & [options]]
  (let [{:keys [guides] aligned :delta} (alignment-snap geometry delta axes tolerance)
        aligned (or aligned delta)
        match (nearest-spacing geometry delta aligned axes tolerance)
        spaced (when-let [{:keys [axis shift]} match]
                 (let [offset (assoc aligned axis (+ (nth delta axis) shift))
                       motion (translation document selection offset options)]
                   (when-not (or (:mechanism-error motion) (:hidden-bond-error motion))
                     (when-let [spacing (realized-spacing (:document motion) document match tolerance)]
                       (assoc motion :spacing spacing
                              :guides (:guides (alignment-snap geometry offset (remove #{axis} axes) 1e-8)))))))]
    (or spaced (assoc (translation document selection aligned options) :guides guides))))

(defn transform-artwork [document selection f & [stationary reflected?]]
  ;; Move the visible centre of a caption while keeping its own baseline angle.
  (let [atoms (m/selection-nodes document selection)
        selection (into (set selection) (m/attached-object-items document atoms))
        transformed (reduce (fn [result [kind id]]
                              (let [object (get-in document [:objects id])]
                                (if (and (= kind :objects) (= :text (:kind object)))
                                  (let [ink (center (picking/object-box document id))
                                        delta (v/displacement ink (f ink))]
                                    (assoc-in result [:objects id] (m/transform-object object #(v/translate % delta))))
                                  result)))
                            (m/transform-selection document selection f) selection)
        reflected (if reflected?
                    (reduce #(update-in %1 [:nodes %2] abbreviations/reflect-hidden) transformed atoms)
                    transformed)
        fitted (abbreviations/follow-linker-attachments document reflected atoms)
        followed (reaction-geometry/follow-participants document fitted (into selection stationary))]
    (reaction-geometry/fit-transformed-conditions document followed selection f reflected?)))

(defn- single-caption [document selection]
  (when (= 1 (count selection))
    (let [[kind id :as item] (first selection)
          caption (get-in document item)]
      (when (and (= kind :objects) (= :text (:kind caption)) (not (:overall-charge? caption))
                 (nil? (m/alternative-definition document item)))
        [id caption]))))

(defn wrap-caption [document selection width]
  (if-let [[id original] (single-caption document selection)]
    (if (captions/wrap-width-change? original width)
      (let [caption (captions/with-wrap-width original width)
            condition (reaction-geometry/editable-condition document id)]
        (assoc-in document [:objects id]
                  (if condition (reaction-geometry/refit-caption document id caption condition) caption)))
      document)
    document))

(defn- rotate-artwork [document selection angle origin stationary]
  (if (zero? angle) document
    (let [origin (or origin (center (bounds document selection)))
          f #(v/transform-with-origin (fn [p] (v/rotate-degrees p angle)) % origin)]
      (if-let [[id caption] (single-caption document selection)]
        (let [rotation (v/signed-angle (- (:rotation caption 0) angle))
              turned (update caption :pos f)]
          (assoc-in document [:objects id]
                    (if (zero? rotation) (dissoc turned :rotation) (assoc turned :rotation rotation))))
        (let [items (transform-items document selection stationary)
              rotated (transform-artwork document items f stationary)
              ids (m/selection-nodes document items)]
          (mechanism-arrows/refit-transformed-anchors document (drawing/reflow-imported-labels document rotated ids)))))))

(defn rotate [document selection angle origin & [{:keys [stationary allow-overlap?]}]]
  (let [rotated (rotate-artwork document selection angle origin stationary)]
    (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document rotated))
    rotated))

(defn- complete-bond-artwork [document bond components]
  (loop [selection (m/expand-selection document #{[:bonds bond]})]
    (let [nodes (m/selection-nodes document selection)
          atoms (into #{} cat (filter #(some nodes %) components))
          expanded (m/expand-selection document (into selection (m/molecular-items document atoms)))]
      (if (= selection expanded) selection (recur expanded)))))

(defn- bond-frame [document id]
  (when-let [bond (get-in document [:bonds id])]
    (let [[a b] (mapv #(get-in document [:nodes % :pos]) (m/ends bond))
          axis (v/displacement a b)
          length (v/len axis)]
      (when (> length 1e-6)
        {:midpoint (v/scale (v/translate a b) 0.5)
         :angle (v/angle axis) :ends [a b] :axis axis :length length}))))

(defn rotation-limits [document fixed moving margin]
  (let [pivot (get-in document [:nodes fixed :pos])
        direction #(v/angle (v/displacement pivot (get-in document [:nodes % :pos])))
        start (direction moving)
        incident (m/incident-bonds document fixed)
        neighbour #(first (disj (:nodes %) fixed))
        wedges (into #{} (keep #(when (= fixed (m/wedged-atom %)) (neighbour %))) incident)
        atom (get-in document [:nodes fixed])
        tetrahedral? (and (<= (count incident) 4)
                          (or (:mol-parity atom) (:stereo-group atom) (seq wedges)))
        barriers (mapcat (fn [bond]
                           (let [other (neighbour bond)]
                             (when-not (= other moving)
                               (let [angle (direction other)
                                     stereo-double? (and (= 2 (:order bond)) (not (m/crossed-double? bond))
                                                         (or (= :N (get-in document [:nodes other :elem]))
                                                             (some #(not= fixed %) (m/neighbours document other))))
                                     ;; The projected volume also changes at opposed rays
                                     ;; when another bond supplies the wedge.
                                     planar-axis? (and tetrahedral? (seq (disj wedges moving other)))]
                                 (cond (or stereo-double? planar-axis?) [angle (+ angle 180)]
                                       tetrahedral? [angle])))))
                         incident)
        offsets (map #(mod (- % start) 360) barriers)]
    (when (seq offsets)
      ;; Keep the order of the spokes at a stereocentre and the side of a double bond.
      (if (some #(or (< % 1e-6) (> % (- 360 1e-6))) offsets) [0 0]
        [(min 0 (+ (- (apply max offsets) 360) margin))
         (max 0 (- (apply min offsets) margin))]))))

(defn- separable-bond-sides [document id]
  (let [bond (get-in document [:bonds id])
        [a b] (m/ends bond)
        position #(get-in document [:nodes % :pos])]
    (when (and a b (not (some some? (:abbreviation-ports bond)))
               (position a) (position b) (> (v/distance (position a) (position b)) 1e-6))
      (let [cut (update document :bonds dissoc id)
            side-a (m/component cut a)]
        (when-not (side-a b)
          (vec (sort-by (comp count :atoms)
                        [{:fixed a :moving b :atoms (m/component cut b)}
                         {:fixed b :moving a :atoms side-a}])))))))

(defn bond-resize-options [document id]
  (let [bond (get-in document [:bonds id])]
    (when-not (some some? (:abbreviation-ports bond))
      (when-let [frame (bond-frame document id)]
        (assoc frame :sides (separable-bond-sides document id))))))

(defn resize-bond
  "Resize a bond and check the final ink after applying any accompanying formatting."
  [document id length fixed & [format-bond]]
  (let [{:keys [axis midpoint sides] current :length} (bond-resize-options document id)
        side (if fixed (some #(when (= fixed (:fixed %)) %) sides) (first sides))
        bond (get-in document [:bonds id])
        [a] (m/ends bond)
        format-bond (or format-bond identity)]
    (when-not current
      (throw (ex-info "Choose a bond with a visible length and no custom abbreviation attachment" {:field :length})))
    (when-not (and (number? length) (<= (/ 1 65536) length (/ 2147483647 65536)))
      (throw (ex-info "Enter a positive bond length below 32768 pt" {:field :length})))
    (when (and fixed (not side))
      (throw (ex-info "Choose a fixed endpoint on a bond outside a ring" {:field :fixed})))
    (if (< (abs (- length current)) 1e-9) (format-bond document)
      (let [atoms (or (:atoms side) (m/component document a))
            selection (into #{} (map #(vector :nodes %)) atoms)
            factor (/ length current)
            direction (if (= a (:fixed side)) 1 -1)
            offset (v/scale axis (* direction (- factor 1)))
            f (if side #(v/translate % offset)
                  #(v/transform-with-origin (fn [p] (v/scale p factor)) % midpoint))
            resized (abbreviations/follow-linker-attachments document (m/transform-selection document selection f) atoms)]
        (when-not (every? (fn [atom]
                            (every? #(<= -32768 % (/ 2147483647 65536)) (get-in resized [:nodes atom :pos])))
                          atoms)
          (throw (ex-info "The resized molecule exceeds the drawing’s coordinate range" {:field :length})))
        (let [edited (format-bond (mechanism-arrows/refit-transformed-anchors document resized))
              affected (if side (translation-boundary-bonds document atoms) (incident-bonds document atoms))
              covered (drawing/newly-covered-bond-labels document edited affected
                                                         {bond (get-in edited [:bonds id])})]
          (when (seq covered)
            (throw (ex-info (if side "Atom labels would cover the bond"
                                "Atom labels would cover a bond in the ring")
                            {:field :length :covered-labels covered})))
          edited)))))

(defn- pivot-sides [document id]
  (when (= 1 (get-in document [:bonds id :order] 1))
    (mapv (fn [{:keys [fixed moving] :as side}]
            (assoc side :attachment id :limits (rotation-limits document fixed moving 6)))
          (separable-bond-sides document id))))

(defn alkene-sides [document id]
  (let [bond (get-in document [:bonds id])]
    (when (and (= 2 (:order bond)) (not (m/crossed-double? bond))
               (every? (fn [atom]
                         (and (= :C (get-in document [:nodes atom :elem] :C))
                              (< 1 (count (m/neighbours document atom)))))
                       (m/ends bond)))
      (separable-bond-sides document id))))

(defn branch-sides [document id]
  (when-let [sides (pivot-sides document id)]
    (filterv #(not= [0 0] (:limits %)) sides)))

(defn- mirror-in-bond [document {:keys [fixed moving]}]
  (let [origin (get-in document [:nodes fixed :pos])
        end (get-in document [:nodes moving :pos])
        axis (v/normalize (v/displacement origin end) 1)]
    (fn [point]
      (if (or (= point end) (= point origin)) point
        (let [offset (v/displacement origin point)
              along (v/scale axis (* 2 (v/inner-product offset axis)))]
          (v/translate origin (v/displacement offset along)))))))

(defn branch-reflection-sides [document id]
  (let [bond (get-in document [:bonds id])]
    (when (and bond (= 1 (:order bond 1)) (not (m/dative-bond? bond)))
      (filterv (fn [{:keys [atoms] :as side}]
                 (let [mirror (mirror-in-bond document side)]
                   (some (fn [atom]
                           (let [p (get-in document [:nodes atom :pos])]
                             (> (v/distance-squared p (mirror p)) 1e-12)))
                         atoms)))
               (separable-bond-sides document id)))))

(defn branch-copy-side [document id root]
  (when-let [bond (get-in document [:bonds id])]
    (when (m/plain-single-bond? bond)
      (let [sides (separable-bond-sides document id)]
        (if root
          (some #(when (= root (:moving %)) %) sides)
          (first sides))))))

(defn branch-cleanup-sides [document id]
  (let [bond (get-in document [:bonds id])]
    (when (and bond (= 1 (:order bond 1)) (not (m/dative-bond? bond)))
      (filterv #(< 1 (count (:atoms %))) (separable-bond-sides document id)))))

(def insertion-elements [:C :N :O :S])

(defn- special-atom? [node]
  (some (partial contains? node) [:abbreviation :generic-nickname :element-list :attachment-point]))

(defn- repeat-bonds? [document bonds]
  (some (fn [{:keys [bracket-members]}]
          (some (fn [[kind id]] (and (= kind :bonds) (bonds id))) bracket-members))
        (vals (:objects document))))

(defn- ring-starting-at [ring atom]
  (vec (take (count ring) (drop-while #(not= atom %) (cycle ring)))))

(defn- ring-from-edge [ring [a b]]
  (let [from-a (ring-starting-at ring a)]
    (if (= b (second from-a)) from-a
      (into [a] (rseq (subvec from-a 1))))))

(defn- convex-ring? [points]
  (let [turns (->> (partition 3 1 (concat points (take 2 points)))
                   (map (fn [[a b c]] (crossings/cross (v/displacement a b) (v/displacement b c))))
                   (remove #(< (abs %) 1e-7)))]
    (and (seq turns) (or (every? pos? turns) (every? neg? turns)))))

(defn- spiro-junctions [cut ring]
  (let [adjacent (aromatic/adjacency (ring-fills/bond-edges cut))]
    (filterv (fn [id]
               (let [neighbours (adjacent id)]
                 (and (<= 2 (count neighbours))
                      (some (partial ring-fills/cycle-edge? adjacent id) neighbours))))
             ring)))

(defn- ring-attachments [document ring bonds]
  (let [cut (update document :bonds #(apply dissoc % (keys bonds)))
        members (set ring)
        branches (into {} (map #(vector % (m/component cut %))) ring)
        pinned (into #{} (keep (fn [[root branch]] (when (< 1 (count (filter members branch))) root))) branches)
        seams (filterv #(and (every? pinned %) (= 2 (count (ring-fills/edge-faces document %))))
                       (aromatic/paired ring))
        spiro (filterv (complement pinned) (spiro-junctions cut ring))]
    ;; A bridge spanning unshared vertices does not describe a set of fused edges.
    (when (= pinned (into #{} cat seams))
      (let [edge (when (and (= 1 (count seams)) (empty? spiro)) (first seams))]
        (cond-> {:branches (apply dissoc branches (into pinned spiro))
                 :length (if edge (apply v/distance (ring-fills/points document edge))
                             (m/median-bond-length (assoc document :bonds bonds)))}
          edge (assoc :shared-edge edge)
          (and (nil? edge) (seq seams)) (assoc :shared-edges seams)
          (= 1 (count spiro)) (assoc :shared-atom (first spiro))
          (< 1 (count spiro)) (assoc :shared-atoms spiro))))))

(defn- resize-ring-bond? [bond seams]
  (case (:order bond 1)
    1 (or (m/plain-single-bond? bond) (m/wedged-atom bond))
    2 (or (#{:solid :bold} (:display bond :solid)) (m/crossed-double? bond))
    1.5 (contains? seams (:nodes bond))
    false))

(defn- saturated-carbon? [document id]
  (let [{:keys [elem charge radical] :or {elem :C charge 0 radical 0}} (get-in document [:nodes id])]
    (and (= :C elem) (zero? charge) (zero? radical)
         (every? #(and (= 1 (:order % 1)) (not (m/dative-bond? %))) (m/incident-bonds document id))
         (= 4 (+ (m/bond-order document id) (m/hydrogens document id))))))

(defn- regular-ring-site [document id]
  (let [ends (m/ends (get-in document [:bonds id]))
        faces (vals (ring-fills/edge-faces document ends))]
    (when (= 1 (count faces))
      (let [{:keys [face points]} (first faces)
            ring (ring-from-edge face ends)
            edges (set (aromatic/edges ring))
            bonds (into {} (filter #(edges (:nodes (val %)))) (:bonds document))]
        (when (and (= (count bonds) (count ring))
                   ;; A saturated carbon breaks the conjugation of an unsaturated face.
                   (or (every? #(= 1 (:order % 1)) (vals bonds))
                       (some (partial saturated-carbon? document) ring))
                   (not-any? #(special-atom? (get-in document [:nodes %])) ring)
                   (not (repeat-bonds? document (set (keys bonds))))
                   (convex-ring? points))
          (when-let [layout (ring-attachments document ring bonds)]
            (let [seams (into #{} (map set) (or (:shared-edges layout) (when-let [edge (:shared-edge layout)] [edge])))]
              (when (every? #(resize-ring-bond? % seams) (vals bonds))
                (assoc layout :ring ring)))))))))

(defn insertion-site [document id]
  (when-let [bond (get-in document [:bonds id])]
    (let [ends (map #(get-in document [:nodes %]) (m/ends bond))]
      (when (and (m/plain-single-bond? bond)
                 (every? :pos ends)
                 (> (apply v/distance (map :pos ends)) 1e-6)
                 (not-any? special-atom? ends)
                 (not (repeat-bonds? document #{id})))
        (if-let [sides (separable-bond-sides document id)] {:sides sides}
          (regular-ring-site document id))))))

(defn- crossing-pairs [document]
  (into #{} (map (fn [{:keys [over under]}] #{over under})) (drawing/bond-crossings document)))

(defn- split-insertion-bond [document id element moving joint]
  (let [original (get-in document [:bonds id])
        style (select-keys (:style original) [:color])
        [added atom] (m/add-atom document joint (cond-> {:elem element} (seq style) (assoc :style style)))
        new-bond (m/next-id added)
        ends (mapv #(if (= % moving) atom %) (m/ends original))
        ;; Preserve the ID and direction of the stroke on the stationary side.
        rewired (-> added
                    (assoc-in [:bonds id] (assoc original :nodes (set ends) :ends ends))
                    (cond-> (get-in added [:nodes moving :tetrahedral-order])
                      (update-in [:nodes moving :tetrahedral-order]
                                 #(mapv (fn [bond] (if (= bond id) new-bond bond)) %)))
                    (m/connect atom moving (select-keys original [:display :style])))]
    [rewired atom]))

(defn- layout-conflicts [original moved atoms length previous-crossings]
  (let [stationary (into [] (keep (fn [[id node]] (when-not (atoms id) (:pos node)))) (:nodes original))
        crowded? (some (fn [id]
                         (let [at (get-in moved [:nodes id :pos])]
                           (some #(< (v/distance-squared at %) (* 0.0625 length length)) stationary)))
                       atoms)
        crossings (count (set/difference (crossing-pairs moved) previous-crossings))]
    (+ crossings (if crowded? 1 0))))

(defn- subdivided-bond [whole divided]
  (when-let [atom (first (remove (:nodes whole) (keys (:nodes divided))))]
    (let [legs (filter (fn [[_ bond]] ((:nodes bond) atom)) (:bonds divided))
          ends (disj (into #{} (mapcat (comp :nodes val)) legs) atom)]
      (when (and (= 2 (count legs)) (= 2 (count ends)))
        (when-let [edge (some (fn [[id bond]] (when (= ends (:nodes bond)) id)) (:bonds whole))]
          [edge (mapv key legs)])))))

(defn- ring-bond-sources [before after]
  (or (when-let [[edge legs] (subdivided-bond before after)]
        (zipmap legs (repeat [edge])))
      (when-let [[edge legs] (subdivided-bond after before)]
        {edge legs})))

(defn- changed-ink-obstacles [before after moved sources]
  (let [stationary-atoms (remove moved (keys (:nodes after)))
        originals #(get sources % [%])
        ink (fn [candidate [kind id]]
              (when (get-in candidate [kind id])
                (if (= :bonds kind)
                  (drawing/bond-paint-regions candidate id before)
                  (let [{:keys [runs box]} (drawing/label-layout candidate id)]
                    (when (seq runs) [{:box (into (first box) (second box))}])))))
        contacts (fn [candidate [kind id :as item]]
                   (when-let [paint (seq (ink candidate item))]
                     {:nodes (drawing/atom-label-contact before paint moved stationary-atoms)
                      ;; Crossing gaps are a display convention. Check the full strokes.
                      :bonds (drawing/bond-ink-contact candidate paint (if (= :bonds kind) (get-in candidate [:bonds id :nodes]) #{id})
                                                      (keys (:bonds candidate)) before {:ignore-gaps? true})
                      :objects (drawing/foreground-artwork-contact before paint)}))
        items (concat (map #(vector :nodes %) moved)
                      (keep (fn [[id bond]]
                              (when (or (some moved (:nodes bond)) (not= bond (get-in before [:bonds id])))
                                [:bonds id]))
                            (:bonds after)))
        {:keys [nodes bonds objects]}
        (reduce (fn [result [kind id :as item]]
                  (let [proposed (contacts after item)]
                    (if (some seq (vals proposed))
                      (let [previous-ids (if (= :bonds kind) (originals id) [id])
                            existing (apply merge-with set/union (map #(contacts before [kind %]) previous-ids))
                            new-bonds (into #{} (remove #(some (:bonds existing #{}) (originals %))) (:bonds proposed))
                            new-contacts (assoc (merge-with set/difference proposed existing) :bonds new-bonds)]
                        (merge-with set/union result new-contacts))
                      result)))
                {} items)
        stationary (into #{} (filter #(= (get-in before [:objects %]) (get-in after [:objects %]))) objects)]
    (when (or (seq nodes) (seq bonds) (seq stationary))
      {:nodes nodes :bonds bonds :objects stationary})))

(defn- mechanism-obstructions [before after]
  (try
    (mechanism-arrows/check-arrow-clearance before after)
    (catch cljs.core.ExceptionInfo error
      (let [{:keys [feature arrow obstacles]} (ex-data error)]
        (if (= feature :mechanism-clearance)
          {:mechanism-arrows #{arrow} :arrow-obstacles (disj obstacles [:stationary-arrow arrow])}
          (throw error))))))

(defn ring-resize-obstacles [before after]
  (let [moved (into #{} (keep (fn [[id node]]
                               (when (not= (:pos node) (get-in before [:nodes id :pos])) id)))
                    (:nodes after))]
    (merge (changed-ink-obstacles before after moved (ring-bond-sources before after))
           (mechanism-obstructions before after))))

(defn expansion-obstacles [before after]
  (let [changed (into #{} (keep (fn [[id node]] (when (not= node (get-in before [:nodes id])) id)))
                    (:nodes after))]
    (merge (changed-ink-obstacles before after changed nil)
           (mechanism-obstructions before after))))

(defn- insert-on-side [document id element {:keys [fixed moving atoms]} bend previous-crossings]
  (let [a (get-in document [:nodes fixed :pos])
        joint (get-in document [:nodes moving :pos])
        length (v/distance a joint)
        turn (if (= bend :left) 60 -60)
        ;; Continue from the new joint with a rotated copy of the moving branch.
        transform #(v/translate joint (v/rotate-degrees (v/displacement a %) turn))
        [rewired atom] (split-insertion-bond document id element moving joint)
        moved (m/transform-selection rewired (m/molecular-items rewired atoms) transform)]
    {:document moved :atom atom :fixed fixed :bend bend
     :conflicts (layout-conflicts document moved (conj atoms atom) length previous-crossings)}))

(defn- ring-bisector [positions a b c]
  (let [centre (positions b)
        axis (reduce v/translate (map #(v/normalize (v/displacement (positions %) centre) 1) [a c]))]
    (if (> (v/len-squared axis) 1e-10) axis
      (v/displacement (aromatic/center (vals positions)) centre))))

(defn- ring-positions [document ring]
  (into {} (map #(vector % (get-in document [:nodes % :pos]))) ring))

(defn- ring-side [ring positions]
  (if (pos? (aromatic/signed-area-twice (mapv positions ring))) :right :left))

(defn- fused-ring-positions [ring original new-ring [a b :as edge]]
  (let [ordered (ring-from-edge new-ring edge)
        positions (construction/polygon-from-edge (original a) (original b) (count ordered) (ring-side ring original))]
    (assoc (zipmap ordered positions) a (original a) b (original b))))

(defn- ring-neighbour [ring pin other]
  (some (fn [[a b]]
          (when-not (#{a b} other) (cond (= a pin) b (= b pin) a)))
        (aromatic/paired ring)))

(defn- check-junction-ray [document original positions pin old-ray new-ray size junction]
  (when-let [[lo hi] (rotation-limits document pin old-ray 0)]
    (let [before (v/displacement (original pin) (original old-ray))
          after (v/displacement (positions pin) (positions new-ray))
          turn (v/signed-angle (- (v/angle after) (v/angle before)))]
      (when-not (<= (- lo 1e-7) turn (+ hi 1e-7))
        (throw (ex-info (str "This shape would change stereochemistry at the " junction " junction")
                        {:atom pin :ring-size size}))))))

(defn- check-fused-rotation [document ring original new-ring positions shared-edge]
  (doseq [[pin other] (aromatic/paired shared-edge)]
    (check-junction-ray document original positions pin
                        (ring-neighbour ring pin other) (ring-neighbour new-ring pin other)
                        (count new-ring) "fused")))

(defn- ring-axes [ring positions]
  (into {} (map (fn [[a b c]] [b (ring-bisector positions a b c)]))
        (partition 3 1 (concat ring (take 2 ring)))))

(defn- ring-rays [ring pin]
  (let [ordered (ring-starting-at ring pin)]
    [(peek ordered) (second ordered)]))

(defn- check-spiro-rotation [document ring original resized positions pins]
  (doseq [pin pins
          [old-ray new-ray] (map vector (ring-rays ring pin) (ring-rays resized pin))]
    (check-junction-ray document original positions pin old-ray new-ray (count resized) "spiro")))

(defn- pin-spiro-ring [ring original resized positions pin]
  (let [[a b] (ring-rays ring pin)
        [c d] (ring-rays resized pin)
        old-axis (ring-bisector original a pin b)
        new-axis (ring-bisector positions c pin d)
        turn (- (v/angle new-axis) (v/angle old-axis))
        from (positions pin)
        to (original pin)]
    (into {pin to}
          (map (fn [id]
                 [id (v/translate to (v/rotate-degrees (v/displacement from (positions id)) turn))]))
          (remove #{pin} resized))))

(defn- ring-paths [ring pins start]
  (let [ordered (conj (ring-starting-at ring start) start)
        cuts (keep-indexed (fn [index id] (when (pins id) index)) ordered)]
    (mapv (fn [[from to]] (subvec ordered from (inc to))) (partition 2 1 cuts))))

(defn- arc-chord [segments half-turn]
  (if (< (abs half-turn) 1e-8) segments
    (/ (js/Math.sin (* segments half-turn)) (js/Math.sin half-turn))))

(defn- arc-turn [segments ratio]
  ;; For equal edges, increasing the total turn toward a full revolution
  ;; shortens the chord from the sum of the edges to zero.
  (loop [low 0 high (/ js/Math.PI segments) iteration 0]
    (let [half (* 0.5 (+ low high))]
      (cond
        (= 36 iteration) (* 2 (v/radian-to-degree half))
        (> (arc-chord segments half) ratio) (recur half high (inc iteration))
        :else (recur low half (inc iteration))))))

(defn- arc-positions [ring original resized path turn length]
  (let [segments (dec (count path))
        from (original (first path))
        to (original (peek path))
        turn (if (= :left (ring-side ring original)) turn (- turn))
        edge (v/rotate-degrees (v/normalize (v/displacement from to) length) (* -0.5 (dec segments) turn))
        points (reductions v/translate from (take (dec segments) (iterate #(v/rotate-degrees % turn) edge)))
        pinned (into (select-keys original resized) (map vector (butlast (rest path)) (rest points)))]
    (when (convex-ring? (mapv pinned resized)) pinned)))

(defn- departure-angle [positions path]
  (let [origin (positions (first path))
        axis (v/displacement origin (positions (peek path)))
        edge (v/displacement origin (positions (second path)))]
    (abs (v/signed-angle (- (v/angle edge) (v/angle axis))))))

(defn- fit-edited-arc [ring original resized pins length & [fit-length?]]
  (let [pins (set pins)
        start (some pins ring)
        [before path] (some (fn [[before after :as pair]] (when (not= before after) pair))
                            (map vector (ring-paths ring pins start) (ring-paths resized pins start)))
        segments (dec (count path))
        distance (v/distance (original (first path)) (original (peek path)))]
    (if (= 1 segments)
      (arc-positions ring original resized path 0 distance)
      (or (when (< (+ distance 1e-6) (* length segments))
            (arc-positions ring original resized path (arc-turn segments (/ distance length)) length))
          (when fit-length?
            ;; Keep the fallback inside the old departure angles rather than
            ;; moving a neighbouring fused ring to fit the old bond length.
            (let [departure (min (departure-angle original before) (departure-angle original (vec (rseq before))))
                  turns (max (dec segments) (- (count before) 2))
                  turn (min (/ (* 2 departure) turns) (/ 360 (inc segments)))
                  length (/ distance (arc-chord segments (v/degree-to-radian (/ turn 2))))]
              (arc-positions ring original resized path turn length)))))))

(defn- fit-spiro-chord [original resized positions [a b]]
  ;; A short path may be too stretched to bow at the old bond length.
  ;; Keep a regular perimeter with both shared centres at their exact positions.
  (let [from (positions a)
        to (original a)
        source (v/displacement from (positions b))
        target (v/displacement to (original b))
        turn (- (v/angle target) (v/angle source))
        scale (/ (v/len target) (v/len source))]
    (into {a to b (original b)}
          (map (fn [id]
                 [id (v/translate to (v/rotate-degrees (v/scale (v/displacement from (positions id)) scale) turn))]))
          (remove #{a b} resized))))

(defn- pin-ring-junctions [document ring original resized positions
                           {:keys [shared-edge shared-edges shared-atom shared-atoms length]}
                           {:keys [turn length-factor] :or {turn 0}} anchor]
  (let [spiro (or shared-atoms (when shared-atom [shared-atom]))
        seams (or shared-edges (when shared-edge [shared-edge]))
        positions (cond
                    length-factor
                    (or (fit-edited-arc ring original resized (into (set spiro) cat seams) (* length length-factor))
                        (throw (ex-info "This ring cannot fit between its fixed junctions" {:ring-size (count resized)})))
                    (or shared-edges (< 2 (count spiro)))
                    (or (fit-edited-arc ring original resized (into (set spiro) cat shared-edges) length true)
                        (throw (ex-info "This ring cannot fit between its fixed junctions" {:ring-size (count resized)})))
                    shared-atom (pin-spiro-ring ring original resized positions shared-atom)
                    shared-atoms (or (fit-edited-arc ring original resized shared-atoms length)
                                     (fit-spiro-chord original resized positions shared-atoms))
                    :else positions)
        pivot (if shared-atom (original shared-atom) anchor)
        positions (if (zero? turn) positions
                    (update-vals positions #(v/translate pivot (v/rotate-degrees (v/displacement pivot %) turn))))]
    (doseq [edge seams]
      (check-fused-rotation document ring original resized positions edge))
    (check-spiro-rotation document ring original resized positions spiro)
    positions))

(defn- carry-ring-branches [document old-ring old-pos new-ring new-pos branches]
  (let [before (ring-axes old-ring old-pos)
        after (ring-axes new-ring new-pos)]
    ;; Carry each branch with the rotation of its vertex's outward bisector.
    (reduce (fn [drawing [root branch]]
              (let [angle (- (v/angle (after root)) (v/angle (before root)))
                    transform #(v/translate (new-pos root) (v/rotate-degrees (v/displacement (old-pos root) %) angle))]
                (m/transform-selection drawing (m/molecular-items drawing branch) transform false)))
            document branches)))

(defn- alkene-ray-side [document a b at other]
  (let [pos #(get-in document [:nodes % :pos])
        axis (v/normalize (v/displacement (pos a) (pos b)) 1)
        ray (v/normalize (v/displacement (pos at) (pos other)) 1)
        side (crossings/cross axis ray)]
    (when (> (abs side) 1e-6) (if (pos? side) 1 -1))))

(defn- changed-ring-alkene [before after affected]
  (first
   (for [[id bond] (:bonds before)
         :let [[a b] (m/ends bond)]
         :when (and (= 2 (:order bond)) (not (m/crossed-double? bond)) (some affected [a b])
                    (every? #(or (< 1 (count (m/neighbours before %)))
                                 (= :N (get-in before [:nodes % :elem]))) [a b]))
         [at opposite] [[a b] [b a]]
         :let [old (disj (m/neighbours before at) opposite)
               current (disj (m/neighbours after at) opposite)
               replacement (first (set/difference current old))]
         other old
         :let [target (if (current other) other replacement)
               side (alkene-ray-side before a b at other)]
         :when (and side target (not= side (alkene-ray-side after a b at target)))]
     id)))

(defn- carry-aromatic-circles [before after]
  (if-not (seq (:aromatic before)) after
    ;; The resized ring can change a component without changing another aromatic system in it.
    (let [unchanged? (fn [{:keys [boundary seams bonds]}]
                       (let [ids (vec (sort (into seams boundary)))]
                         (and (every? (:bonds after) bonds)
                              (= (m/aromatic-signature before ids)
                                 (m/aromatic-signature after ids)))))
          entries (into [] (keep (fn [{:keys [atoms systems] :as entry}]
                                   (when-let [surviving (not-empty (filterv unchanged? systems))]
                                     (let [ids (filterv (:nodes after) atoms)]
                                       (assoc entry :atoms ids :signature (m/aromatic-signature after ids)
                                              :systems surviving)))))
                        (m/aromatic-entries before))]
      (cond-> (dissoc after :aromatic)
        (seq entries) (assoc :aromatic entries)))))

(defn- finish-ring-resize [before after ring resized branches]
  (let [affected (into (set ring) cat (vals branches))]
    (when-let [id (changed-ring-alkene before after affected)]
      (throw (ex-info "This shape would change double-bond stereochemistry"
                      {:bond id :ring-size (count resized)})))
    (carry-aromatic-circles before (m/preserve-multiple-bond-spacing before after affected))))

(defn- transfer-ring-fill [before after old-ring new-ring]
  (let [face (ring-fills/boundary old-ring)]
    (if-let [colour (get-in before [:ring-fills face])]
      (-> after (ring-fills/set-fill face nil)
          (ring-fills/set-fill (ring-fills/boundary new-ring) colour))
      after)))

(defn- expanded-ring-positions [ring original expanded length fixed]
  (let [[a b] ring
        from (original a)
        to (original b)
        midpoint (v/scale (v/translate from to) 0.5)
        axis (v/normalize (v/displacement from to) length)
        side (ring-side ring original)
        size (count expanded)
        half (/ (if (= side :left) 180 -180) size)
        first-edge (v/rotate-degrees axis (- half))
        first-atom (v/displacement (v/scale axis (js/Math.cos (v/degree-to-radian half))) midpoint)
        polygon (construction/polygon-from-edge first-atom (v/translate first-atom first-edge) size side)
        offset (if fixed (v/displacement (polygon (if (= a fixed) 0 2)) (original fixed)) [0 0])]
    (zipmap expanded (mapv #(v/translate % offset) polygon))))

(defn- expand-ring [document id element {:keys [ring branches length shared-edge shared-edges shared-atom shared-atoms] :as site} fixed fit]
  (let [[a b] ring
        original (ring-positions document ring)
        to (original b)
        [rewired atom] (split-insertion-bond document id element b to)
        expanded (into [a atom] (rest ring))
        anchor (or (original fixed) (v/scale (v/translate (original a) to) 0.5))
        positions (if shared-edge (fused-ring-positions ring original expanded shared-edge)
                      (expanded-ring-positions ring original expanded length (when-not (or shared-atom shared-atoms) fixed)))
        positions (pin-ring-junctions document ring original expanded positions site fit anchor)
        moved (carry-ring-branches rewired ring original expanded positions branches)
        moved (m/transform-selection moved #{[:nodes atom]} #(v/translate % (v/displacement to (positions atom))) false)
        moved (finish-ring-resize document moved ring expanded branches)
        filled (transfer-ring-fill document moved ring expanded)]
    {:document filled :atom atom :fixed fixed :ring-size (count expanded) :shared-edge shared-edge
     :shared-edges shared-edges :shared-atom shared-atom :shared-atoms shared-atoms
     :conflicts (layout-conflicts document filled (into #{atom} cat (vals branches)) length (crossing-pairs document))}))

(defn- refit-edited-bond-arrows [before bond result & [options]]
  (try
    (update result :document #(mechanism-arrows/refit-transformed-anchors
                               before % (assoc options :require-clearance? true :edited-bonds #{bond})))
    (catch cljs.core.ExceptionInfo error
      (if (= :mechanism-clearance (:feature (ex-data error)))
        (throw (ex-info (ex-message error) (merge (ex-data error) (select-keys result [:fixed :bend :ring-size])) error))
        (throw error)))))

(defn- fit-resized-ring [before site build]
  (let [initial (build nil)
        clear? (fn [{:keys [document]}]
                 (let [{:keys [document blocked? separator-blocked?]}
                       (reaction-geometry/reflow-edited-participants before (mechanism-arrows/reflow-edited-ink before document))]
                   (and (not (or blocked? separator-blocked?)) (nil? (ring-resize-obstacles before document)))))
        candidate (fn [fit]
                    (try
                      (let [proposal (build fit)]
                        (when (and (zero? (:conflicts proposal)) (clear? proposal))
                          (assoc proposal :clear-fit? true)))
                      (catch cljs.core.ExceptionInfo error
                        (when-not (or (:ring-size (ex-data error))
                                      (= :mechanism-clearance (:feature (ex-data error))))
                          (throw error)))))]
    (if (clear? initial)
      initial
      ;; Keep the edit centred. When two or more points pin the ring, adjust
      ;; only the edited arc and keep its edges all the same length.
      (let [options (if (some site [:shared-edge :shared-edges :shared-atoms])
                      (map #(hash-map :length-factor %) [0.95 1.05 0.9 1.1])
                      (map #(hash-map :turn %) [7.5 -7.5 15 -15]))]
        (or (some candidate options) initial)))))

(defn insert-atom-into-bond [document id {:keys [element fixed bend] :or {element :C}}]
  (let [{:keys [sides ring shared-edge shared-edges shared-atom shared-atoms] :as site} (insertion-site document id)
        side (if fixed (some #(when (= fixed (:fixed %)) %) sides) (first sides))]
    (when (and shared-edge fixed)
      (throw (ex-info "Both atoms on the shared edge stay fixed" {:bond id :fixed fixed})))
    (when (and shared-edges fixed)
      (throw (ex-info "All atoms on the shared edges stay fixed" {:bond id :fixed fixed :shared-edges shared-edges})))
    (when (and shared-atom fixed (not= shared-atom fixed))
      (throw (ex-info "The shared atom stays fixed" {:bond id :fixed fixed :shared-atom shared-atom})))
    (when (and shared-atoms fixed (not (some #{fixed} shared-atoms)))
      (throw (ex-info "The shared atoms stay fixed" {:bond id :fixed fixed :shared-atoms shared-atoms})))
    (when-not (or side (and ring (or (nil? fixed) (= shared-atom fixed)
                                    (some #{fixed} shared-atoms) (some #{fixed} (take 2 ring)))))
      (throw (ex-info "Choose a single branch bond or an eligible single bond on the outside of a ring" {:bond id})))
    (when-not (some #{element} insertion-elements)
      (throw (ex-info "Choose a carbon, nitrogen, oxygen or sulfur atom" {:element element})))
    (when-not (contains? #{nil :left :right} bend)
      (throw (ex-info "Choose a left or right bend" {:bend bend})))
    (if ring
      (do (when bend (throw (ex-info "A ring expansion follows its existing winding" {:bond id})))
          (fit-resized-ring document site #(refit-edited-bond-arrows document id (expand-ring document id element site fixed %))))
      (refit-edited-bond-arrows
       document id
       (let [crossings (crossing-pairs document)
             initial (insert-on-side document id element side (or bend :left) crossings)]
         (if (and (nil? bend) (pos? (:conflicts initial)))
           (let [alternate (insert-on-side document id element side :right crossings)]
             (if (< (:conflicts alternate) (:conflicts initial)) alternate initial))
           initial))))))

(defn- anchored-items? [document items]
  (some #(some (comp items :item) (vals (:anchors %))) (vals (:objects document))))

(defn- contraction-site [document id neighbours bond]
  (when-let [{:keys [ring branches] :as site} (regular-ring-site document bond)]
    (when (and (> (count ring) 3)
               (> (apply v/distance (map #(get-in document [:nodes % :pos]) neighbours)) 1e-6))
      (let [start (count (take-while #(not= id %) ring))
            [b & other] (take (dec (count ring)) (drop (inc start) (cycle ring)))]
        (assoc site :contracted (into [(last other) b] (butlast other))
               :branches (dissoc branches id))))))

(defn linker-site [document id]
  (let [node (get-in document [:nodes id])
        incident (m/incident-bonds document id)]
    (when (and (= 2 (count incident)) (every? m/plain-single-bond? incident)
               (not (special-atom? node)) (atoms/simple-label? node)
               (zero? (or (:charge node) 0)) (zero? (or (:radical node) 0)))
      (let [[a b :as neighbours] (vec (sort (m/neighbours document id)))
            bonds (into {} (keep (fn [[bond-id bond]]
                                   (when ((:nodes bond) id)
                                     [(first (remove #{id} (m/ends bond))) bond-id]))) (:bonds document))
            bond-ids (set (vals bonds))]
        (when (and (= 2 (count neighbours))
                   (not ((m/neighbours document a) b))
                   (not (repeat-bonds? document bond-ids)) (not (anchored-items? document #{[:nodes id]}))
                   (every? (fn [other]
                             (let [end (get-in document [:nodes other])]
                               (and (not (special-atom? end)) (:pos end) (:pos node)
                                    (> (v/distance (:pos node) (:pos end)) 1e-6)))) neighbours))
          (let [cut (update document :bonds #(apply dissoc % bond-ids))
                part-b (m/component cut b)]
            (if (part-b a)
              (when-let [ring (contraction-site document id neighbours (bonds a))]
                (assoc ring :bonds bonds))
              {:bonds bonds
               :sides (vec (sort-by (juxt (comp count :atoms) :fixed)
                                    [{:fixed a :moving b :atoms part-b}
                                     {:fixed b :moving a :atoms (m/component cut a)}]))})))))))

(defn- reconnect-linker [document id a b bonds]
  (let [kept (bonds a)
        removed (bonds b)
        original (get-in document [:bonds kept])
        ends (mapv #(if (= % id) b %) (m/ends original))
        length-a (m/bond-length document original)
        length (+ length-a (m/bond-length document (get-in document [:bonds removed])))
        distance {a 0 id length-a b length}
        follows-path? (= a (first ends))
        ;; Carry each site by its distance along the old two-bond path.
        anchor-to-link (fn [{[kind bond] :item :keys [fraction] :as anchor}]
                         (if (and (= :bonds kind) (#{kept removed} bond) (number? fraction))
                           (let [[start end] (map distance (m/ends (get-in document [:bonds bond])))
                                 along (min 1 (max 0 (/ (+ start (* fraction (- end start))) length)))]
                             (assoc anchor :item [:bonds kept] :fraction (if follows-path? along (- 1 along))))
                           anchor))]
    (-> document
        (assoc-in [:bonds kept] (assoc original :nodes (set ends) :ends ends))
        (cond-> (get-in document [:nodes b :tetrahedral-order])
          (update-in [:nodes b :tetrahedral-order] #(mapv (fn [bond] (if (= bond removed) kept bond)) %))
          (some :anchors (vals (:objects document)))
          (update :objects update-vals #(m/map-arrow-anchors % anchor-to-link)))
        (m/delete-selection #{[:nodes id]}))))

(defn- refit-reconnected-arrows [before {:keys [bond] :as result}]
  (refit-edited-bond-arrows before bond result {:merged-items #{[:bonds bond]}}))

(defn- shorten-chain [document id bonds {:keys [fixed moving atoms]}]
  (let [position #(get-in document [:nodes % :pos])
        joint (position id)
        end (position moving)
        axis (v/displacement (position fixed) joint)
        angle (- (v/angle axis) (v/angle (v/displacement joint end)))
        transform #(v/translate joint (v/rotate-degrees (v/displacement end %) angle))
        rewired (reconnect-linker document id fixed moving bonds)
        moved (m/transform-selection rewired (m/molecular-items rewired atoms) transform false)]
    {:document moved :bond (bonds fixed) :fixed fixed
     :conflicts (layout-conflicts (update document :nodes dissoc id) moved atoms (v/len axis) (crossing-pairs document))}))

(defn- contracted-ring-positions [ring original contracted length fixed]
  (let [[a b] contracted
        axis (v/normalize (v/displacement (original a) (original b)) length)
        start (cond
                (= fixed a) (original a)
                (= fixed b) (v/displacement axis (original b))
                :else (v/scale (v/translate (v/displacement axis (original a)) (original b)) 0.5))
        polygon (construction/polygon-from-edge start (v/translate start axis) (count contracted) (ring-side ring original))]
    (zipmap contracted polygon)))

(defn- contract-ring [document id {:keys [ring contracted branches length bonds shared-edge shared-edges shared-atom shared-atoms] :as site} fixed fit]
  (let [[a b] contracted
        original (ring-positions document ring)
        positions (if shared-edge (fused-ring-positions ring original contracted shared-edge)
                      (contracted-ring-positions ring original contracted length (when-not (or shared-atom shared-atoms) fixed)))
        anchor (or (original fixed) (v/scale (v/translate (original a) (original b)) 0.5))
        positions (pin-ring-junctions document ring original contracted positions site fit anchor)
        kept (if (= b fixed) b a)
        rewired (reconnect-linker document id kept (if (= kept a) b a) bonds)
        moved (carry-ring-branches rewired ring original contracted positions branches)
        moved (finish-ring-resize document moved ring contracted branches)
        filled (transfer-ring-fill document moved ring contracted)]
    {:document filled :bond (bonds kept) :fixed fixed :ring-size (count contracted) :shared-edge shared-edge
     :shared-edges shared-edges :shared-atom shared-atom :shared-atoms shared-atoms
     :conflicts (layout-conflicts (update document :nodes dissoc id) filled (into #{} cat (vals branches))
                                 length (crossing-pairs document))}))

(defn remove-linker [document id fixed]
  (let [{:keys [bonds sides contracted shared-edge shared-edges shared-atom shared-atoms] :as site} (linker-site document id)
        side (if fixed (some #(when (= fixed (:fixed %)) %) sides) (first sides))]
    (when (and shared-edge fixed)
      (throw (ex-info "Both atoms on the shared edge stay fixed" {:atom id :fixed fixed})))
    (when (and shared-edges fixed)
      (throw (ex-info "All atoms on the shared edges stay fixed" {:atom id :fixed fixed :shared-edges shared-edges})))
    (when (and shared-atom fixed (not= shared-atom fixed))
      (throw (ex-info "The shared atom stays fixed" {:atom id :fixed fixed :shared-atom shared-atom})))
    (when (and shared-atoms fixed (not (some #{fixed} shared-atoms)))
      (throw (ex-info "The shared atoms stay fixed" {:atom id :fixed fixed :shared-atoms shared-atoms})))
    (cond
      side (let [result (refit-reconnected-arrows document (shorten-chain document id bonds side))]
             (mechanism-arrows/check-arrow-clearance document (:document result))
             result)
      (and contracted (or (nil? fixed) (= shared-atom fixed) (some #{fixed} shared-atoms) (some #{fixed} (take 2 contracted))))
      (fit-resized-ring document site #(refit-reconnected-arrows document (contract-ring document id site fixed %)))
      :else (throw (ex-info "Choose an atom joining two single bonds in an eligible chain or ring" {:atom id :fixed fixed})))))

(defn selected-branch [document selection]
  (when (every? #(#{:nodes :bonds} (first %)) selection)
    (let [atoms (m/selection-nodes document selection)]
      (when (< 1 (count atoms) (count (:nodes document)))
        (let [crosses? (fn [[_ bond]]
                         (let [[a b] (m/ends bond)]
                           (not= (contains? atoms a) (contains? atoms b))))
              [[attachment] second-crossing] (filter crosses? (:bonds document))]
          (when (and attachment (nil? second-crossing))
            (some #(when (= atoms (:atoms %)) %) (pivot-sides document attachment))))))))

(defn branch-rotation-angle [requested [low high :as limits]]
  (let [requested (v/signed-angle requested)]
    (if limits
      (let [equivalent [requested (- requested 360) (+ requested 360)]]
        (or (some #(when (<= low % high) %) equivalent)
            (apply min-key #(abs (v/signed-angle (- % requested))) limits)))
      requested)))

(defn rotate-branch [document {:keys [fixed atoms]} angle]
  (if (zero? angle) document
    (let [selection (into #{} (map #(vector :nodes %)) atoms)
          origin (get-in document [:nodes fixed :pos])
          rotated (rotate-artwork document selection angle origin nil)]
      (drawing/reflow-imported-labels document rotated #{fixed}))))

(defn branch-clearance [document {:keys [fixed atoms]}]
  (let [bonds (into [] (keep (fn [[id bond]] (when (some atoms (:nodes bond)) id))) (:bonds document))
        attached (conj atoms fixed)
        artwork? (some m/layerable-artwork? (vals (:objects document)))
        carried (into #{} (keep (fn [[_ id]]
                                  (when (and (m/layerable-artwork? (get-in document [:objects id]))
                                             (not (m/background-artwork? document id))) id)))
                      (m/attached-object-items document atoms))
        label-ink (fn [candidate id]
                    (let [{:keys [runs box]} (drawing/label-layout candidate id)]
                      (when (seq runs) {:box (into (first box) (second box))})))
        contacts (fn [candidate]
                   (let [strokes (into [] (mapcat #(drawing/bond-paint-regions candidate %)) bonds)
                         labels (into [] (keep #(label-ink candidate %)) atoms)
                         ink (into labels (mapcat #(drawing/object-ink-regions candidate %)) carried)
                         pivot-label (label-ink candidate fixed)
                         marks (cond-> (into strokes ink) pivot-label (conj pivot-label))]
                     {:nodes (drawing/atom-label-contact document marks attached)
                      :bonds (when (seq ink) (drawing/bond-ink-contact document ink atoms))
                      :objects (when artwork?
                                 (set/difference (drawing/foreground-artwork-contact document marks) carried))}))
        existing (delay (contacts document))]
    (fn [rotated]
      (when-not (identical? rotated document)
        (let [{:keys [nodes bonds objects]} (contacts rotated)
              labels (set/difference nodes (:nodes @existing))
              covered (set/difference bonds (:bonds @existing))
              ;; A linked condition that already followed the branch is checked by reaction layout.
              artwork (into #{} (filter #(= (get-in document [:objects %]) (get-in rotated [:objects %])))
                            (set/difference objects (:objects @existing)))]
          (not-empty (cond-> {}
                       (seq labels) (assoc :nodes labels)
                       (seq covered) (assoc :bonds covered)
                       (seq artwork) (assoc :objects artwork))))))))

(defn branch-obstruction [{:keys [nodes bonds objects mechanism-arrows]}]
  (cond (seq nodes) "an atom label"
        (seq bonds) "another bond"
        (seq mechanism-arrows) "a mechanism arrow"
        (seq objects) "foreground artwork"))

(defn branch-obstruction-message [subject {:keys [arrow-obstacles] :as obstacles}]
  (if (seq arrow-obstacles)
    (str "The mechanism arrow would cross " (mechanism-arrows/obstruction-description arrow-obstacles))
    (when-let [obstruction (branch-obstruction obstacles)]
      (str subject " would cross " obstruction))))

(defn branch-rotation [document side angle {:keys [clearance allow-overlap?]}]
  (let [rotated (rotate-branch document side angle)
        {candidate :document :as layout} (reaction-geometry/reflow-edited-participants document rotated)
        obstacles (when-not allow-overlap?
                    (or ((or clearance (branch-clearance document side)) candidate)
                        (mechanism-obstructions document candidate)))]
    (if obstacles
      (assoc layout :document nil :obstacles obstacles :blocked-preview candidate)
      layout)))

(defn mirrored-branch-obstacles [before side after]
  (let [moving (into #{} (keep (fn [[id bond]] (when (some (:atoms side) (:nodes bond)) id))) (:bonds before))
        crossings (set/difference (crossing-pairs after) (crossing-pairs before))
        crossed (into #{} (comp (filter #(some moving %)) cat (remove moving)) crossings)]
    (not-empty (cond-> (merge ((branch-clearance before side) after)
                              (mechanism-obstructions before after))
                 (seq crossed) (update :bonds set/union crossed)))))

(defn preferred-branch-preview [sides]
  (or (first (remove :obstacles sides)) (first sides)))

(defn- scale-artwork [document selection factor origin stationary]
  (if (= 1 factor) document
    (let [origin (or origin (center (bounds document selection)))
          resize #(v/transform-with-origin (fn [p] (v/scale p factor)) % origin)]
      (if-let [[id caption] (single-caption document selection)]
        (let [size (:font-size (drawing/style document caption))
              scaled (captions/scale-type (update caption :pos resize) size factor)]
          (assoc-in document [:objects id]
                    (cond-> scaled
                      (:wrap-width caption)
                      (update :wrap-width captions/scaled-wrap-width factor))))
        (transform-artwork document (transform-items document selection stationary) resize stationary)))))

(defn scale [document selection factor origin & [{:keys [stationary allow-overlap?]}]]
  (let [scaled (scale-artwork document selection factor origin stationary)
        fitted (mechanism-arrows/refit-transformed-anchors document scaled {:require-clearance? true})]
    (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document fitted))
    fitted))

(defn placement-center [document selection]
  (let [selection (m/expand-selection document selection)
        attached (m/attached-object-items document (m/selection-nodes document selection))]
    (center (bounds document (into selection attached)))))

(defn- transformed-selection [document selection {:keys [at angle factor pivot-atom allow-overlap?] :or {angle 0 factor 1}}]
  (let [selection (m/expand-selection document selection)
        _ (when (and pivot-atom (not (contains? (m/selection-nodes document selection) pivot-atom)))
            (throw (ex-info "Choose a pivot atom in the selection" {:atom pivot-atom})))
        anchor (if pivot-atom #(get-in % [:nodes pivot-atom :pos]) #(placement-center % selection))
        pivot (anchor document)
        scaled (mechanism-arrows/refit-transformed-anchors document (scale-artwork document selection factor pivot nil))
        result (rotate-artwork scaled selection (mod angle 360) pivot nil)
        delta (v/displacement (anchor result) (or at pivot))]
    (when-not (every? js/Number.isFinite delta)
      (throw (ex-info "The transform exceeds the drawing’s coordinate range" {})))
    (let [motion (if (every? zero? delta) {:document result}
                   (translation result selection delta {:allow-overlap? true}))
          _ (when-let [error (:mechanism-error motion)] (throw error))
          final (mechanism-arrows/refit-transformed-anchors document (:document motion) {:require-clearance? true})]
      (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document final))
      (assoc motion :document final))))

(defn resize-artwork [document id size & [{:keys [allow-overlap?]}]]
  (let [original (get-in document [:objects id])]
    (when-not (artwork/graphic? original)
      (throw (ex-info "Choose an embedded SVG or raster image." {})))
    (let [resized (artwork/resize original size)]
      (if (= resized original) document
        (let [result (assoc-in document [:objects id] resized)]
          (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document result))
          result)))))

(defn- box-frame [[l t r b :as box] zoom pair & [to-world grip-operation]]
  (let [point (or to-world
                  (when-let [[across down] (:axes pair)]
                    (fn [[x y]] (v/translate (v/scale across x) (v/scale down y))))
                  identity)
        pad (/ 8 zoom)
        corners (mapv point [[(- l pad) (- t pad)] [(+ r pad) (- t pad)]
                             [(+ r pad) (+ b pad)] [(- l pad) (+ b pad)]])
        anchors (cond pair (mapv point (v/box-corners (:box pair)))
                      to-world (mapv point (v/box-corners box))
                      :else corners)
        [x _ :as pivot] (center (or (:box pair) box))
        top [x (- t pad)]
        grips (mapv (fn [i p]
                      (cond-> {:id i :operation (or grip-operation (if pair :stretch :scale)) :point p
                               :opposite (anchors (mod (+ i 2) 4))}
                        (or pair to-world) (assoc :anchor (anchors i))))
                    (range 4) corners)]
    (cond-> {:corners corners :top (point top) :center (point pivot) :zoom zoom
             :handles (conj grips {:id :rotation :operation :rotate :point (point [x (- (second top) (/ 16 zoom))])})}
      pair (assoc :pair pair))))

(defn- shape-side-grips [handles]
  (mapv (fn [[id axis i j]]
          (let [a (handles i) b (handles j)
                midpoint #(curves/interpolate (% a) (% b) 0.5)]
            {:id id :axis-index axis :operation :resize-shape
             :point (midpoint :point) :anchor (midpoint :anchor) :opposite (midpoint :opposite)}))
        [["top" 1 0 1] ["right" 0 1 2] ["bottom" 1 2 3] ["left" 0 3 0]]))

(defn- corner-round-grip [object style zoom [w h] to-world]
  (let [limit (min w h)]
    (when (and (= :rectangle (:shape object)) (pos? (:line-width style)) (>= (* zoom limit) 18))
      (let [radius (min limit (shapes/corner-radius-points object style))
            inset (+ radius (/ 8 zoom))]
        {:id "round-corners" :operation :round-shape :radius radius :limit limit
         :point (to-world [(dec (/ inset w)) (dec (/ inset h))])}))))

(defn- artwork-frame [object zoom & [shape-item style]]
  (when-let [{:keys [axes to-world] :as basis} (curves/ellipse-basis object)]
    (let [[w h] (mapv v/len axes)
          frame (box-frame [(- w) (- h) w h] zoom nil
                           (fn [[x y]] (to-world [(/ x w) (/ y h)]))
                           (when shape-item :resize-shape))]
      (if shape-item
        (let [corner (corner-round-grip object style zoom [w h] to-world)]
          (-> frame
              (assoc :shape {:item shape-item :basis basis})
              (update :handles (fn [handles]
                                 (conj (cond-> (into (pop handles) (shape-side-grips handles)) corner (conj corner))
                                       (peek handles))))))
        frame))))

(defn- caption-frame [document {:keys [pos rotation wrap-width text-anchor]
                               :or {rotation 0 text-anchor "start"} :as caption} zoom]
  (let [layout (typography/layout (drawing/style document caption) (captions/runs caption) caption)]
    (when-let [[[left top] [right bottom]] (typography/placed-bounds layout text-anchor pos)]
      (let [width (or wrap-width (:width layout))
            centred? (= "middle" text-anchor)
            leftward? (= "end" text-anchor)
            extent (- (first pos) (case text-anchor "end" width "middle" (/ width 2) 0))
            left (if wrap-width (min left extent) left)
            right (if wrap-width (max right (+ extent width)) right)
            point (partial typography/caption-point pos rotation)
            origin (if leftward? (- left (/ 8 zoom)) (+ right (/ 8 zoom)))
            grip {:id :wrap :operation :wrap :point (point [origin (/ (+ top bottom) 2)])
                  :rotation rotation :width width :saved-width wrap-width :centred? centred?
                  :axis (v/rotate-degrees [(if leftward? -1 1) 0] (- rotation))}]
        (-> (box-frame [left top right bottom] zoom nil point)
            (assoc :caption? true)
            (update :handles #(conj (pop %) grip (peek %))))))))

(defn selection-frame [document selection zoom]
  (if-let [pair (brackets/selected-pair document selection)]
    (let [marks (keep #(drawing/bracket-annotation document (get-in document %)) (:items pair))
          vertices (for [{[a b] :box} marks
                         corner (v/box-corners (into a b))]
                     (mapv #(v/inner-product % corner) (:axes pair)))
          outline (v/points-box (into (v/box-corners (:box pair)) vertices))]
      (box-frame outline zoom pair))
    (let [ids (m/selection-nodes document selection)
          objects (keep (fn [[kind id]] (when (= :objects kind) id)) selection)
          object (get-in document [:objects (first objects)])
          caption (second (single-caption document selection))]
      (cond
        (> (+ (count ids) (count objects)) 1) (box-frame (selection-bounds document selection) zoom nil)
        (artwork/embedded? object) (or (artwork-frame object zoom) (box-frame (bounds document selection) zoom nil))
        caption (caption-frame document caption zoom)
        (= :shape (:kind object)) (or (artwork-frame object zoom [:objects (first objects)] (drawing/style document object))
                                      (box-frame (bounds document selection) zoom nil))))))

(defn- bracket-factors [{:keys [axes box lip-width]} zoom from to proportional?]
  (let [[l t r b] box
        min-size (/ 6 zoom)
        minimum [(min 1 (/ (+ lip-width min-size) (- r l))) (min 1 (/ min-size (- b t)))]]
    (if proportional?
      (let [factor (max (apply max minimum) (/ (v/inner-product from to) (v/len-squared from)))]
        [factor factor])
      (mapv (fn [axis limit] (max limit (/ (v/inner-product axis to) (v/inner-product axis from)))) axes minimum))))

(defn- shape-factors [{:keys [axes to-local]} zoom pivot anchor delta proportional? axis-index]
  (let [minimum (mapv #(min 1 (/ 3 (* zoom (v/len %)))) axes)
        fixed (to-local pivot)
        from (v/displacement fixed (to-local anchor))
        to (v/displacement fixed (to-local (v/translate anchor delta)))
        ratio #(/ (to %) (from %))]
    (cond
      proportional? (let [world (v/displacement pivot anchor)
                          raw (if (some? axis-index) (ratio axis-index)
                                (+ 1 (/ (v/inner-product world delta) (v/len-squared world))))
                          factor (max (apply max minimum) raw)]
                      [factor factor])
      (some? axis-index) (assoc [1 1] axis-index (max (minimum axis-index) (ratio axis-index)))
      :else (mapv #(max (minimum %) (ratio %)) [0 1]))))

(defn resize-shape [document item factors pivot & [{:keys [allow-overlap?]}]]
  (if (= [1 1] factors) document
    (let [{:keys [to-local to-world]} (curves/ellipse-basis (get-in document item))
          fixed (to-local pivot)
          stretch #(mapv * factors %)
          resized (update-in document item m/transform-object
                             #(to-world (v/transform-with-origin stretch (to-local %) fixed)))]
      (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document resized))
      resized)))

(defn round-shape [document item radius & [{:keys [allow-overlap?]}]]
  (let [shape (get-in document item)
        rounded (update-in document item shapes/with-corner-radius (drawing/style document shape) radius)]
    (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document rounded))
    rounded))

(defn pointer-rotation [pivot from to minimum-radius]
  (let [initial (v/displacement pivot from)
        offset (v/displacement pivot to)]
    (when (and (> (v/len-squared offset) (* minimum-radius minimum-radius))
               (pos? (v/len-squared initial)))
      (v/signed-angle (- (v/angle offset) (v/angle initial))))))

(defn frame-transform [{:keys [center zoom pair caption? shape]} {:keys [operation point opposite anchor axis-index] :as grip}
                      start end {:keys [alt shift]}]
  (let [delta (v/displacement start end)
        to (v/translate point delta)]
    (case operation
      :rotate (when-let [angle (pointer-rotation center point to (/ 2 zoom))]
                (let [step (if shift 45 15)]
                  {:pivot center :operation :rotate :value (if alt angle (* step (js/Math.round (/ angle step))))}))
      :scale (let [pivot (if alt center opposite)
                   axis (v/displacement pivot (if caption? anchor point))
                   raw (+ 1 (/ (v/inner-product axis delta) (v/len-squared axis)))
                   factor (if shift (/ (js/Math.round (* 10 raw)) 10) raw)
                   minimum (/ 4 (* zoom (v/len axis)))]
               {:pivot pivot :operation :scale :value (max minimum factor)})
      :stretch (let [pivot (if alt center opposite)
                     from (v/displacement pivot anchor)]
                 {:pivot pivot :operation :stretch
                  :value (bracket-factors pair zoom from (v/translate from delta) shift)})
      :resize-shape (let [pivot (if alt center opposite)]
                      {:pivot pivot :operation :resize-shape
                       :value (shape-factors (:basis shape) zoom pivot anchor delta shift axis-index)})
      :round-shape (let [{:keys [axes to-local]} (:basis shape)
                         local (v/displacement (to-local point) (to-local to))
                         travel (* 0.5 (reduce + (map * (map v/len axes) local)))
                         radius (+ (:radius grip) travel)]
                     {:operation :round-shape
                      :value (max 0 (min (:limit grip) (if shift (js/Math.round radius) radius)))})
      :wrap (let [{:keys [axis width saved-width centred?]} grip
                  travel (v/inner-product axis delta)
                  resized (+ width (* travel (if centred? 2 1)))]
              {:operation :wrap
               :value (if (< (* zoom (abs travel)) 1)
                        saved-width
                        (max 1 (min captions/max-wrap-width (js/Math.round resized))))}))))

(defn moved-frame [frame {:keys [pivot operation value]} document selection]
  (let [f (if (= operation :rotate) #(v/rotate-degrees % value) #(v/scale % value))
        point #(v/transform-with-origin f % pivot)
        moved (-> frame (update :corners #(mapv point %)) (update :top point)
                  (update :handles #(mapv (fn [handle] (update handle :point point)) %)))
        captions (when (= :scale operation)
                   (keep (fn [[kind id]]
                           (when (and (= :objects kind) (= :text (get-in document [:objects id :kind]))) id))
                         (framed-items document selection)))]
    (if (seq captions)
      (let [[[l t] _ [r b]] (:corners moved)
            [left top right bottom] (drawing/bounds document [] captions)]
        (if (and (<= l left) (<= t top) (<= right r) (<= bottom b))
          moved
          ;; Type can extend outside a scaled frame. Keep the outline clear while the grip is held.
          (let [pad (/ 8 (:zoom frame))
                l (min l (- left pad)) t (min t (- top pad))
                r (max r (+ right pad)) b (max b (+ bottom pad))]
            (assoc moved :corners [[l t] [r t] [r b] [l b]] :outline-only? true))))
      moved)))

(defn- reflect-bonds [before document ids]
  (update document :bonds
          #(into {} (for [[id bond] %]
                      [id (if (set/subset? (set (:nodes bond)) ids)
                            (let [{:keys [side axial-tie?]} (when (and (= 2 (:order bond)) (nil? (:double-side bond)))
                                                           (drawing/automatic-double-placement before (get-in before [:bonds id])))]
                              ;; A perfectly straight backbone has no geometric side to reflect.
                              (cond-> (m/reflect-bond bond) axial-tie? (assoc :double-side (- side))))
                            bond)]))))

(defn complete-molecule-selection? [document atoms]
  (every? #(set/subset? (m/neighbours document %) atoms) atoms))

(defn reflect [document selection axis & [{:keys [allow-overlap?]}]]
  (when-not (seq selection) (throw (ex-info "Select something to reflect" {})))
  (when-not (#{:x :y} axis) (throw (ex-info "Reflection axis must be x or y" {})))
  (let [items (transform-items document selection)
        ids (m/selection-nodes document items)
        _ (when-not (complete-molecule-selection? document ids)
            (throw (ex-info "Select complete structures before reflecting to preserve stereochemistry" {})))
        origin (center (bounds document selection))
        f #(v/transform-with-origin (fn [[x y]] (if (= axis :x) [(- x) y] [x (- y)])) % origin)
        result (transform-artwork document items f nil true)
        alignment (if (= axis :x) {:left :right :right :left} {:above :below :below :above})
        result (reduce (fn [doc id]
                         (update-in doc [:nodes id]
                                    (fn [node]
                                      (cond-> node
                                        (:label-alignment node) (update :label-alignment #(get alignment % %))
                                        (and (= axis :x) (:label-anchor node)) (update :label-anchor #(get {:start :end :end :start} % %))
                                        (and (= axis :x) (contains? node :label-reverse?)) (update :label-reverse? not))))) result ids)
        fitted (mechanism-arrows/refit-transformed-anchors document (reflect-bonds document result ids)
                {:require-clearance? true})]
    (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance document fitted))
    fitted))

(defn- mirror-side [document {:keys [moving atoms] :as side} attachment]
  (let [selection (into #{} (map #(vector :nodes %)) atoms)
        transformed (transform-artwork document selection (mirror-in-bond document side) nil true)
        adjusted (cond-> (reflect-bonds document transformed atoms)
                   (= moving (m/wedged-atom (get-in document [:bonds attachment])))
                   (update-in [:bonds attachment] m/reflect-bond))]
    (mechanism-arrows/refit-transformed-anchors document
      (drawing/reflow-imported-labels document adjusted atoms))))

(defn flip-alkene-side [document side]
  (mirror-side document side nil))

(defn reflect-branch-side [document id side]
  (mirror-side document side id))

(defn- include-linked-conditions [document parts & [stationary]]
  (if-not (seq (:schemes document)) parts
    (reduce (fn [units part]
              (join-overlapping-units units (reaction-geometry/with-conditions document part stationary)))
            [] parts)))

(defn- layout-parts [document parts]
  (let [atoms (mapv #(m/selection-nodes document %) parts)
        moving-atoms (into #{} cat atoms)
        steps (mapcat val (:schemes document))
        following (into {} (keep (fn [step]
                                   (when (:follow-participants? step)
                                     (when-let [id (reactions/participant-arrow document step)]
                                       [id step])))) steps)
        plus-uses (frequencies (mapcat :pluses steps))
        ;; Distribute molecules first, then fit the arrows that depend on them.
        ;; A group carrying all of its own attachments can still move as one unit.
        deferred (into #{} cat
                       (for [[part local] (map vector parts atoms)
                             [kind id :as item] part
                             :when (= kind :objects)
                             :let [step (following id)
                                   attached (if step
                                              (apply set/union (reactions/atom-roles step))
                                              (mapcat #(m/anchor-atoms document %)
                                                      (vals (get-in document [:objects id :anchors]))))]
                             :when (and (some moving-atoms attached) (not (every? local attached)))]
                         (if step
                           (into (reaction-geometry/with-conditions document #{item})
                                 (keep #(when (= 1 (plus-uses %)) [:objects %])) (:pluses step))
                           [item])))
        selected (into #{} cat parts)]
    {:parts (into [] (keep #(not-empty (set/difference % deferred))) parts)
     :followers (set/intersection selected deferred)}))

(defn- translate-parts [document placements]
  (let [placements (remove #(every? zero? (second %)) placements)
        moving (into #{} (mapcat first) placements)
        {base :document :keys [restore]} (mechanism-arrows/defer-anchored-arrows document moving)
        placed (reduce (fn [doc [part offset]] (m/transform-selection doc part #(v/translate % offset)))
                       base placements)
        fitted (abbreviations/follow-linker-attachments document placed (m/selection-nodes document moving))]
    (mechanism-arrows/refit-translated-anchors document (restore fitted))))

(defn- check-mechanism-clearance [before {:keys [document] :as layout} {:keys [allow-overlap?]}]
  (try
    (when-not allow-overlap? (mechanism-arrows/check-arrow-clearance before document))
    layout
    (catch :default error
      ;; Retain the fitted layout so the obstruction can be shown in place.
      (if (= :mechanism-clearance (:feature (ex-data error)))
        (assoc layout :mechanism-error error)
        (throw error)))))

(defn layout-error [layout]
  (or (:overlap-error layout) (:mechanism-error layout) (:hidden-bond-error layout)))

(defn layout-overlap-message [layout]
  (when-let [messages (seq (keep #(get-in layout [% :message]) [:molecule-overlap :artwork-overlap]))]
    (str/join ". " messages)))

(defn- apply-layout [{:keys [document] :as layout}]
  (if-let [error (layout-error layout)] (throw error) document))

(defn- molecule-paint [document base atoms bonds]
  (into {}
        (keep (fn [[item regions]]
                (when-let [paint (drawing/painted-obstacle regions)]
                  [item paint])))
        (concat
         (for [id bonds] [[:bonds id] (drawing/bond-paint-regions document id base)])
         (for [id atoms]
           [[:nodes id] (for [{:keys [pos scale box]} (drawing/label-glyphs document id nil)]
                          {:box (into [] cat (map #(v/translate pos (v/scale % scale)) box))})]))))

(defn- new-placement-contact? [a b visible?]
  (let [before-a (:before a) before-b (:before b)
        ;; Before a copy-drag, the temporary copies sit on their sources.
        ;; Those contacts only exist in the gesture, not in the saved drawing.
        crosses-copy? (not= (:copied? a) (:copied? b))]
    (some (fn [[item-a {:keys [ink]}]]
            (when (visible? item-a)
              (some (fn [item-b]
                      (or crosses-copy?
                          (let [original-a (get @before-a item-a)
                                original-b (get @before-b item-b)]
                            (or (nil? original-a) (nil? original-b)
                                (empty? (drawing/paint-contacts (:ink original-a) {item-b original-b} drawing/ink-overlap?))))))
                    (drawing/paint-contacts ink @(:after b) drawing/ink-overlap?))))
          @(:after a))))

(defn- placement-bounds [document base atoms bonds]
  (drawing/bounds-with-bond-ink document atoms [] bonds base {:crossing-gaps? false}))

(defonce ^:private placement-source-cache (js/WeakMap.))

(defn- placement-source [document]
  (or (.get placement-source-cache document)
      (let [source (mapv (fn [atoms]
                           (let [bonds (delay (m/bonds-in-selection document (map #(vector :nodes %) atoms)))]
                             {:atoms atoms :id (apply min atoms) :bonds bonds
                              :bounds (delay (placement-bounds document nil atoms @bonds))
                              :paint (delay (molecule-paint document nil atoms @bonds))}))
                         (m/components document))]
        (.set placement-source-cache document source)
        source)))

(defn- clear-offset [blocked ray minimum]
  (let [intervals (keep #(v/segment-box-interval [0 0] ray %) blocked)
        first-gap (reduce (fn [position [enter exit]]
                            (if (< position enter) (reduced position) (max position exit)))
                          minimum (sort-by first intervals))]
    (v/scale ray first-gap)))

(defn- within-viewport? [box viewport]
  (every? #(picking/inside-box? viewport %) (v/box-corners box)))

(defn- nearby-offset [document [l t r b :as box] viewport preferred extra-obstacles]
  (let [step (get-in document [:style :bond-length])
        gap (/ step 3)
        occupied (into extra-obstacles cat
                       [(map #(deref (:bounds %)) (placement-source document))
                        (mapcat #(drawing/object-ink-boxes document %)
                                (remove #(m/background-artwork? document %) (keys (:objects document))))])
        ;; In offset space, the copy is too close whenever the offset lies
        ;; inside one of these rectangles. Each ray can skip occupied intervals.
        blocked (mapv (fn [[left top right bottom]]
                        [(- left r gap) (- top b gap) (+ (- right l) gap) (+ (- bottom t) gap)])
                      occupied)
        reach (+ step (reduce max 0 (mapcat #(map abs %) blocked)))
        visible? #(within-viewport? (translated-box box %) viewport)]
    (if (and (visible? preferred) (not-any? #(picking/inside-box? % preferred) blocked))
      preferred
      (let [directions [[0 1] [1 0] [0 -1] [-1 0] [1 1] [-1 1] [1 -1] [-1 -1]]
            offsets (map #(clear-offset blocked (v/scale % reach) (/ gap reach)) directions)]
        (first (sort-by #(vector (if (visible? %) 0 1) (v/len-squared %)) offsets))))))

(defn nearby-insertion [document fragment position viewport]
  (let [center (v/box-center (drawing/bounds fragment))
        box (translated-box (arrangement-bounds fragment (m/all-items fragment)) (v/displacement center position))
        offset (nearby-offset document box viewport [0 0] [])
        placed (translated-box box offset)]
    {:position (v/translate position offset)
     :reveal (when-not (within-viewport? placed viewport) placed)}))

(defn duplicate-nearby
  "Copy into nearby clear space and return a frame for both versions if the copy is outside the viewport."
  [document selection viewport]
  (let [fragment (duplicate-fragment document selection)
        box (arrangement-bounds fragment (m/all-items fragment))
        step (get-in document [:style :bond-length])
        offset (nearby-offset document box viewport [step step] [box])
        copied (translated-box box offset)
        [drawing items] (m/append-document document fragment offset)
        reveal (when-not (within-viewport? copied viewport)
                 (v/points-box (into (v/box-corners box) (v/box-corners copied))))]
    [drawing items reveal]))

(defn- placement-molecules [before after copied-items]
  (let [old (:nodes before) placed (:nodes after)
        original-bonds (:bonds before) proposed-bonds (:bonds after)
        same-style? (and (= (:style before) (:style after)) (= (:aromatic before) (:aromatic after)))
        displacement (fn [id] (v/displacement (:pos (old id)) (:pos (placed id))))]
    (mapv (fn [{:keys [id atoms bonds bounds paint]}]
            (let [offset (displacement id)
                  translated? (every? #(< (v/distance-squared offset (displacement %)) 1e-12) atoms)
                  moved? (or (not translated?) (> (v/len-squared offset) 1e-12))
                  unchanged? (and same-style? (not moved?) (every? #(= (old %) (placed %)) atoms)
                                  (or (identical? original-bonds proposed-bonds)
                                      (every? #(= (original-bonds %) (proposed-bonds %)) @bonds)))]
              ;; In this check the ink is measured before any crossing gaps are cut.
              ;; Other components can move without changing these stationary outlines.
              {:id id :atoms atoms :offset (when translated? offset) :moved? moved?
               :copied? (contains? copied-items [:nodes id])
               :bounds (if unchanged? bounds (delay (placement-bounds after before atoms @bonds)))
               :before paint :after (if unchanged? paint (delay (molecule-paint after before atoms @bonds)))}))
          (placement-source before))))

(defn- new-molecule-overlaps [molecules]
  (let [contacts (mapcat identity
                       (for [a molecules :when (:moved? a)
                             b molecules :when (if (:moved? b) (< (:id a) (:id b)) (not= (:id a) (:id b)))
                             ;; A common translation preserves the existing contacts.
                             :when (or (nil? (:offset a)) (nil? (:offset b))
                                       (> (v/distance-squared (:offset a) (:offset b)) 1e-12))
                             :when (v/boxes-intersect? @(:bounds a) @(:bounds b))
                             :when (new-placement-contact? a b (constantly true))]
                         [a b]))]
    (when (seq contacts)
      {:moved (into #{} (comp (filter :moved?) (map :atoms)) contacts)
       :molecules (into #{} (map :atoms) contacts)})))

(defn- artwork-paint [document id]
  (when-let [paint (drawing/painted-obstacle (drawing/object-ink-regions document id))]
    {[:objects id] paint}))

(defn- placement-artwork [before after copied-items]
  (vec (for [[id object] (:objects after)
             :when (and (m/layerable-artwork? object) (not (m/background-artwork? after id)))]
         {:id id :moved? (not= object (get-in before [:objects id]))
          :caption? (#{:text :math-formula} (:kind object))
          :copied? (contains? copied-items [:objects id])
          :bounds (delay (drawing/bounds after [] [id]))
          :before (delay (artwork-paint before id))
          :after (delay (artwork-paint after id))})))

(defn- new-artwork-overlaps [after molecules artwork]
  (let [contacts (for [graphic artwork, molecule molecules
                       :when (or (:moved? graphic) (:moved? molecule))
                       :when (v/boxes-intersect? @(:bounds graphic) @(:bounds molecule))
                       :when (new-placement-contact? molecule graphic #(drawing/object-above? after (:id graphic) %))]
                   [molecule graphic])]
    (when (seq contacts)
      {:molecules (into #{} (map (comp :atoms first)) contacts)
       :moved (into #{} (comp (map first) (filter :moved?) (map :atoms)) contacts)
       :objects (into #{} (map (comp :id second)) contacts)
       :moved-objects (into #{} (comp (map second) (filter :moved?) (map :id)) contacts)})))

(defn- new-caption-overlaps [artwork]
  (let [contacts (mapcat identity
                         (for [a artwork :when (:moved? a)
                               b artwork
                               :when (and (or (:caption? a) (:caption? b))
                                          (if (:moved? b) (< (:id a) (:id b)) (not= (:id a) (:id b)))
                                          (v/boxes-intersect? @(:bounds a) @(:bounds b))
                                          (new-placement-contact? a b (constantly true)))]
                           [a b]))]
    (when (seq contacts)
      {:objects (into #{} (map :id) contacts)
       :moved-objects (into #{} (comp (filter :moved?) (map :id)) contacts)})))

(defn- check-placement-clearance [before {:keys [document] :as layout} {:keys [copied-items check-captions?] :as options}
                                 molecule-message artwork-message]
  (let [nodes-moved? (not (identical? (:nodes before) (:nodes document)))
        objects-changed? (not (identical? (:objects before) (:objects document)))
        molecules (when (or nodes-moved? objects-changed?) (placement-molecules before document copied-items))
        overlap (when nodes-moved? (new-molecule-overlaps molecules))
        captions? (and check-captions? objects-changed?)
        artwork (when (or (seq molecules) captions?) (placement-artwork before document copied-items))
        molecule-artwork (when (seq molecules) (new-artwork-overlaps document molecules artwork))
        captions (when captions? (new-caption-overlaps artwork))
        contacts (when (or molecule-artwork captions)
                   (assoc (merge-with into molecule-artwork captions)
                          :message (str/join ". " (cond-> [] molecule-artwork (conj artwork-message)
                                                       captions (conj "The layout would overlap a caption or formula")))))
        result (cond-> layout
                 overlap (assoc :molecule-overlap (assoc overlap :message molecule-message))
                 contacts (assoc :artwork-overlap contacts))]
    (if-let [message (when-not (:allow-overlap? options) (layout-overlap-message result))]
      (assoc result :overlap-error
             (ex-info message {:feature (if overlap :molecule-overlap :artwork-overlap)
                               :molecules (into (:molecules overlap #{}) (:molecules contacts))
                               :artwork (:objects contacts)}))
      result)))

(defn- check-layout-clearance [before layout options molecule-message artwork-message]
  (check-placement-clearance before (check-mechanism-clearance before layout options)
                             (assoc options :check-captions? true) molecule-message artwork-message))

(defn- check-transformed-bond-clearance [before {:keys [document] :as layout} {:keys [allow-overlap?]}]
  (if (identical? (:nodes before) (:nodes document))
    layout
    (let [changed (keep (fn [[id node]] (when-not (identical? node (get-in before [:nodes id])) id))
                        (:nodes document))
          labels (drawing/newly-covered-bond-labels before document (incident-bonds before changed))]
      (if (seq labels)
        (cond-> (assoc layout :covered-labels labels)
          (not allow-overlap?) (assoc :hidden-bond-error
                                      (ex-info "Atom labels would cover a bond" {:feature :hidden-bond-labels :nodes labels})))
        layout))))

(defn translation-placement [document motion options]
  (if (and (not (or (:mechanism-error motion) (:hidden-bond-error motion)))
           (not (identical? (:nodes document) (:nodes (:document motion)))))
    (let [subject (if (:copied-items options) "The copy" "The move")]
      (check-placement-clearance document motion options
                                 (str subject " would overlap another molecule")
                                 (str subject " would put a molecule under foreground artwork")))
    motion))

(defn translate-placement [document selection offset options]
  (apply-layout (translation-placement document (translation document selection offset options) options)))

(defn- check-transform-placement [document layout options]
  (let [layout (check-transformed-bond-clearance document layout options)]
    (if (:hidden-bond-error layout)
      layout
      (check-placement-clearance document layout (assoc options :check-captions? true)
                                 "The transform would overlap another molecule"
                                 "The transform would put a molecule under foreground artwork"))))

(defn pivot-transform-layout [document selection {:keys [operation value pivot]} options]
  (let [transform (case operation :rotate rotate :scale scale)
        proposal (transform document selection value pivot options)]
    (check-transform-placement document {:document proposal} options)))

(defn pivot-transform [document selection transform options]
  (apply-layout (pivot-transform-layout document selection transform options)))

(defn transform-layout [document selection options]
  (check-transform-placement document (transformed-selection document selection options) options))

(defn transform [document selection options]
  (apply-layout (transform-layout document selection options)))

(def bond-axis-modes #{:horizontal :vertical :angle})
(def ^:private bond-reference-modes #{:parallel :length})

(defn bond-alignment [document bond mode reference & [options]]
  (let [{:keys [midpoint angle axis length] :as source} (bond-frame document bond)
        target (when (bond-reference-modes mode) (bond-frame document reference))
        components (m/components document)
        selected (complete-bond-artwork document bond components)
        stationary (when target (complete-bond-artwork document reference components))]
    (when-not source (throw (ex-info "Choose a bond with a visible length" {})))
    (when (and (bond-reference-modes mode) (or (nil? target) (some selected stationary)))
      (throw (ex-info "Choose a bond in stationary artwork outside the moving molecule" {})))
    (when (and (= :angle mode) (not (js/Number.isFinite reference)))
      (throw (ex-info "Enter an angle in degrees." {})))
    (let [direction (case mode :horizontal 0 :vertical 90 :parallel (:angle target)
                               :angle (v/signed-angle reference) :length angle)
          ;; A bond axis is undirected. Rotate by the nearer of two angles 180° apart.
          turn (/ (v/signed-angle (* 2 (- direction angle))) 2)
          factor (if (= :length mode) (/ (:length target) length) 1)
          reach (-> axis (v/rotate-degrees turn) (v/scale (* factor 0.8)))
          aligned (cond
                    (> (abs (- factor 1)) 1e-9)
                    (scale document selected factor midpoint {:stationary stationary :allow-overlap? true})
                    (> (abs turn) 1e-9) (rotate-artwork document selected turn midpoint stationary)
                    :else document)
          layout (cond-> {:document aligned :selection selected :reference-bond (:ends target)
                          :guide {:ends [(v/displacement reach midpoint) (v/translate midpoint reach)]}}
                   (= :length mode) (assoc :lengths [length (:length target)]))
          layout (check-transformed-bond-clearance document layout options)]
      (if (:hidden-bond-error layout)
        layout
        (check-layout-clearance document layout options
                                "The alignment would overlap another molecule"
                                "The alignment would put a molecule under foreground artwork")))))

(defn align-bond [document bond mode reference & [options]]
  (apply-layout (bond-alignment document bond mode reference options)))

(defn atom-alignment [document atom axis reference & [options]]
  (let [source [:nodes atom]
        anchor [:nodes reference]
        from (get-in document (conj source :pos))
        to (get-in document (conj anchor :pos))
        moving (first (units document #{source}))
        stationary (first (units document #{anchor}))
        index (case axis :x 0 :y 1)]
    (when (or (nil? from) (nil? to) (some moving stationary))
      (throw (ex-info "Choose an atom in stationary artwork outside the moving molecule" {})))
    (let [[moving] (include-linked-conditions document [moving] stationary)
          coordinate (nth to index)
          offset (assoc [0 0] index (- coordinate (nth from index)))
          moved (translate-parts document [[moving offset]])
          aligned (reaction-geometry/follow-participants document moved (into moving stationary))]
      (when (some #(not= (get-in document %) (get-in aligned %)) stationary)
        (throw (ex-info "Choose an atom in artwork that stays fixed during alignment" {})))
      (check-layout-clearance document
        {:document aligned :selection moving :reference-atom reference
         :guide {:ends [(assoc from index coordinate) to]}}
        options "The alignment would overlap another molecule" "The alignment would put a molecule under foreground artwork"))))

(defn align-atom [document atom axis reference & [options]]
  (apply-layout (atom-alignment document atom axis reference options)))

(defn alignment-reference-available? [document selection]
  (let [moving (into #{} cat (units document selection))]
    (and (seq moving)
         (some #(not-any? moving %) (drawing-units document)))))

(defn alignment [document selection mode reference & [options]]
  (let [anchor (first (units document reference))
        {:keys [parts followers]} (layout-parts document (include-linked-conditions document (units document selection) anchor))
        moving (into #{} cat parts)
        _ (if reference
            (when (or (empty? parts) (empty? anchor) (some moving anchor))
              (throw (ex-info "Choose a stationary fragment or object outside the moving selection" {})))
            (when (< (count parts) 2) (throw (ex-info "Select at least two fragments or drawing objects to align" {}))))
        boxes (mapv #(arrangement-bounds document %) parts)
        axis (if (#{:left :center :right} mode) 0 1)
        frame (if anchor (arrangement-bounds document anchor)
                  (mapv (fn [i] (apply (if (< i 2) min max) (map #(nth % i) boxes))) (range 4)))
        target (anchor-coordinate frame mode)
        placements (map (fn [part box]
                          [part (assoc [0 0] axis (- target (anchor-coordinate box mode)))]) parts boxes)
        result (reaction-geometry/follow-participants document (translate-parts document placements) (into moving anchor))]
    (when (some #(not= (get-in document %) (get-in result %)) anchor)
      (throw (ex-info "Choose artwork that stays fixed while the selection moves" {})))
    (check-layout-clearance document
      (cond-> {:document result :selection (into moving followers)}
        anchor (assoc :reference-box frame :guide (alignment-guide axis target (arrangement-bounds result moving document) frame)))
      options "The alignment would overlap another molecule" "The alignment would put a molecule under foreground artwork")))

(defn align [document selection mode & [reference options]]
  (apply-layout (alignment document selection mode reference options)))

(defn- spacing-parts [document selection]
  (layout-parts document (include-linked-conditions document (units document selection))))

(def spacing-anchors #{:start :center :end})

(defn spacing-available? [document selection]
  (boolean (next (:parts (spacing-parts document selection)))))

(defn distribution [document selection axis gap & [anchor options]]
  (when-not (or (nil? gap) (and (js/Number.isFinite gap) (not (neg? gap))))
    (throw (ex-info "Enter a nonnegative gap in points" {})))
  (when-not (or (nil? anchor) (spacing-anchors anchor))
    (throw (ex-info "Choose the start, centre or end of the selection to keep fixed" {})))
  (let [index (if (= axis :x) 0 1)
        edge (+ index 2)
        {:keys [parts followers]} (spacing-parts document selection)
        parts (->> parts
                   (map (fn [part] [part (arrangement-bounds document part)]))
                   (sort-by (fn [[part box]] [(nth box index) (apply min (map second part))])))
        boxes (mapv second parts)
        _ (when (< (count boxes) 2) (throw (ex-info "Select at least two fragments or drawing objects to space" {})))
        size #(- (nth % edge) (nth % index))
        start (nth (first boxes) index)
        end (apply max (map #(nth % edge) boxes))
        total-size (reduce + (map size boxes))
        intervals (dec (count boxes))
        room (/ (- end start total-size) intervals)
        gap (or gap (if (neg? room) (* 0.5 (get-in document [:style :bond-length])) room))
        span (+ total-size (* gap intervals))
        origin (case anchor :end (- end span) :center (+ (* 0.5 start) (* 0.5 end) (* -0.5 span)) start)
        _ (when-not (and (js/Number.isFinite origin) (js/Number.isFinite (+ origin span)))
            (throw (ex-info "The gap exceeds the drawing’s coordinate range" {})))
        starts (reductions (fn [cursor box] (+ cursor (size box) gap)) origin boxes)
        placements (map (fn [[part box] cursor]
                          [part (assoc [0 0] index (- cursor (nth box index)))]) parts starts)
        moved (translate-parts document placements)
        selected (into #{} (mapcat first) parts)
        result (reaction-geometry/reflow-participants document moved selected)
        arranged (:document result)
        boxes (mapv #(arrangement-bounds arranged (first %) document) parts)
        guides (gap-guides boxes index (* 0.5 (get-in document [:style :bond-length])))]
    (check-layout-clearance document
      (assoc result :selection (into selected followers) :gap gap :axis axis :guides guides)
      options "Spacing would overlap another molecule" "Spacing would put a molecule under foreground artwork")))

(defn distribute [document selection axis & [gap anchor options]]
  (apply-layout (distribution document selection axis gap anchor options)))
