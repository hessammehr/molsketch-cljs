(ns molsketch-cljs.selection
  (:require [clojure.set :as set]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.pick-bounds :as pick-bounds]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.stroke :as stroke]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.util :as v]))

(defn inside-box? [[left top right bottom] [x y]]
  (and (<= left x right) (<= top y bottom)))

(defn retain-items [selection items]
  (reduce disj selection (remove items selection)))

(defn ring-items [document atoms]
  (when (seq atoms)
    (groups/member-selection (:groups document) (m/molecular-items document (set atoms)))))

(defn add-members [document selection items]
  (let [groups (:groups document)
        selected (groups/roots groups selection)
        members (groups/member-selection groups (into items (groups/selected-members selected)))]
    (m/expand-selection document (into members selected))))

(defn chemical-type
  "The element or normalised bond style used by chemical matching."
  [kind item]
  (when item
    (case kind
      :nodes (let [element (:elem item :C)]
               (when (and (atoms/element-set element) (atoms/simple-label? item)
                          (not-any? item [:abbreviation :attachment-point :mol-alias]))
                 element))
      :bonds (let [{:keys [order display display2 query-order] :or {order 1 display :solid}} item
                   display (cond (m/reversed-wedge? item) (m/opposite-wedge-end display)
                                 (= :dative-end display) :dative
                                 :else display)]
               [order display query-order
                (when (< 1 order 3) (or display2 (if (= :dash display) :dash :solid)))])
      nil)))

(defn chemical-matches
  "Select atoms of the same element or bonds of the same order and type. A scope limits the candidates."
  [document [kind :as target] & [scope]]
  (when-let [type (chemical-type kind (get-in document target))]
    (let [ids (if (nil? scope)
                (keys (get document kind))
                (let [items (m/expand-selection document scope)]
                  (case kind
                    :nodes (m/selection-nodes document items)
                    :bonds (m/bonds-in-selection document items))))
          matches (into #{} (keep (fn [id] (when (= type (chemical-type kind (get-in document [kind id]))) [kind id]))) ids)]
      (groups/member-selection (:groups document) matches))))

(defn- outline [vertices]
  {:box (v/points-box vertices) :edges (v/polygon-edges vertices)})

(def ^:private boundary-slop 1e-8)

(defn- bound-segments [edges padding]
  (mapv (fn [edge] [edge (v/segment-box edge padding)]) edges))

(defn- on-edge? [a b point]
  (< (if (= a b) (v/distance a point) (v/distance-line-section a b point)) boundary-slop))

(defn- inside-edges? [prepared point]
  (reduce (fn [inside? [[a b :as edge] box]]
            (cond
              (and (inside-box? box point) (on-edge? a b point)) (reduced true)
              (v/ray-crosses-edge? edge point) (not inside?)
              :else inside?))
          false prepared))

(defn inside-polygon? [polygon point]
  (when (>= (count polygon) 3)
    (inside-edges? (bound-segments (v/polygon-edges polygon) boundary-slop) point)))

(defonce ^:private bond-hit-cache (js/WeakMap.))
(defonce ^:private overlapping-bonds-cache (js/WeakMap.))
(defonce ^:private bond-pick-bounds (js/WeakMap.))

(defn- bond-outlines [document crossing-gaps?]
  (let [cache (if crossing-gaps? bond-hit-cache overlapping-bonds-cache)]
    (or (.get cache document)
        (let [bands (m/paint-bands document)
              depth (fn [[id _]]
                      (into [(get bands [:bonds id] js/Infinity)]
                            (drawing/bond-depth id (get-in document [:bonds id]))))
              artwork (drawing/bond-artwork document crossing-gaps?)
              outlines (vec (for [[id shape] (reverse (sort-by depth artwork))
                                  primitive (drawing/bond-primitives shape)
                                  ;; Bridge the dashes for pointing. Use complete strokes for
                                  ;; the menu, where the user can choose the bond under a crossing.
                                  [paint vertices] (crossings/ink primitive false)
                                  :when (and paint (not= "none" paint) (seq vertices))]
                              (assoc (outline vertices) :id id)))]
          (.set cache document outlines)
          outlines))))

(defn- distance-to-outline [edges point]
  (if (v/inside-polygon? edges point)
    0
    (reduce (fn [nearest [a b]]
              (min nearest (if (= a b) (v/distance a point) (v/distance-line-section a b point))))
            js/Infinity edges)))

(defn- outline-distance [{[left top right bottom] :box :keys [edges]} [x y :as point] limit]
  (when (and (< (- left limit) x (+ right limit)) (< (- top limit) y (+ bottom limit)))
    (distance-to-outline edges point)))

(defn- outline-contact [point distance {:keys [edges]}]
  (if (zero? distance) point
    (apply min-key #(v/distance-squared point %) (map #(v/closest-point-on-edge point %) edges))))

(defn- nearby-bond-outlines [document point radius crossing-gaps?]
  (let [outlines (bond-outlines document crossing-gaps?)
        bounds (or (.get bond-pick-bounds outlines)
                   (let [bounds (pick-bounds/index :box outlines)]
                     (.set bond-pick-bounds outlines bounds)
                     bounds))]
    (pick-bounds/nearby bounds point radius)))

(defn bond-hit
  "Return [distance bond ink-point] for the nearest accepted stroke."
  [document point radius & [accept?]]
  (reduce (fn [[nearest _ :as best] {:keys [id] :as outline}]
            (let [distance (outline-distance outline point nearest)]
              (if (and distance (< distance nearest))
                (let [ink (outline-contact point distance outline)]
                  (if (or (nil? accept?) (accept? id ink))
                    (let [hit [distance id ink]] (if (zero? distance) (reduced hit) hit))
                    best))
                best)))
          [radius nil nil] (nearby-bond-outlines document point radius true)))

(defn bond-at [document point radius]
  (second (bond-hit document point radius)))

(defonce ^:private bond-brush-cache (js/WeakMap.))

(defn- bond-brush-outlines [document]
  (or (.get bond-brush-cache document)
      (let [outlines
            (into []
                  (keep (fn [{:keys [id edges]}]
                          (let [[from to] (map #(get-in document [:nodes % :pos])
                                               (m/ends (get-in document [:bonds id])))
                                direction (v/displacement from to)
                                length (v/len direction)]
                            (when (> length boundary-slop)
                              (let [axis (v/scale direction (/ 1 length))
                                    position #(crossings/projection from axis %)
                                    trim (/ length 6)
                                    middle (some-> (mapv first edges)
                                                   (crossings/clip-half-plane #(- (position %) trim))
                                                   (crossings/clip-half-plane #(- length trim (position %))))]
                                (when middle (assoc (outline middle) :id id)))))))
                  (bond-outlines document true))]
        (.set bond-brush-cache document outlines)
        outlines)))

(defn bond-hits
  "Return nearby [distance id] pairs. With crossing-gaps?, respect the gaps in lower bonds."
  ([document point radius] (bond-hits document point radius false))
  ([document point radius crossing-gaps?]
   (->> (nearby-bond-outlines document point radius crossing-gaps?)
        (reduce (fn [nearest {:keys [id] :as outline}]
                  (let [limit (get nearest id radius)
                        distance (outline-distance outline point limit)]
                    (if (and distance (< distance limit)) (assoc nearest id distance) nearest)))
                {})
        (map (fn [[id distance]] [distance id]))
        sort)))

(defonce ^:private object-box-cache (js/WeakMap.))

(defn object-box [document id]
  (let [boxes (or (.get object-box-cache document)
                  (let [boxes (js/Map.)]
                    (.set object-box-cache document boxes)
                    boxes))]
    (or (.get boxes id)
        (let [box (drawing/bounds document [] [id])]
          (.set boxes id box)
          box))))

(defn painted-artwork-outline [object]
  (let [outline (drawing/painted-artwork-outline object)]
    (when (:box outline) outline)))

(def box-corners v/box-corners)

(defn- painted-ink [regions]
  (let [polygons (vec regions)]
    (when (seq polygons)
      {:polygons polygons
       :box (v/points-box (mapcat (fn [{[l t r b] :box}] [[l t] [r b]]) polygons))})))

(defonce ^:private area-targets-cache (js/WeakMap.))

(defn- area-targets [document]
  (or (.get area-targets-cache document)
      (let [labels (into {} (for [id (keys (:nodes document))
                                  :let [{:keys [runs box]} (drawing/label-layout document id)]
                                  :when (seq runs)]
                              [id (apply into box)]))
            shapes (delay (drawing/bond-artwork document))
            ;; A label can clip both ends out of the painted bond. Cache
            ;; these shapes and defer their contours until a lasso reaches one.
            bonds (into [] (for [[id {:keys [nodes]}] (:bonds document)
                                 :when (some labels nodes)
                                 :let [shape (get @shapes id)
                                       box (drawing/bond-ink-box shape)]
                                 :when box]
                             {:id id :nodes nodes :box box :ink (delay (painted-ink (drawing/bond-shape-regions shape)))}))
            targets {:labels labels :bonds bonds}]
        (.set area-targets-cache document targets)
        targets)))

(defn- enclosed-items [document point-inside? label-inside? bond-inside? object-inside?]
  (let [{:keys [labels bonds]} (area-targets document)
        atoms (into #{} (keep (fn [[id {:keys [pos]}]]
                                (when (or (point-inside? pos) (some-> (labels id) label-inside?)) id))) (:nodes document))]
    (into (into #{} (map #(vector :nodes %)) atoms)
          (concat (for [{:keys [id nodes] :as bond} bonds
                        :when (and (not-every? atoms nodes) (bond-inside? bond))]
                    [:bonds id])
                  (for [[id object] (:objects document)
                        :when (and (not (:bracket-members object)) (object-inside? id object))]
                    [:objects id])))))

(defn rectangle [document [x1 y1] [x2 y2]]
  (let [box [(min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)]
        inside? (partial inside-box? box)
        box-inside? #(every? inside? (box-corners %))]
    (enclosed-items document inside? box-inside? (comp box-inside? :box)
      (fn [id object]
        (box-inside? (or (:box (painted-artwork-outline object)) (object-box document id)))))))

(defn subtract-items [document selected enclosed]
  ;; Explicitly selected bonds carry both endpoints into copies and transforms.
  ;; Remove any that would otherwise bring an excluded atom back into the selection.
  (loop [excluded (m/expand-selection document enclosed)]
    (let [incident (into #{} (filter (fn [[kind id]]
                                       (and (= :bonds kind)
                                            (some #(excluded [:nodes %]) (get-in document [:bonds id :nodes])))))
                         selected)
          removed (into excluded (m/expand-selection document incident))]
      (if (= excluded removed)
        (set/difference selected removed)
        (recur removed)))))

(defn invert-items [document selection]
  (let [selected (set (m/expand-selection document selection))
        protected (into selected (map #(vector :nodes %)) (m/selection-nodes document selected))
        all (m/all-items document)
        definitions (into {} (keep (fn [{:keys [title]}]
                                     (when title [title (m/expand-selection document #{title})])))
                          (:alternative-definitions document))]
    (loop [remaining (subtract-items document all protected)]
      ;; A definition heading can select its alternatives. Keep it out of a
      ;; partial selection if it would bring protected artwork back in.
      (if-let [headings (seq (keep (fn [[title members]]
                                    (when (and (remaining title) (not (every? remaining members))) title))
                                  definitions))]
        (recur (subtract-items document remaining (set headings)))
        remaining))))

(defonce ^:private object-picking-cache (js/WeakMap.))

(defn- sampled-path [points]
  (when (seq points)
    {:points points :box (v/points-box points)
     :segments (bound-segments (partition 2 1 points) 0)}))

(defn- object-picking [document]
  ;; Pointer and lasso hit tests reuse the sampled ink of each immutable drawing.
  (or (.get object-picking-cache document)
      (let [paths (into {} (for [[id object] (:objects document)
                                 :let [kind (:kind object)
                                       style (drawing/style document object)
                                       outlines (case kind
                                                  :bracket (let [{:keys [polyline curves]} (brackets/geometry object)]
                                                             [(or polyline (curves/samples curves))])
                                                  (:svg-artwork :raster-artwork :math-formula)
                                                  (let [corners (shapes/corners object)] [(conj corners (first corners))])
                                                  nil)]
                                 :when (or outlines (#{:arrow :shape :text} kind))
                                 :let [labels (when (= :bracket kind)
                                                (keep :box [(drawing/bracket-label document id object style)
                                                            (drawing/bracket-annotation document object)]))]]
                             (let [paths (into [] (keep sampled-path) outlines)
                                   ink (case kind
                                         :arrow (delay (painted-ink (drawing/arrow-paint-regions document object)))
                                         :shape (delay (painted-ink (drawing/shape-paint-regions document object)))
                                         :text (delay (painted-ink (map #(assoc (outline %) :contours [%])
                                                                         (drawing/caption-line-corners document object))))
                                         nil)]
                               [id {:paths paths :ink ink
                                    :caption-ink (when (= :text kind)
                                                   (delay (painted-ink (map outline (drawing/caption-ink-corners document object)))))
                                    :label-boxes (mapv (fn [[a b]] (into a b)) labels)}])))]
        (.set object-picking-cache document paths)
        paths)))

(defn box-distance [[left top right bottom] [x y]]
  (v/len [(max 0 (- left x) (- x right)) (max 0 (- top y) (- y bottom))]))

(defn- painted-distance [ink point limit]
  (let [{:keys [box polygons]} @ink]
    (when (and box (< (box-distance box point) limit))
      (reduce (fn [nearest polygon]
                (if-let [distance (outline-distance polygon point nearest)]
                  (if (zero? distance) (reduced 0) (min nearest distance))
                  nearest))
              limit polygons))))

(defn- path-distance [paths point limit half-width filled?]
  (let [distance (reduce min js/Infinity
                         (for [{:keys [box points segments]} paths
                               :when (< (box-distance box point) (+ limit half-width))]
                           (if (and filled? (inside-polygon? points point)) 0
                             (reduce min js/Infinity (map (fn [[[a b] _]] (v/distance-line-section a b point)) segments)))))]
    (max 0 (- distance half-width))))

(defn- object-distance [document point limit [id object]]
  (case (:kind object)
    :plus (box-distance (object-box document id) point)
    :raster-artwork (if-let [ink (raster-ink/painted-outline object)]
                      (outline-distance ink point limit)
                      (path-distance (get-in (object-picking document) [id :paths]) point limit 0 true))
    (:svg-artwork :math-formula)
    (path-distance (get-in (object-picking document) [id :paths]) point limit 0 true)
    :bracket (let [{:keys [paths label-boxes]} (get (object-picking document) id)
                   width (:line-width (drawing/style document object))
                   stroke (path-distance paths point limit (/ width 2) false)]
               (reduce min stroke (map #(box-distance % point) label-boxes)))
    (:arrow :shape :text) (painted-distance (get-in (object-picking document) [id :ink]) point limit)
    nil))

(defonce ^:private front-objects-cache (js/WeakMap.))

(defn- front-objects [document]
  (or (.get front-objects-cache document)
      (let [objects (:objects document)
            entries (into [] (map #(vector % (objects %))) (reverse (drawing/object-paint-order document)))]
        (.set front-objects-cache document entries)
        entries)))

(defn- nearest-object [document point radius include? distance-at]
  (reduce (fn [[nearest _ :as best] [id object :as entry]]
            (let [distance (when (and (not (:bracket-members object)) (or (nil? include?) (include? object)))
                             (distance-at document point nearest entry))]
              (cond
                (= 0 distance) (reduced [0 id])
                (and distance (< distance nearest)) [distance id]
                :else best)))
          [radius nil] (front-objects document)))

(defn object-hit [document point radius & [include?]]
  (nearest-object document point radius include? object-distance))

(defn- object-ink-distance [document point limit [id {:keys [kind] :as object} :as entry]]
  (let [distance (object-distance document point limit entry)]
    (cond
      (and (= :text kind) distance (< distance limit))
      (painted-distance (get-in (object-picking document) [id :caption-ink]) point limit)

      (and (#{:svg-artwork :math-formula} kind)
           (or (< distance limit) (svg-artwork/overflow-visible? object)))
      (if-let [coverage (drawing/painted-artwork-outline object)]
        (when (:box coverage) (outline-distance coverage point limit))
        distance)

      :else distance)))

(defn object-ink-hit [document point radius & [include?]]
  (nearest-object document point radius include? object-ink-distance))

(defn covering-object [document point item & [include?]]
  (let [[distance id] (object-ink-hit document point 1e-8 include?)]
    (when (and id (zero? distance) (drawing/object-above? document id item)) [:objects id])))

(defn selected-object-ink-at [document point selection]
  (let [[distance id] (nearest-object document point 1e-8 nil
                        (fn [document point limit [id :as entry]]
                          (when (selection [:objects id])
                            (object-ink-distance document point limit entry))))]
    (when (zero? distance) [:objects id])))

(defn object-hits [document point radius & [include?]]
  (sort-by first (for [[id object :as entry] (front-objects document)
                       :when (or (nil? include?) (include? object))
                       :let [distance (object-distance document point radius entry)]
                       :when (and distance (< distance radius))]
                   [distance id])))

(defn- polygon-intervals [from to {:keys [box edges]}]
  (when-let [[enter exit] (v/segment-box-interval from to box)]
    (let [axis (v/displacement from to)
          length-squared (v/len-squared axis)
          edge-cut (fn [[a b]]
                     (let [a (v/displacement from a) b (v/displacement from b)
                           da (crossings/cross axis a) db (crossings/cross axis b)
                           parameter #(/ (v/inner-product axis %) length-squared)]
                       (cond
                         (and (zero? da) (zero? db)) [(parameter a) (parameter b)]
                         (<= (min da db) 0 (max da db))
                         [(parameter (curves/interpolate a b (/ da (- da db))))])))
          cuts (if (pos? length-squared)
                 (sort (into #{enter exit} (comp (mapcat edge-cut) (filter #(<= enter % exit))) edges))
                 [enter exit])
          boundary (bound-segments edges boundary-slop)]
      ;; Between edge cuts the pointer stays on the same side of the outline.
      (for [[a b] (partition 2 1 cuts)
            :when (inside-edges? boundary (curves/interpolate from to (* 0.5 (+ a b))))]
        [a b]))))

(defn- path-sweep-outlines [{:keys [points]} attrs]
  (map outline (stroke/paint-polygons {:points (vec (dedupe points)) :attrs attrs})))

(defonce ^:private sweep-artwork-cache (js/WeakMap.))

(defn- object-sweep-outlines [document id {:keys [kind] :as object} {:keys [paths label-boxes ink]}]
  (let [style (drawing/style document object)
        frame #(outline (or (:points (first paths)) (v/box-corners (object-box document id))))]
    (case kind
      (:arrow :shape :text) (:polygons @ink)
      :bracket (let [stroke {:stroke (:color style) :stroke-width (:line-width style)}]
                 (concat (map (comp outline v/box-corners) label-boxes)
                         (mapcat #(path-sweep-outlines % stroke) paths)))
      (:svg-artwork :math-formula :raster-artwork) (if-let [painted (drawing/painted-artwork-outline object)]
                                                    (when (:box painted) [painted])
                                                    [(frame)])
      :plus [(frame)]
      nil)))

(defn- sweep-artwork [document]
  (let [revision (raster-ink/revision)
        cached (.get sweep-artwork-cache document)]
    (if (= revision (:revision cached))
      (:artwork cached)
      (let [layout (object-picking document)
            artwork (vec (for [[id object] (front-objects document)
                               :when (not (:bracket-members object))
                               outline (object-sweep-outlines document id object (get layout id))]
                           [id outline]))]
        (.set sweep-artwork-cache document {:revision revision :artwork artwork})
        artwork))))

(defn- first-exposed-contact
  [document from to]
  (let [slop (/ boundary-slop (max 1 (v/distance from to)))
        covers (delay (sort-by (comp first second)
                               (for [[id polygon] (sweep-artwork document)
                                     interval (polygon-intervals from to polygon)]
                                 [id interval])))]
    (fn [item interval]
      (when-let [[enter exit] interval]
        (loop [remaining (seq @covers) exposed enter]
          (if-let [[id [a b]] (first remaining)]
            (cond
              (> a (+ exposed slop)) exposed
              (or (< b exposed) (not (drawing/object-above? document id item))) (recur (next remaining) exposed)
              (>= (+ b slop) exit) nil
              :else (recur (next remaining) b))
            exposed))))))

(defn sweep-visibility
  "Return a predicate for whether any part of an item's contact interval is exposed."
  [document from to]
  (let [contact (first-exposed-contact document from to)]
    (fn [item interval] (some? (contact item interval)))))

(defn swept-bond-contacts
  "Find the first exposed point on each bond touched by a straight pointer segment."
  [document from to]
  (let [contact (first-exposed-contact document from to)
        entries (reduce (fn [entries {:keys [id] :as outline}]
                          (if-let [t (some #(contact [:bonds id] %) (polygon-intervals from to outline))]
                            (assoc entries id (min t (get entries id js/Infinity)))
                            entries))
                        {} (bond-brush-outlines document))]
    (update-vals entries #(curves/interpolate from to %))))

(defn alternative-at [document point radius]
  (second (reduce (fn [[nearest _ :as best] definition]
                    (let [distance (reduce min js/Infinity
                                           (map (fn [[a b]] (v/distance-line-section a b point))
                                                (drawing/alternative-frame-edges document definition)))]
                      (if (< distance nearest) [distance (:title definition)] best)))
                  [radius nil] (:alternative-definitions document))))

(defn- path-inside? [inside? nearby-edges {:keys [points box segments]}]
  (and (inside? (first points))
       (let [nearby (nearby-edges box)]
         ;; If no lasso edge intersects the box, every point in it is on the same side of the lasso.
         (or (empty? nearby)
             (and (every? inside? (rest points))
                  ;; A concave cut can pass between sampled curve points.
                  (not-any? (fn [[segment box]]
                              (some (fn [[edge bounds]]
                                      (and (v/boxes-intersect? box bounds)
                                           (crossings/crossing-point [segment edge]))) nearby))
                            segments))))))

(defn- lasso-edge [[[[x1 y1 :as from] [x2 y2 :as to]] [left top right bottom] :as entry] first-row]
  #js {:from from :to to :x x1 :y y1 :dx (- x2 x1) :dy (- y2 y1)
       :left left :top top :right right :bottom bottom :low (min y1 y2) :high (max y1 y2)
       :entry entry :firstRow first-row})

(defn- inside-lasso-band? [^js edges [x y :as point]]
  (loop [i 0 inside? false]
    (if (< i (.-length edges))
      (let [^js edge (aget edges i)]
        (if (and (<= (.-left edge) x (.-right edge)) (<= (.-top edge) y (.-bottom edge))
                 (on-edge? (.-from edge) (.-to edge) point))
          true
          (let [crosses? (and (<= (.-low edge) y) (< y (.-high edge))
                              (< x (+ (.-x edge) (* (/ (- y (.-y edge)) (.-dy edge)) (.-dx edge)))))]
            (recur (inc i) (if crosses? (not inside?) inside?)))))
      inside?)))

(defn- lasso-queries [prepared [left top right bottom]]
  ;; Each pointer move tests many points against the same edges. Index their
  ;; numeric coordinates by height, including the tolerance for boundary hits.
  (let [height (- bottom top)
        bands (if (pos? height) (int (js/Math.sqrt (count prepared))) 1)
        band (if (= bands 1)
               (constantly 0)
               #(max 0 (min (dec bands) (js/Math.floor (* bands (/ (- % top) height))))))
        index (into-array (repeatedly bands array))]
    (doseq [[_ [_ low _ high] :as entry] prepared
            :let [first-row (band low)
                  edge (lasso-edge entry first-row)]
            row (range first-row (inc (band high)))]
      (.push (aget index row) edge))
    {:inside? (fn [[x y :as point]]
                (and (<= left x right) (<= top y bottom)
                     (inside-lasso-band? (aget index (band y)) point)))
     :nearby-edges (fn [[l t r b]]
                     (let [start (band t)]
                       (into [] (mapcat (fn [row]
                                         (keep (fn [^js edge]
                                                 ;; An edge occupying several bands is visited once.
                                                 (when (and (or (= row start) (= row (.-firstRow edge)))
                                                            (<= l (.-right edge)) (<= (.-left edge) r)
                                                            (<= t (.-bottom edge)) (<= (.-top edge) b))
                                                   (.-entry edge)))
                                               (array-seq (aget index row)))))
                             (range start (inc (band b))))))}))

(defn- painted-outline-inside? [{:keys [box contours]} covered? bounds inside? nearby-edges]
  (and (every? #(inside-box? bounds %) (box-corners box))
       (if (seq (nearby-edges box))
         (covered? contours)
         (inside? (ffirst contours)))))

(defn- painted-ink-inside? [{:keys [box polygons]} covered? bounds inside? nearby-edges]
  (and box (every? #(inside-box? bounds %) (box-corners box))
       (let [nearby (nearby-edges box)]
         (if (empty? nearby)
           (inside? (ffirst (:contours (first polygons))))
           ;; Stroke pieces can overlap with opposite winding. Test each solid on its own.
           (every? (fn [{:keys [box contours]}]
                     (and (inside? (ffirst contours))
                          (or (not-any? #(v/boxes-intersect? box (second %)) nearby)
                              (covered? contours))))
                   polygons)))))

(defn lasso [document polygon]
  (if (< (count polygon) 3) #{}
    (let [prepared (bound-segments (v/polygon-edges polygon) boundary-slop)
          bounds (v/points-box polygon)
          {:keys [inside? nearby-edges]} (lasso-queries prepared bounds)
          covered? (polygon/lasso-coverage polygon)
          layout (object-picking document)]
      (enclosed-items document inside?
                      (fn [box]
                        (painted-outline-inside? {:box box :contours [(box-corners box)]} covered? bounds inside? nearby-edges))
                      (fn [{:keys [box ink]}]
                        (and (every? #(inside-box? bounds %) (box-corners box))
                             (painted-ink-inside? @ink covered? bounds inside? nearby-edges)))
                      (fn [id object]
                        (let [{:keys [ink paths]} (layout id)
                              outline (painted-artwork-outline object)]
                          (cond
                            ink (painted-ink-inside? @ink covered? bounds inside? nearby-edges)
                            outline (painted-outline-inside? outline covered? bounds inside? nearby-edges)
                            (and (not= :bracket (:kind object)) (seq paths))
                            (every? #(path-inside? inside? nearby-edges %) paths)
                            :else (every? inside? (box-corners (object-box document id))))))))))
