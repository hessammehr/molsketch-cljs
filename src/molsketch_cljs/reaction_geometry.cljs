(ns molsketch-cljs.reaction-geometry
  "Place reaction arrows and update linked artwork during edits."
  (:require [clojure.set :as set]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atom-mapping :as mapping]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn participant [document item]
  (when-let [atom (first (m/selection-nodes document [item]))]
    (m/component document atom)))

(defonce ^:private participant-box-cache (js/WeakMap.))

(defn participant-boxes [document]
  ;; A finished toolkit load can change CIP labels on the same snapshot.
  (let [toolkit (rdkit/loaded)
        cached (.get participant-box-cache document)]
    (if (and cached (identical? toolkit (:toolkit cached)))
      (:boxes cached)
      (let [boxes (into {} (map (fn [atoms] [atoms (drawing/bounds document atoms [])]))
                         (m/components document))]
        (.set participant-box-cache document {:toolkit toolkit :boxes boxes})
        boxes))))

(defn with-participant-boxes [document boxes participants]
  ;; Group bounds describe the reaction lane. Contact tests still use the
  ;; individual components so the space between disconnected fragments is open.
  (reduce (fn [boxes atoms]
            (let [ids (set atoms)]
              (if (or (empty? ids) (contains? boxes ids) (not-every? (:nodes document) ids))
                boxes
                (assoc boxes ids (drawing/bounds document ids [])))))
          boxes participants))

(defn step-participant-boxes [document step boxes]
  (with-participant-boxes document boxes (mapcat #(get step %) m/reaction-molecule-roles)))

(defn- padded-box [[l t r b] margin]
  (v/segment-box [[l t] [r b]] margin))

(defn participant-beyond [boxes unit endpoint opposite & [visible? reach]]
  (let [reach (or reach (* 1.5 unit))
        probe (v/translate endpoint (v/normalize (v/displacement opposite endpoint) reach))
        margin (* 0.15 unit)
        [[nearest atoms entry] [second-distance]]
        (sort-by first
                 (keep (fn [[atoms box]]
                         (when-let [[entry] (v/segment-box-interval endpoint probe (padded-box box margin))]
                           [(* reach entry) atoms entry]))
                       boxes))]
    (when (and atoms (or (nil? second-distance) (> (- second-distance nearest) (* 0.3 unit)))
               (or (nil? visible?)
                   (let [contact (or (first (v/segment-box-interval endpoint probe (boxes atoms))) entry)]
                     (visible? atoms (curves/interpolate endpoint probe contact)))))
      atoms)))

(defn participants-across-gap [boxes unit from to visible?]
  ;; Give a longer shaft a wider reach only when its two outward rays agree.
  (let [reach (min (* 3 unit) (/ (v/distance from to) 2))
        pick (fn [end opposite]
               (participant-beyond boxes unit end opposite #(visible? %1 end %2) reach))]
    (when (> reach (* 1.5 unit))
      (when-let [tail (pick from to)]
        (when-let [head (pick to from)]
          (when (not= tail head) [tail head]))))))

(defn- endpoint-component? [source product atoms]
  (or (set/subset? atoms source) (set/subset? atoms product)))

(defn- obstructed? [boxes source product from to margin]
  (some (fn [[atoms box]]
          (and (not (endpoint-component? source product atoms))
               (v/segment-intersects-box? from to (padded-box box margin))))
        boxes))

(defn- shaft-length [axis [from to]]
  (v/inner-product axis (v/displacement from to)))

(defn- shaft-clearance [document arrow]
  (let [{:keys [margin line-width bold-width head-length]} (arrows/head-style (drawing/style document arrow))
        unit (get-in document [:style :bond-length])
        width (if (= :bold (:line-type arrow)) bold-width line-width)
        heads (count (remove #{:none} [(arrows/head-shape arrow) (arrows/tail-shape arrow)]))
        heads (if (= :equilibrium (:arrow-type arrow)) (min 1 heads) heads)]
    {:end-gap (+ margin width)
     :minimum-length (min unit (+ (* heads head-length) (max (* 3 width) (* 0.22 unit))))}))

(defn- fit-ends [document arrow axis clip]
  (let [unit (get-in document [:style :bond-length])
        gap (* 0.5 unit)]
    (when-let [preferred (clip gap)]
      (let [preferred-length (shaft-length axis preferred)]
        (if (>= preferred-length unit)
          preferred
          (let [{:keys [end-gap minimum-length]} (shaft-clearance document arrow)]
            (when-let [tight (clip (min gap end-gap))]
              (let [available (shaft-length axis tight)]
                (when (>= available minimum-length)
                  (if (<= available unit) tight
                    (let [fraction (/ (- available unit) (- available preferred-length))]
                      (mapv #(curves/interpolate %1 %2 fraction) tight preferred))))))))))))

(defn- curved-path? [arrow]
  (some arrow [:arc :control :control2 :beziers]))

(defn- fit-arrow [arrow [from to :as ends]]
  (if (curved-path? arrow) (m/fit-arrow-ends arrow ends) (assoc arrow :from from :to to)))

(defn- stationary-molecule-boxes [boxes carried-atoms]
  (if (seq carried-atoms)
    (remove (fn [[atoms _]] (every? carried-atoms atoms)) boxes)
    boxes))

(defn- arrow-obstructed? [document boxes source product {:keys [from to] :as arrow} & [carried-atoms]]
  (let [margin (* 0.25 (get-in document [:style :bond-length]))
        boxes (stationary-molecule-boxes boxes carried-atoms)]
    (if (curved-path? arrow)
      (let [style (drawing/style document arrow)
            segments (into [] (mapcat #(partition 2 1 (curves/samples %)))
                           (arrows/painted-paths arrow style))]
        (some (fn [[atoms box]]
                (let [box (padded-box box (if (endpoint-component? source product atoms) 0 margin))]
                  (some (fn [[a b]] (v/segment-intersects-box? a b box)) segments)))
              boxes))
      (obstructed? boxes source product from to margin))))

(defn- check-arrow-fit [document boxes source product arrow
                        {:keys [carried-objects carried-atoms stationary-arrows molecule-obstructed? obstacle-boxes]}]
  (cond
    (nil? arrow) {:arrow nil :error (if (and source product) "Leave more space between the molecules"
                                       "Leave more space between the molecule and the free arrow tip")}
    (if molecule-obstructed? (molecule-obstructed? arrow)
      (arrow-obstructed? document (or obstacle-boxes boxes) source product arrow carried-atoms))
    {:arrow nil :error (if (curved-path? arrow) "The curved arrow would cross a molecule"
                           "Another molecule is between the arrow ends")}
    :else
    (let [paint (lazy-seq (drawing/arrow-paint-regions document arrow))
          artwork (into (drawing/paint-contacts paint stationary-arrows)
                        (set/difference (drawing/foreground-artwork-contact document paint) carried-objects))]
      (if (seq artwork)
        {:arrow nil :error "The arrow would cross foreground artwork" :artwork artwork}
        {:arrow arrow :error nil}))))

(defn arrow-between
  ([document boxes source product arrow]
   (arrow-between document boxes source product arrow [(:from arrow) (:to arrow)]))
  ([document boxes source product arrow [from to]]
   (arrow-between document boxes source product arrow [from to] nil))
  ([document boxes source product arrow [from to] clearance]
   (let [axis (v/normalize (v/displacement from to) 1)
         source-box (boxes source) product-box (boxes product)
         clip (fn [gap]
                (let [start (or (when source-box (second (v/segment-box-interval from to (padded-box source-box gap)))) 0)
                      end (or (when product-box (first (v/segment-box-interval from to (padded-box product-box gap)))) 1)]
                  [(curves/interpolate from to start) (curves/interpolate from to end)]))
         updated (some->> (fit-ends document arrow axis clip) (fit-arrow arrow))]
     (check-arrow-fit document boxes source product updated clearance))))

(defn participant-endpoints [boxes arrow molecules]
  (mapv (fn [atoms end] (if-let [box (boxes atoms)] (v/box-center box) (arrow end)))
        molecules [:from :to]))

(defn- reagent-components [document atoms]
  (loop [remaining atoms components []]
    (if-let [id (first remaining)]
      (let [component (m/component document id)]
        (when (and (get-in document [:nodes id]) (set/subset? component remaining))
          (recur (set/difference remaining component) (conj components component))))
      components)))

(defn- condition-items [document uses {:keys [atoms object]}]
  (let [items (cond
                (seq (reagent-components document (set atoms)))
                (m/molecular-items document (set atoms))

                (reactions/condition-object? (get-in document [:objects object]))
                #{[:objects object]})]
    (when (every? #(or (= :bonds (first %)) (= 1 (uses %))) items)
      items)))

(defn- condition-row-plans [document steps arrow-ids excluded]
  (when (seq arrow-ids)
    (let [moving (filter #(and (seq (:arrows %)) (every? arrow-ids (:arrows %))) steps)
          uses (frequencies (mapcat reactions/step-item-claims steps))]
      (for [step moving
            role m/reaction-condition-roles
            :let [entries (remove #(some excluded %) (keep (partial condition-items document uses) (get step role)))
                  allowed (into #{} cat entries)
                  items (into #{} cat (filter #(set/subset? (m/expand-selection document %) allowed) entries))]
            :when (seq items)]
        {:arrows (:arrows step) :items items}))))

(defn- condition-rows [document arrow-ids excluded]
  (map :items (condition-row-plans document (mapcat val (:schemes document)) arrow-ids excluded)))

(defn with-conditions [document selection & [excluded]]
  (let [arrows (into #{} (keep (fn [[kind id]]
                                (when (and (= :objects kind) (= :arrow (get-in document [kind id :kind]))) id))) selection)]
    (into selection cat (condition-rows document arrows (or excluded #{})))))

(defn- condition-object-ids [rows]
  (into #{} (comp cat (keep (fn [[kind id]] (when (= kind :objects) id)))) rows))

(defn carried-condition-objects [document arrow]
  (condition-object-ids (condition-rows document #{arrow} #{})))

(defn- molecule-ink [document atoms bonds]
  (into (into [] (keep (fn [atom]
                         (let [{:keys [runs box]} (drawing/label-layout document atom)]
                           (when (seq runs) {:box (into (first box) (second box))})))) atoms)
        (mapcat #(drawing/bond-paint-regions document %)) bonds))

(defn bend-clearance [document id]
  (when (reactions/linked-step document id)
    (let [original (get-in document [:objects id])
          arrows (dissoc (drawing/arrow-obstacles document) id)
          molecules (mapv (fn [atoms]
                            (let [bonds (m/bonds-in-selection document (map #(vector :nodes %) atoms))]
                              [atoms (drawing/bounds-with-bond-ink document atoms [] bonds document)
                               (delay (molecule-ink document atoms bonds))]))
                          (m/components document))
          moving (with-conditions document #{[:objects id]})
          moving-atoms (m/selection-nodes document moving)
          carried? (fn [[kind item]]
                     (case kind
                       :molecule (every? moving-atoms item)
                       :objects (contains? moving [kind item])
                       :stationary-arrow (contains? moving [:objects item])))
          contacts (fn [arrow]
                     (let [paint (vec (drawing/arrow-paint-regions document arrow))
                           artwork (drawing/foreground-artwork-contact document paint)]
                       (into (into (into #{} (map #(vector :objects %)) artwork)
                                   (map #(vector :stationary-arrow %)) (drawing/paint-contacts paint arrows))
                             (keep (fn [[atoms box ink]]
                                     (when (and (some #(v/boxes-intersect? (:box %) box) paint)
                                                (some (fn [part] (some #(drawing/ink-contact? part %) @ink)) paint))
                                       [:molecule atoms])))
                             molecules)))
          existing (contacts original)]
      (fn [updated follow?]
        (when (not= original updated)
          (let [added (set/difference (contacts updated) existing)]
            (not-empty (if follow? (into #{} (remove carried?) added) added))))))))

(defn- arrow-frame [document {:keys [from to] :as arrow}]
  (let [chord (v/displacement from to)
        length (v/len chord)]
    (when (> length 1e-8)
      (let [axis (v/scale chord (/ 1 length))
            normal (arrows/normal axis)
            above-side (reactions/above-side axis)
            local (fn [p] (let [offset (v/displacement from p)]
                            [(v/inner-product axis offset) (v/inner-product normal offset)]))
            style (drawing/style document arrow)
            heights (map second (arrows/bounds-points (m/transform-object arrow local) style))
            width (if (= :bold (:line-type arrow)) (:bold-width style) (:line-width style))]
        {:origin from :length length :axis axis :normal normal :above-side above-side
         :extent [(- (reduce min 0 heights) (/ width 2)) (+ (reduce max 0 heights) (/ width 2))]}))))

(defn- row-clearance [{:keys [normal extent]} half-size side]
  (+ (if (neg? side) (- (first extent)) (second extent))
     (v/inner-product (mapv abs normal) half-size)))

(defn- box-radius [[l t r b] axis]
  (v/inner-product [(/ (- r l) 2) (/ (- b t) 2)] (mapv abs axis)))

(defn- edge-on-axis [origin axis box gap interval-end]
  (let [box (padded-box box gap)
        center (v/inner-product axis (v/displacement origin (v/box-center box)))
        radius (box-radius box axis)
        start (v/translate origin (v/scale axis (- center radius)))
        end (v/translate origin (v/scale axis (+ center radius)))]
    (when-let [interval (v/segment-box-interval start end box)]
      (curves/interpolate start end (interval-end interval)))))

(defn- projected-box [{:keys [origin axis normal]} box]
  (let [offset (v/displacement origin (v/box-center box))
        along (v/inner-product axis offset)
        width (box-radius box axis)
        height (v/inner-product normal offset)
        side (if (neg? height) -1 1)
        radius (box-radius box normal)]
    {:along [(- along width) (+ along width)] :side side
     :inside (- (abs height) radius) :outside (+ (abs height) radius)}))

(defn- shaft-edge [{[low high] :extent} side]
  (if (neg? side) (- low) high))

(defn- shaft-slices [arrow {:keys [origin axis normal]}]
  (when (curved-path? arrow)
    (->> (curves/samples (arrows/path arrow))
         (map (fn [point]
                (let [delta (v/displacement origin point)]
                  [(v/inner-product axis delta) (v/inner-product normal delta)])))
         (partition 2 1)
         vec)))

(defn- shaft-offset [slices along height]
  (if (seq slices)
    (let [offsets (for [[[a h] [b k]] slices
                        :when (and (not= a b) (<= (min a b) along (max a b)))]
                    (- height (+ h (* (- k h) (/ (- along a) (- b a))))))]
      (when (seq offsets) (apply min-key abs offsets)))
    height))

(defn selected-reaction-step [document selection]
  (let [selection (m/expand-selection document selection)
        ids (m/selection-nodes document selection)
        object-ids (sort (keep (fn [[kind id]] (when (= :objects kind) id)) selection))
        arrows (filterv #(reactions/step-arrow? document %) object-ids)
        {:keys [from to arrow-type] :as arrow} (get-in document [:objects (first arrows)])
        {:keys [normal length above-side] :as frame} (when arrow (arrow-frame document arrow))]
    (when-not (and (= 1 (count arrows)) (reactions/participant-arrow-types (or arrow-type :normal)) frame)
      (throw (ex-info "Select one reaction arrow with its participants" {})))
    (let [[tail-role head-role] (reactions/endpoint-roles arrow)
          chord (v/displacement from to)
          length2 (v/len-squared chord)
          slices (shaft-slices arrow frame)
          along #(/ (v/inner-product chord (v/displacement from %)) length2)
          side (fn [point]
                 (let [height (v/inner-product normal (v/displacement from point))
                       offset (or (shaft-offset slices (* length (along point)) height) height)]
                   (if (pos? (* above-side offset)) :above :below)))
          molecules (for [component (m/components document) :when (some ids component)
                          :let [atoms (vec (sort component))
                                center (v/scale (reduce v/translate [0 0] (map #(get-in document [:nodes % :pos]) atoms))
                                                (/ 1 (count atoms)))]]
                      [atoms center])
          step (reduce (fn [step [atoms center]]
                         (let [fraction (along center)]
                           (cond
                             (<= fraction 0) (update step tail-role conj atoms)
                             (>= fraction 1) (update step head-role conj atoms)
                             :else (update step (side center) conj {:atoms atoms}))))
                       {:reactants [] :products [] :arrows arrows :above [] :below [] :pluses []}
                       (sort-by (comp along second) molecules))]
      (when-not (and (seq (:reactants step)) (seq (:products step)))
        (throw (ex-info "Select a molecule past each end of the reaction arrow" {})))
      (reduce (fn [step id]
                (let [{:keys [pos] :as object} (get-in document [:objects id])]
                  (cond (reactions/plus-sign? object) (update step :pluses conj id)
                        (and pos (<= 0 (along pos) 1))
                        (update step (side (v/box-center (drawing/bounds document [] [id]))) conj {:object id})
                        :else step)))
              step (remove (set arrows) object-ids)))))

(defn- overlap-along? [{[a b] :along} {[c d] :along}]
  (< (max a c) (min b d)))

(defn- condition-gap [style] (* 0.3 (:bond-length style)))

(defn- tight-condition-gap [style]
  (min (condition-gap style) (max (:line-width style) (:margin style))))

(defn- condition-obstacles [document excluded & [moving-atoms]]
  (let [molecules (for [[atoms box] (participant-boxes document)
                        :when (not (and moving-atoms (every? moving-atoms atoms)))]
                    {:box box :atoms atoms})
        objects (for [[id {:keys [kind] :as object}] (:objects document) :when (not (excluded id))]
                  (case kind
                    (:text :plus) [{:box (drawing/bounds document [] [id])}]
                    :arrow (drawing/arrow-paint-regions document object)
                    (:shape :svg-artwork :raster-artwork :math-formula)
                    (when-not (m/background-artwork? document id)
                      (drawing/object-ink-regions document id))
                    nil))]
    (concat molecules (mapcat identity objects))))

(defn- open-condition-row [minimum obstacles]
  ;; Each obstacle forbids an interval of possible caption centres.
  (reduce (fn [position [near far]]
            (if (< near position far) far position))
          minimum (sort-by first obstacles)))

(defn- caption-box [style caption position]
  (v/points-box (or (typography/caption-corners style caption (:runs caption [{:text (:text caption)}]) position)
                    (typography/caption-corners style caption [{:text "Ag"}] position))))

(defn- box-offset-range [bounds [l t r b] center direction]
  ;; Expand the obstacle by the caption footprint, then clip its actual lane.
  (let [expanded (mapv - bounds [r b l t])
        height (v/inner-product direction (v/displacement center (v/box-center expanded)))
        radius (box-radius expanded direction)
        near (- height radius)
        span (* 2 radius)
        from (v/translate center (v/scale direction near))
        to (v/translate from (v/scale direction span))]
    (when-let [interval (v/segment-box-interval from to expanded)]
      (mapv #(+ near (* span %)) interval))))

(defn- condition-offset [{:keys [origin axis normal] :as frame} side regions box center gap]
  (let [outward (v/scale normal side)
        height (v/inner-product outward (v/displacement origin center))
        across-radius (box-radius box outward)
        footprint (v/offset-box (padded-box box gap) (v/invert (v/box-center box)))
        paint-gap (box-radius footprint axis)
        obstacles (for [{bounds :box :keys [contours]} regions
                        :let [offset (v/displacement center (v/box-center bounds))]
                        :when (< (abs (v/inner-product axis offset)) (+ paint-gap (box-radius bounds axis)))
                        interval (if contours
                                   (polygon/offset-ranges-along contours footprint center outward)
                                   (when-let [hit (box-offset-range bounds footprint center outward)] [hit]))]
                    (mapv + [height height] interval))
        minimum (max height (+ (shaft-edge frame side) gap across-radius))
        distance (open-condition-row minimum obstacles)]
    (v/scale outward (- distance height))))

(defn- condition-row [document arrow-id role excluded moving-atoms]
  (let [{:keys [origin length axis above-side] :as frame} (arrow-frame document (get-in document [:objects arrow-id]))
        centre (v/translate origin (v/scale axis (/ length 2)))]
    {:frame frame :centre centre :side (if (= :above role) above-side (- above-side))
     :obstacles (condition-obstacles document (conj excluded arrow-id) moving-atoms)}))

(defn- condition-artwork [document objects atoms]
  (into (m/molecular-items document (set atoms)) (map #(vector :objects %)) objects))

(defn- row-at-shaft [document arrow {:keys [frame] :as row} contact]
  (-> row
      (assoc :frame (assoc frame :origin contact :extent [0 0]))
      (update :obstacles #(concat (drawing/arrow-paint-regions document arrow) %))))

(defn- local-condition-centre [document arrow-id row box style contact]
  (let [arrow (get-in document [:objects arrow-id])]
    (when (and contact (curved-path? arrow))
      (let [{:keys [frame side obstacles]} (row-at-shaft document arrow row contact)
            outward (condition-offset frame side obstacles box contact (condition-gap style))]
        ;; Switch to the standard row if an obstacle would send a local drop far from the shaft.
        (when (<= (v/len outward) (+ (box-radius box (:normal frame)) (:bond-length style)))
          (v/translate contact outward))))))

(defn- place-condition-artwork [document arrow-id role objects atoms contact]
  (let [{:keys [frame side centre obstacles] :as row} (condition-row document arrow-id role (set objects) atoms)
        box (drawing/bounds document atoms objects)
        style (:style document)
        position (or (local-condition-centre document arrow-id row box style contact)
                     (v/translate centre (condition-offset frame side obstacles box centre (condition-gap style))))
        offset (v/displacement (v/box-center box) position)
        items (condition-artwork document objects atoms)]
    (m/transform-selection document items #(v/translate % offset))))

(defn- avoid-added-overlap [before after gap]
  (let [offset (fn [{:keys [frame side obstacles box]} gap]
                 (condition-offset frame side obstacles box (v/box-center box) gap))]
    ;; Leave authored gaps and existing deliberate overlaps alone.
    (when (> (v/len (offset after 0)) (+ 1e-8 (v/len (offset before 0))))
      (offset after gap))))

(defn- nearby-condition-offset [before {:keys [frame side obstacles box]} gap unit outward]
  (let [{:keys [origin length axis]} frame
        centre (v/box-center box)
        along #(v/inner-product axis (v/displacement origin %))
        old (along (v/box-center (:box before)))
        low (max 0 (- old unit))
        high (min length (+ old unit))]
    ;; Keep the centre over the shaft and near the original position.
    (if (<= low high)
      (let [clamp #(max low (min high %))
            preferred (along centre)
            lanes (distinct (concat [(clamp preferred) (clamp old) (clamp (/ length 2)) high]
                                    (range low high (/ gap 2))))
            offset (fn [lane]
                     (let [sideways (v/scale axis (- lane preferred))]
                       (v/translate sideways
                                    (condition-offset frame side obstacles box (v/translate centre sideways) gap))))]
        (reduce (partial min-key v/len-squared) outward (map offset lanes)))
      outward)))

(defn- caption-shaft-gap [{:keys [frame side box]} offset]
  (- (:inside (projected-box frame (v/offset-box box offset))) (shaft-edge frame side)))

(defn- compact-caption-offset [before after style outward]
  (let [unit (:bond-length style)
        gap (condition-gap style)
        nearby (nearby-condition-offset before after gap unit outward)]
    (if (>= (caption-shaft-gap after nearby) unit)
      (let [compact (nearby-condition-offset before after (tight-condition-gap style) unit nearby)]
        (if (< (caption-shaft-gap after compact) unit) compact nearby))
      nearby)))

(defn- wrapped-condition [before after style caption position max-gap]
  (let [{:keys [frame side obstacles]} after
        width (js/Math.floor (:length frame))]
    (when (and (captions/wrap-width? width)
               (not (or (:wrap-width caption) (:wrap-breaks caption) (re-find #"[\r\n]" (:text caption "")))))
      (let [runs (captions/runs caption)
            temperatures (captions/temperature-ranges (captions/text runs))
            ;; The native drawing recomputes line breaks from the saved width.
            options (for [width (distinct (map #(max 1 (js/Math.floor (* width %))) [1 0.9 0.8 0.7 0.6]))
                          :let [wrapped (assoc (captions/with-wrap-width caption width) :auto-wrap? true)
                                {:keys [line-starts line-widths]} (typography/layout style runs wrapped)
                                start (second line-starts)]
                          :when (and (= 2 (count line-starts))
                                     (not-any? (fn [[from to]] (< from start to)) temperatures))]
                      [(apply max (vals line-widths)) line-starts wrapped])
            balanced (sort-by first (map first (partition-by second options)))]
        (some (fn [[_ _ wrapped]]
                (let [placed (position wrapped)
                      box (caption-box style placed (:pos placed))
                      outward (condition-offset frame side obstacles box (v/box-center box) (condition-gap style))
                      after (assoc after :box box)
                      offset (compact-caption-offset before after style outward)]
                  (when (< (caption-shaft-gap after offset) max-gap)
                    (update placed :pos v/translate offset))))
              balanced)))))

(defn- close-condition [row style caption position outward]
  (let [unit (:bond-length style)
        gap (caption-shaft-gap row outward)
        nearby (if (< gap unit) outward (compact-caption-offset row row style outward))]
    (or (when (< (caption-shaft-gap row nearby) unit)
          (update (position caption) :pos v/translate nearby))
        (when (> gap (* 2 unit))
          (wrapped-condition row row style caption position (min (* 2 unit) (- gap unit)))))))

(defn- molecular-ink-regions [document atoms]
  (let [bonds (m/bonds-in-selection document (map #(vector :nodes %) atoms))
        queries (drawing/bond-query-layouts document)
        descriptors (drawing/cip-label-layouts document)]
    (concat (map #(hash-map :box (drawing/bounds document [%] [])) atoms)
            (mapcat #(drawing/bond-paint-regions document %) bonds)
            (for [id bonds layout [(get queries id) (get descriptors [:bonds id])]
                  :let [[lo hi] (:box layout)] :when (and lo hi)]
              {:box (into lo hi)}))))

(defn- molecular-contacts [document boxes {:keys [margin bold-width]}]
  (let [molecules (for [[atoms box] boxes]
                    [atoms (padded-box box (+ margin bold-width))
                     (delay (mapv (fn [region]
                                    (if (:edges region) region (update region :box padded-box margin)))
                                  (molecular-ink-regions document atoms)))])]
    (fn [paint]
      (into #{} (for [[atoms box regions] molecules
                      :when (some #(v/boxes-intersect? (:box %) box) paint)
                      region @regions
                      :when (some #(drawing/ink-contact? % region) paint)]
                  [atoms region])))))

(defn- lane-ink-edges [document frame participants]
  (when (and frame (every? seq participants))
    (let [edge (fn [atoms endpoint extreme]
                 (let [positions (keep (fn [{:keys [box]}]
                                         (let [{:keys [along inside side]} (projected-box frame box)]
                                           (when (<= inside (shaft-edge frame side))
                                             (endpoint along))))
                                       (molecular-ink-regions document atoms))]
                   (when (seq positions) (reduce extreme positions))))
          [left right :as edges] (mapv edge participants [second first] [max min])]
      (when (and left right) edges))))

(defn- detailed-condition-row [document row unit]
  ;; Empty corners of a molecule's bounds can provide room for a caption.
  ;; Keep the full footprint for coloured and delocalised rings.
  (let [area (padded-box (:box row) (* 3 unit))
        ring-atoms (into #{} cat (concat (keys (:ring-fills document)) (map :atoms (m/current-aromatic document))))]
    (update row :obstacles
            (fn [obstacles]
              (mapcat (fn [{:keys [atoms box] :as obstacle}]
                        (if (and (seq atoms) (v/boxes-intersect? area box) (not-any? ring-atoms atoms))
                          (molecular-ink-regions document atoms)
                          [obstacle]))
                      obstacles)))))

(defn place-condition [document arrow-id role caption moving-id & [contact]]
  (let [caption (captions/release-auto-wrap caption)
        {:keys [frame side centre obstacles] :as row} (condition-row document arrow-id role #{moving-id} nil)
        style (drawing/style document caption)
        box (caption-box style caption [0 0])]
    (if-let [local (local-condition-centre document arrow-id row box style contact)]
      (assoc caption :pos (v/displacement (v/box-center box) local))
      (let [unit (:bond-length style)
            position #(assoc % :pos (v/displacement (v/box-center (caption-box style % [0 0])) centre))
            after (assoc row :box (v/offset-box box (v/displacement (v/box-center box) centre)))
            outward (condition-offset frame side obstacles box centre (condition-gap style))
            gap (caption-shaft-gap after outward)]
        (or (when (> gap unit)
              (or (close-condition after style caption position outward)
                  (when (> gap (* 2 unit))
                    (let [detailed (detailed-condition-row document after unit)
                          offset (condition-offset frame side (:obstacles detailed) box centre (condition-gap style))]
                      (close-condition detailed style caption position offset)))))
            (assoc caption :pos (v/displacement (v/box-center box) (v/translate centre outward))))))))

(defn- local-curve-row [document arrow role {:keys [frame box] :as row} unit]
  (let [{chord-side :side :keys [inside]} (projected-box frame box)]
    ;; Captions inside the curve's full extent already belong to a local row.
    (when (and role (curved-path? arrow) (< inside (shaft-edge frame chord-side)))
      (let [{:keys [origin axis normal above-side slices]} frame
            center (v/box-center box)
            delta (v/displacement origin center)
            side (if (= role :above) above-side (- above-side))
            radius (box-radius box normal)
            samples (if slices @slices (shaft-slices arrow frame))
            outward (shaft-offset samples (v/inner-product axis delta) (v/inner-product normal delta))]
        (when (and outward (> (* side outward) radius)
                   (or (not= side chord-side) (< (* side outward) (+ radius unit))))
          (let [contact (v/translate center (v/scale normal (- outward)))]
            (row-at-shaft document arrow (assoc row :side side) contact)))))))

(defn- local-condition-offset [original-row {:keys [frame side obstacles box] :as row} style outward]
  (let [chord (:frame original-row)
        fits? (fn [offset]
                (let [{chord-side :side :keys [inside outside]} (projected-box chord (v/offset-box box offset))]
                  ;; The inside of a deep curve can fit a caption farther from its centreline.
                  (or (< (caption-shaft-gap row offset) (:bond-length style))
                      (and (= chord-side (:side original-row)) (<= 0 inside outside (shaft-edge chord chord-side))))))]
    (if (fits? outward)
      outward
      (let [tight (condition-offset frame side obstacles box (v/box-center box) (tight-condition-gap style))]
        (when (fits? tight) tight)))))

(defn refit-caption [document id caption {:keys [arrow frame side]}]
  (let [original (get-in document [:objects id])
        text-changed? (not= (:text caption) (:text original))
        reflow? (and (:auto-wrap? caption)
                     (or (not= (select-keys caption [:text :runs :text-anchor :rotation])
                               (select-keys original [:text :runs :text-anchor :rotation]))
                         (not= (select-keys (:style caption) [:font :font-size :line-spacing])
                               (select-keys (:style original) [:font :font-size :line-spacing]))))
        caption (if reflow? (captions/release-auto-wrap caption) caption)
        style (drawing/style document caption)
        unit (:bond-length style)
        gap (condition-gap style)
        old (drawing/bounds document [] [id])
        row {:frame frame :side (:side (projected-box frame old))
             :obstacles (condition-obstacles document #{arrow id}) :box old}
        local (local-curve-row document (get-in document [:objects arrow]) side row unit)
        before (or local row)
        box (caption-box style caption (:pos caption))
        after (assoc before :box box)
        ;; Above an arrow, removing a second line can leave a whole line of
        ;; empty space below the first baseline. Keep the same near edge.
        inward (if reflow?
                 (let [old-gap (caption-shaft-gap before [0 0])
                       new-gap (caption-shaft-gap after [0 0])]
                   (v/scale (:normal frame) (* (:side before) (min 0 (- old-gap new-gap)))))
                 [0 0])
        caption (update caption :pos v/translate inward)
        after (assoc after :box (v/offset-box box inward))]
    (if-let [outward (avoid-added-overlap before after gap)]
      (if local
        (if-let [offset (local-condition-offset row after style outward)]
          (update caption :pos v/translate offset)
          (place-condition document arrow side caption id))
        (let [offset (if (>= (v/len outward) unit)
                       (compact-caption-offset before after style outward)
                       outward)]
          (or (when (and (> (caption-shaft-gap after offset) (* 2 unit)) (or text-changed? reflow?))
                (wrapped-condition before after style caption identity (if reflow? (* 2 unit) unit)))
              (update caption :pos v/translate offset))))
      caption)))

(defn- condition-steps [document]
  (for [[scheme steps] (:schemes document)
        [index step] (map-indexed vector steps)]
    [[:schemes scheme index] step]))

(defn- condition-arrow? [arrow]
  (and (empty? (:anchors arrow)) (reactions/reaction-shaft? arrow)))

(defn condition-target [document arrow-id]
  (let [{:keys [from to] :as arrow} (get-in document [:objects arrow-id])]
    (when (and from to (> (v/distance from to) 1e-8))
      (let [[[path step] & others] (filter #(some #{arrow-id} (:arrows (second %))) (condition-steps document))]
        (when (and (nil? others)
                   (if step (= [arrow-id] (:arrows step)) (condition-arrow? arrow)))
          (cond-> {:arrow arrow-id :side :above} path (assoc :step path)))))))

(defn- assign-condition-row [document {:keys [arrow path]} side entries]
  (if path
    (update-in document (conj path side) (fnil into []) entries)
    (reactions/apply-draft document nil [{:arrows [arrow] side (vec entries)}])))

(defn add-caption-condition [document {:keys [arrow step side]} id]
  (assign-condition-row document {:arrow arrow :path step} side [{:object id}]))

(defn- condition-shaft [document step]
  (or (reactions/single-participant-arrow document step)
      (let [[id & others] (:arrows step)
            arrow (get-in document [:objects id])]
        (when (and (nil? others) (condition-arrow? arrow))
          id))))

(defn- condition-box [document {:keys [object atoms]}]
  (drawing/bounds document atoms (when object [object])))

(defn- projected-role [frame projection]
  (if (= (:above-side frame) (:side projection)) :above :below))

(defn chord-condition-sides [document arrow entries]
  (when-let [frame (arrow-frame document arrow)]
    (into {} (map (fn [{:keys [entry box]}]
                    [entry (projected-role frame (projected-box frame box))])) entries)))

(defn- transformed-rows [before document {:keys [old-arrow arrow old-frame frame transform reflected?]} step movable?]
  (for [role m/reaction-condition-roles
        entry (get step role)
        :let [old-box (condition-box before entry)
              box (condition-box document entry)
              old (projected-box old-frame old-box)
              current (projected-box frame box)
              move? (movable? entry)
              style (drawing/style before (get-in before [:objects (:object entry)]))
              local-before (when move?
                             (local-curve-row before old-arrow role {:frame old-frame :box old-box} (:bond-length style)))
              local-side (when local-before (* (:side local-before) (if reflected? -1 1)))
              local (when local-before
                      (row-at-shaft document arrow {:frame frame :side local-side :box box}
                                    (transform (get-in local-before [:frame :origin]))))
              destination (cond
                            local (projected-role frame local)
                            (and move? (= role (projected-role old-frame old))) (projected-role frame current))]]
    {:old (assoc old :box old-box) :current (assoc current :box box)
     :style style :movable? move? :entry entry :local-before local-before :local local
     :role (or destination role) :role-changed? (and destination (not= role destination))}))

(defn- transformed-local-offset [frame current before local style placed]
  (let [add-rows (fn [row projection]
                   (update row :obstacles into (map projection placed)))
        old (add-rows before :old)
        local (add-rows local :current)
        gap (condition-gap style)]
    (when-let [outward (avoid-added-overlap old local gap)]
      (or (local-condition-offset (assoc current :frame frame) local style outward)
          (let [box (:box current)]
            (condition-offset frame (:side local) (map :current placed) box (v/box-center box) gap))))))

(defn- transformed-row-offset [old-frame frame old {:keys [side inside] :as current} gap placed]
  (let [old-gap (- (:inside old) (shaft-edge old-frame (:side old)))
        near (+ (shaft-edge frame side) (min gap (max 0 old-gap)))
        farther (for [{previous-old :old previous :current} placed
                      :when (and (= side (:side previous)) (overlap-along? current previous))
                      :let [previous-gap (if (overlap-along? old previous-old)
                                           (min gap (max 0 (- (:inside old) (:outside previous-old))))
                                           gap)]]
                  (+ (:outside previous) previous-gap))]
    (v/scale (:normal frame) (* side (max 0 (- (reduce max near farther) inside))))))

(defn- resolve-condition-rows [document old-frame frame rows]
  ;; Captions keep their font sizes, so the geometric transform alone can compress their ink gaps.
  (reduce
   (fn [{:keys [document placed]} {:keys [movable? old current local-before local style] {:keys [object atoms]} :entry}]
     (let [offset (when movable?
                    (if local
                      (transformed-local-offset frame current local-before local style placed)
                      (transformed-row-offset old-frame frame old current (condition-gap style) placed)))
           shifted? (and offset (pos? (v/len-squared offset)))
           box (cond-> (:box current) shifted? (v/offset-box offset))
           translate #(v/translate % offset)]
       {:document (cond
                    (not shifted?) document
                    object (update-in document [:objects object] m/transform-object translate)
                    :else (m/transform-selection document (m/molecular-items document (set atoms)) translate))
        :placed (conj placed {:old old :current (assoc (projected-box frame box) :box box)})}))
   {:document document :placed []}
   (sort-by (fn [{:keys [current local]}]
              (let [{:keys [inside outside]} (if local (projected-box (:frame local) (:box local)) current)]
                (+ inside outside))) rows)))

(defn fit-transformed-conditions [before document selection transform reflected?]
  (let [steps (condition-steps before)
        uses (delay (frequencies (mapcat (comp reactions/step-item-claims second) steps)))
        selected (delay (into (set selection) (map #(vector :nodes %)) (m/selection-nodes before selection)))
        movable? (fn [{:keys [object] :as entry}]
                   (when (or (nil? object) (= :text (get-in before [:objects object :kind])))
                     (when-let [items (condition-items before @uses entry)]
                       (every? #(or (= :bonds (first %)) (@selected %)) items))))]
    (reduce
     (fn [document [path step]]
       (let [id (condition-shaft before step)
             item [:objects id]
             original (get-in before item)
             arrow (get-in document item)]
         (if (and id (contains? selection item) (some movable? (mapcat step m/reaction-condition-roles)))
           (let [old-frame (arrow-frame before original)
                 frame (arrow-frame document arrow)
                 rows (when (and old-frame frame)
                        (transformed-rows before document {:old-arrow original :arrow arrow :old-frame old-frame :frame frame
                                                           :transform transform :reflected? reflected?} step movable?))]
             (if (and (seq rows)
                      (or (not= original arrow)
                          (some #(and (:movable? %) (not= (:old %) (:current %))) rows)))
               (let [{:keys [document]} (resolve-condition-rows document old-frame frame rows)]
                 (if (some :role-changed? rows)
                   (reduce (fn [doc role]
                             (assoc-in doc (conj path role)
                                       (into [] (comp (filter #(= role (:role %))) (map :entry)) rows)))
                           document m/reaction-condition-roles)
                   document))
               document))
           document)))
     document steps)))

(defn- reaction-caption? [document id caption]
  (and (= :text (:kind caption)) (not (:overall-charge? caption))
       (not (m/alternative-definition document [:objects id]))))

(defn- condition-source [document steps id & [selection]]
  (let [item [:objects id]
        caption (get-in document item)]
    (when (and (reaction-caption? document id caption)
               (set/subset? (m/expand-selection document #{item}) (or selection #{item})))
      (let [[[path step] & others] (for [[path step] steps
                                        object (m/step-objects step)
                                        :when (= id object)]
                                    [path step])]
        (cond
          (and (nil? path) (not (reactions/plus-sign? caption))) {:entry {:object id}}
          (and path (empty? others))
          (some (fn [role]
                  (when-let [entry (first (filter #(= id (:object %)) (get step role)))]
                    {:path path :role role :entry entry}))
                m/reaction-condition-roles))))))

(defn- reagent-entry [atoms]
  {:atoms (vec (sort atoms))})

(defn- reagent-source [document steps atoms & [selection]]
  (when (seq atoms)
    (let [items (m/molecular-items document atoms)
          components (reagent-components document atoms)]
      (when (and (seq components) (set/subset? (m/expand-selection document items) (or selection items)))
        (let [[[path step] & others] (filter (fn [[_ step]] (some atoms (m/step-atoms step))) steps)
              ;; Place the selection as one footprint and retain its individual reaction entries.
              source {:entry (reagent-entry atoms)}]
          (cond
            (nil? path) (assoc source :entries (mapv reagent-entry (sort-by #(apply min %) components)))
            (and (empty? others) (not-any? #(some atoms %) (reactions/atom-roles step)))
            (let [matches (for [role m/reaction-condition-roles entry (get step role)
                                :when (some atoms (:atoms entry))]
                            [role entry])
                  roles (set (map first matches))
                  entries (mapv second matches)
                  assigned (mapcat :atoms entries)]
              (when (and (= 1 (count roles)) (= atoms (set assigned)) (= (count atoms) (count assigned)))
                (assoc source :path path :role (first roles) :entries entries)))))))))

(defn linked-reagent [document item]
  (when (seq (:schemes document))
    (when-let [id (first (m/selection-nodes document [item]))]
      (let [atoms (or (reactions/linked-participant document id) (m/component document id))
            items (m/expand-selection document (m/molecular-items document atoms))
            source (reagent-source document (condition-steps document) (m/selection-nodes document items))]
        (when (:path source) source)))))

(defn- condition-selection-source [document steps {:keys [objects atoms] :as entry}]
  (let [items (condition-artwork document objects atoms)
        sources (cond-> (mapv #(condition-source document steps % items) (sort objects))
                  (seq atoms) (conj (reagent-source document steps atoms items)))
        {:keys [path role]} (first sources)]
    (when (and (every? some? sources) (apply = (map (juxt :path :role) sources)))
      (let [entries (into [] (mapcat #(or (:entries %) [(:entry %)])) sources)]
        {:path path :role role :entry entry
         :entries (if path (filterv (set entries) (get-in document (conj path role))) entries)}))))

(defn- movable-condition [document steps {:keys [object objects atoms] :as entry}]
  (cond object (condition-source document steps object)
        (seq objects) (condition-selection-source document steps entry)
        :else (reagent-source document steps atoms)))

(defonce ^:private condition-target-cache (js/WeakMap.))

(defn- condition-destinations [document & [captions?]]
  (let [{:keys [linked captions]}
        (or (.get condition-target-cache document)
            (let [steps (condition-steps document)
                  uses (frequencies (mapcat (comp :arrows second) steps))
                  target (fn [id path]
                           (let [arrow (get-in document [:objects id])]
                             (when-let [frame (arrow-frame document arrow)]
                               {:path path :arrow id :frame frame :slices (delay (shaft-slices arrow frame))
                                :shafts (delay (mapv (comp curves/samples :path)
                                                     (:shafts (arrows/layout arrow (drawing/style document arrow)))))})))
                  linked (vec (for [[path step] steps
                                    :let [id (condition-shaft document step)]
                                    :when (= 1 (uses id))
                                    :let [destination (target id path)] :when destination]
                                destination))
                  captions (delay (into linked (keep (fn [[id arrow]]
                                                       (when (and (not (uses id)) (condition-arrow? arrow))
                                                         (target id nil)))) (:objects document)))
                  targets {:linked linked :captions captions}]
              (.set condition-target-cache document targets)
              targets))]
    (if captions? @captions linked)))

(defn linked-caption [document id]
  (let [source (condition-source document (condition-steps document) id)]
    (when (:path source) source)))

(defn selected-condition-links [document selection]
  (let [atoms (into #{} (keep (fn [[kind id]] (when (= :nodes kind) id))) selection)]
    (for [[path step] (condition-steps document)
          role m/reaction-condition-roles
          {:keys [object] :as entry} (get step role)
          :when (if object
                  (and (selection [:objects object])
                       (reaction-caption? document object (get-in document [:objects object])))
                  (and (seq (:atoms entry)) (every? atoms (:atoms entry))))]
      {:path path :role role :entry entry})))

(defn editable-condition [document id]
  (when-let [{:keys [path role entry]} (linked-caption document id)]
    (let [arrow (first (get-in document (conj path :arrows)))]
      (when-let [target (condition-target document arrow)]
        (assoc target :frame (arrow-frame document (get-in document [:objects arrow]))
               :side role :original-side role :entry entry)))))

(defn- remove-condition-entries [document {:keys [path role entry entries]}]
  (cond-> document path (update-in (conj path role) #(into [] (remove (set (or entries [entry]))) %))))

(defn- remove-empty-condition-step [document [_ scheme :as path]]
  (if (and path (not (m/step-assigned? (get-in document path))))
    (reactions/apply-draft document scheme (filterv m/step-assigned? (get-in document [:schemes scheme])))
    document))

(defn remove-condition [document {:keys [path] :as source}]
  (remove-empty-condition-step (remove-condition-entries document source) path))

(defn- remove-conditions [document links]
  (let [unlinked (reduce remove-condition-entries document links)
        empty-schemes (into #{} (keep (fn [{[_ scheme :as path] :path}]
                                       (when-not (m/step-assigned? (get-in unlinked path)) scheme))) links)]
    (reduce (fn [doc scheme]
              (reactions/apply-draft doc scheme (filterv m/step-assigned? (get-in doc [:schemes scheme]))))
            unlinked (sort empty-schemes))))

(defn unlink-artwork [document kind attachments]
  (case kind
    :pluses (reduce reactions/unlink-plus document attachments)
    (:conditions :reagents) (remove-conditions document attachments)))

(defn- place-linked-condition [document {:keys [path role entry entries] :as source}
                               {destination-path :path :keys [arrow contact] :as destination} side]
  (if (= [path role] [destination-path side])
    document
    (let [{:keys [object objects atoms]} entry
          placed (if object
                   (update-in document [:objects object] #(place-condition document arrow side % object contact))
                   (place-condition-artwork document arrow side objects (set atoms) contact))]
      (-> placed
          (remove-condition-entries source)
          (assign-condition-row destination side (or entries [entry]))
          (remove-empty-condition-step path)))))

(defn- caption-drop? [{:keys [object objects atoms]}]
  (and (not (seq atoms)) (or object (seq objects))))

(defn move-condition [document entry arrow side]
  (let [steps (condition-steps document)
        source (movable-condition document steps entry)
        destination (first (filter #(= arrow (:arrow %)) (condition-destinations document (caption-drop? entry))))]
    (when (and source destination (#{:above :below} side))
      (place-linked-condition document source destination side))))

(defn- copied-condition-source [{:keys [entry entries]} ids]
  (let [copied (:above (m/remap-step-items {:above (or entries [entry])}
                                          #(ids [:nodes %]) #(ids [:objects %])))]
    {:entries copied
     :entry (if (:object entry)
              (first copied)
              {:objects (into [] (keep :object) copied) :atoms (into #{} (mapcat :atoms) copied)})}))

(defn copy-conditions [document entry arrow side]
  (let [source (movable-condition document (condition-steps document) entry)
        destination (first (filter #(= arrow (:arrow %)) (condition-destinations document (caption-drop? entry))))]
    (when (and (:path source) destination (#{:above :below} side))
      (let [{:keys [object objects atoms]} (:entry source)
            items (condition-artwork document (if object [object] objects) atoms)
            [drawing _ ids] (m/append-document document (m/copy-document document items) [0 0])]
        (place-linked-condition drawing (copied-condition-source source ids) destination side)))))

(defn- condition-placement [document source]
  (let [previous (volatile! nil)]
    (fn [{:keys [arrow] :as target} role]
      (let [target (if (curved-path? (get-in document [:objects arrow])) target (dissoc target :contact))
            key [target role]
            [cached result] @previous]
        (if (= key cached) result
          (let [result (place-linked-condition document source target role)]
            (vreset! previous [key result])
            result))))))

(defn condition-drag [document {:keys [object objects atoms] :as entry}]
  (let [steps (condition-steps document)
        captions? (caption-drop? entry)]
    (when-let [source (when (or (seq steps) (and captions? (some condition-arrow? (vals (:objects document)))))
                        (movable-condition document steps entry))]
      {:source source :center (v/box-center (drawing/bounds document atoms (if object [object] objects)))
       :place (condition-placement document source)
       :destinations (delay (condition-destinations document captions?))})))

(defn condition-copy-drag [document {:keys [source center destinations]} ids]
  (when (:path source)
    (let [copied (copied-condition-source source ids)]
      {:source copied :center center :destinations destinations :copy? true
       :place (condition-placement document copied)})))

(defn- condition-at-point [point {:keys [frame slices] :as target} unit]
  (let [{:keys [origin length axis normal]} frame
        delta (v/displacement origin point)
        along (v/inner-product axis delta)]
    (when (< 0 along length)
      (when-let [outward (shaft-offset @slices along (v/inner-product normal delta))]
        (let [distance (abs outward)]
          (when (<= distance (* 1.8 unit))
            (assoc target :distance distance :outward outward)))))))

(defn new-arrow-condition-context [document boxes]
  (let [steps (condition-steps document)]
    {:destinations (condition-destinations document)
     :conditions
     (concat (for [id (keys (:objects document))
                   :let [{:keys [path entry]} (condition-source document steps id)]
                   :when (and entry (nil? path))]
               {:entry entry :box (drawing/bounds document [] [id])})
             (for [[atoms box] boxes
                   :let [{:keys [path entry]} (reagent-source document steps atoms)]
                   :when (and entry (nil? path))]
               {:entry entry :box box}))}))

(defn new-arrow-conditions [document {:keys [conditions destinations]} arrow roles & [id]]
  (when-let [frame (arrow-frame document arrow)]
    (let [unit (:bond-length (drawing/style document arrow))
          gap (* 0.12 unit)
          target {:frame frame :slices (delay (shaft-slices arrow frame))}
          ink (delay (drawing/arrow-paint-regions document arrow))
          competitors (if id (remove #(= id (:arrow %)) destinations) destinations)
          participants (into #{} cat (mapcat roles m/reaction-molecule-roles))]
      (sort-by :along
               (for [{:keys [entry box] :as condition} conditions
                     :when (not-any? participants (:atoms entry))
                     :let [point (v/box-center box)
                           nearby-shaft (condition-at-point point target unit)
                           {:keys [along]} (projected-box frame box)]
                     ;; Use the ink beside the caption. A remote head or bend can
                     ;; enlarge the overall bounds without obstructing this row.
                     :when (and nearby-shaft (< 0 (first along) (second along) (:length frame))
                                (>= (:distance nearby-shaft) (+ gap (box-radius box (:normal frame))))
                                (let [footprint {:box (padded-box box gap)}]
                                  (not-any? #(drawing/ink-contact? % footprint) @ink))
                                (not-any? (fn [other]
                                            (when-let [nearby (condition-at-point point other unit)]
                                              (<= (:distance nearby) (+ (:distance nearby-shaft) (* 0.2 unit)))))
                                          competitors))]
                 (assoc condition :role (if (pos? (* (:outward nearby-shaft) (:above-side frame))) :above :below)
                        :along (first along) :distance (:distance nearby-shaft)))))))

(defn- nearest-shaft-point [samples point limit]
  (reduce (fn [[nearest :as best] segment]
            (let [contact (v/closest-point-on-edge point segment)
                  distance (v/distance-squared point contact)]
              (if (< distance nearest) [distance contact] best)))
          [(* limit limit) nil] (partition 2 1 samples)))

(defn- shaft-target [point limit margin visible? {:keys [arrow frame shafts] :as target}]
  (let [{:keys [origin axis normal above-side length]} frame
        offset (v/displacement origin point)
        along (v/inner-product axis offset)
        candidates (keep (fn [samples]
                           (let [[distance contact] (nearest-shaft-point samples point limit)]
                             (when (and contact
                                        (or (< 0 along length)
                                            (and (not= contact (first samples)) (not= contact (peek samples))))
                                        (visible? contact arrow))
                               [distance contact]))) @shafts)]
    (when (seq candidates)
      (let [[squared contact] (apply min-key first candidates)
            distance (js/Math.sqrt squared)
            height (v/inner-product normal (v/displacement contact point))
            side (if (< (abs height) 1e-6) (v/inner-product normal offset) height)]
        (assoc target :contact contact :distance distance
               :role (if (or (< distance margin) (pos? (* above-side side))) :above :below))))))

(defn- condition-destination-at [document destinations point moving-ids {:keys [linked? pointer-radius new-row-radius]}]
  (let [unit (get-in document [:style :bond-length])
        margin (* 0.2 unit)
        reach (* 1.8 unit)
        moving (into [] (keep (:objects document)) moving-ids)
        artwork? #(and (m/layerable-artwork? %) (not-any? (partial identical? %) moving))
        exposed? #(not (selection/covering-object document %1 [:objects %2] artwork?))
        drop-point-exposed? (fn [{:keys [path arrow]}]
                              ;; A condition already in this row can be the point at which the user aims.
                              (let [step (when path (get-in document path))
                                    labels (into #{} (keep (comp (:objects document) :object))
                                                 (mapcat #(get step %) m/reaction-condition-roles))]
                                (not (selection/covering-object document point [:objects arrow]
                                                               #(and (artwork? %) (not (labels %)))))))
        find-shaft (fn [target]
                     (let [radius (or (when-not (:path target) new-row-radius) pointer-radius)
                           limit (min reach (or radius reach))
                           separation (if radius (min margin (/ radius 5)) margin)]
                       (some-> (shaft-target point limit margin exposed? target) (assoc :separation separation))))
        nearby (into [] (comp (keep find-shaft)
                              (filter #(or (not linked?) (<= margin (:distance %))))
                              (filter drop-point-exposed?)) destinations)
        [{:keys [distance] :as target} other] (sort-by :distance nearby)]
    (when (and target (or (nil? other) (> (- (:distance other) distance)
                                         (max (:separation target) (:separation other)))))
      (select-keys target [:path :arrow :role :contact]))))

(defn condition-drop [document {:keys [source center destinations place copy?]} offset pointer radius]
  (let [link? (nil? (:path source))
        {:keys [object objects atoms]} (:entry source)
        moving-ids (if object [object] objects)
        targets @destinations
        aimed (condition-destination-at document targets pointer moving-ids
                                        {:pointer-radius radius :new-row-radius (* 2.6 radius)})
        ;; A new row needs a deliberate pointer aim. Its moving centre can refine the side.
        centered-targets (filter #(or (:path %) (= (:arrow %) (:arrow aimed))) targets)
        centered (condition-destination-at document centered-targets (v/translate center offset) moving-ids
                                           {:linked? (or copy? (not link?))})
        {:keys [path role arrow contact] :as target}
        (cond
          (nil? aimed) centered
          ;; Aim with the grip. When the artwork itself reaches that shaft, its centre chooses the side.
          (= (:arrow aimed) (:arrow centered)) (assoc aimed :role (:role centered))
          :else aimed)]
    (when (and target (not= [path role] ((juxt :path :role) source)))
      {:arrow arrow :role role :contact contact :link? link? :copy? copy? :reagent? (boolean (seq atoms))
       :multiple? (> (count (:entries source)) 1)
       :document (place (select-keys target [:path :arrow :contact]) role)})))

(defn imported-reagent-target [document point]
  (condition-destination-at document (condition-destinations document) point nil {}))

(defn nearby-caption-target [document point radius & [arrow-id]]
  (let [destinations (cond->> (condition-destinations document (some? arrow-id))
                       arrow-id (filter #(= arrow-id (:arrow %))))]
    (when-let [{:keys [path role arrow contact]}
               (condition-destination-at document destinations point nil {:pointer-radius radius})]
      {:step path :side role :arrow arrow :contact contact})))

(defn place-imported-reagent [document {:keys [role] :as target} atoms]
  (if-let [source (reagent-source document [] atoms)]
    (place-linked-condition document source target role)
    (throw (ex-info "Place complete molecules as reagents" {}))))

(defn- curve-row-frame [document arrow]
  (when-let [frame (arrow-frame document arrow)]
    (cond-> frame
      (curved-path? arrow) (assoc :slices (delay (shaft-slices arrow frame))))))

(defn- shaft-height-at [{:keys [slices]} along hint]
  (when-some [offset (shaft-offset (some-> slices deref) along hint)]
    (- hint offset)))

(defn- inner-curve-row-height [{:keys [slices] :as before} after half-size fraction height gap orientation]
  (when (and slices (neg? gap) (< 0 fraction 1))
    (let [radius (fn [frame] (v/inner-product (mapv abs (:normal frame)) half-size))
          old-radius (radius before)
          outward (shaft-offset @slices (* fraction (:length before)) height)]
      (when (and (some? outward) (> (abs outward) old-radius))
        (let [hint (* orientation (- height outward))]
          (when-some [shaft (shaft-height-at after (* fraction (:length after)) hint)]
            (+ shaft (* orientation (js/Math.sign outward) (+ (- (abs outward) old-radius) (radius after))))))))))

(defn- row-offset [before after [l t r b :as box]]
  (let [center (v/box-center box)
        half-size [(/ (- r l) 2) (/ (- b t) 2)]
        offset (v/displacement (:origin before) center)
        fraction (/ (v/inner-product (:axis before) offset) (:length before))
        height (v/inner-product (:normal before) offset)
        old-side (if (neg? height) -1 1)
        gap (- (abs height) (row-clearance before half-size old-side))
        orientation (if (= (:above-side before) (:above-side after)) 1 -1)
        side (* old-side orientation)
        height (or (inner-curve-row-height before after half-size fraction height gap orientation)
                   (* side (+ gap (row-clearance after half-size side))))
        along (v/scale (:axis after) (* fraction (:length after)))
        across (v/scale (:normal after) height)]
    (v/displacement center (v/translate (:origin after) (v/translate along across)))))

(defn- condition-fit-frame [document id painted-shaft?]
  (when-let [frame (arrow-frame document (get-in document [:objects id]))]
    ;; Exact paint is included in the obstacles. An arrowhead at the far
    ;; end should not set the clearance along the whole shaft.
    (cond-> frame painted-shaft? (assoc :extent [0 0]))))

(defn- fit-carried-reagents [before document arrow rows & [painted-shaft?]]
  (let [reagents (keep (fn [row]
                         (when-let [atoms (not-empty (m/selection-nodes before row))]
                           (m/expand-selection before (m/molecular-items before atoms))))
                       rows)
        old-frame (when (seq reagents) (condition-fit-frame before arrow painted-shaft?))
        frame (when old-frame (condition-fit-frame document arrow painted-shaft?))]
    (if frame
      (reduce (fn [doc items]
                (let [atoms (m/selection-nodes doc items)
                      objects (condition-object-ids [items])
                      excluded (cond-> objects (not painted-shaft?) (conj arrow))
                      layout (fn [drawing frame]
                               (let [box (drawing/bounds drawing atoms objects)]
                                 {:frame frame :side (:side (projected-box frame box)) :box box
                                  :obstacles (condition-obstacles drawing excluded atoms)}))
                      old (layout before old-frame)
                      proposed (layout doc frame)
                      style (:style doc)
                      gap (condition-gap style)]
                  ;; Keep a row's reagents together, including any disconnected ions.
                  (if-let [outward (avoid-added-overlap old proposed gap)]
                    (let [offset (nearby-condition-offset old proposed gap (:bond-length style) outward)]
                      (m/transform-selection doc items #(v/translate % offset)))
                    doc)))
              document reagents)
      document)))

(defn- followed-contact [old-frame {:keys [origin axis normal length slices above-side] :as frame} row]
  (let [delta (v/displacement (:origin old-frame) (get-in row [:frame :origin]))
        along (* (v/inner-product (:axis old-frame) delta) (/ length (:length old-frame)))
        orientation (if (= (:above-side old-frame) above-side) 1 -1)
        hint (* orientation (v/inner-product (:normal old-frame) delta))]
    (when (or slices (< 0 along length))
      (when-some [height (shaft-height-at frame along hint)]
        (v/translate (v/translate origin (v/scale axis along)) (v/scale normal height))))))

(defn- followed-local-rows [document id arrow old-frame frame rows]
  (when (and (:slices old-frame) frame)
    (let [{:keys [steps active]} (reactions/linked-step document id)
          step (get steps active)]
      (when (= [id] (:arrows step))
        (vec (for [role m/reaction-condition-roles
                   {:keys [object atoms] :as entry} (get step role)
                   :let [items (if object #{[:objects object]} (m/molecular-items document (set atoms)))
                         style (drawing/style document (get-in document [:objects object]))]
                   ;; Move an explicitly grouped set together. A disconnected reagent travels as one entry.
                   :when (and (seq items) (some #(set/subset? items %) rows)
                              (= items (m/expand-selection document items)))
                   :let [box (condition-box document entry)
                         old (local-curve-row document arrow role {:frame old-frame :box box} (:bond-length style))
                         contact (when old (followed-contact old-frame frame old))]
                   :when contact]
               {:entry entry :items items :old old :contact contact :style style
                :side (if (= role :above) (:above-side frame) (- (:above-side frame)))}))))))

(defn- condition-motion [before document id updated rows]
  (let [arrow (get-in before [:objects id])
        old-frame (when (seq rows) (curve-row-frame before arrow))
        frame (when old-frame (curve-row-frame document updated))
        local (followed-local-rows before id arrow old-frame frame rows)
        owned (into #{} (mapcat :items) local)]
    {:old-frame old-frame :frame frame :local local
     :rows (if (seq owned) (keep #(not-empty (set/difference % owned)) rows) rows)}))

(defn- move-arrow [before document id updated {:keys [rows local old-frame frame]}]
  (let [changed (assoc-in document [:objects id] updated)]
    (if frame
      (let [moved (reduce (fn [drawing items]
                            (let [box (drawing/bounds before (m/selection-nodes before items) (condition-object-ids [items]))
                                  offset (row-offset old-frame frame box)]
                              (m/transform-selection drawing items #(v/translate % offset))))
                          changed rows)]
        (reduce (fn [drawing {:keys [items old contact side]}]
                  (let [box (:box old)
                        distance (+ (caption-shaft-gap old [0 0]) (box-radius box (:normal frame)))
                        centre (v/translate contact (v/scale (:normal frame) (* side distance)))
                        delta (v/displacement (v/box-center box) centre)]
                    (m/transform-selection drawing items #(v/translate % delta))))
                moved local))
      changed)))

(defn- fit-local-conditions [before document id {:keys [frame local]}]
  (reduce (fn [doc {:keys [items entry old contact style side]}]
            (let [{:keys [object atoms]} entry
                  box (condition-box doc entry)
                  obstacles #(condition-obstacles % #{id object} (set atoms))
                  former (update old :obstacles concat (obstacles before))
                  proposed {:frame frame :side side :box box :obstacles (obstacles doc)}
                  row (row-at-shaft doc (get-in doc [:objects id]) proposed contact)
                  unit (:bond-length style)
                  detailed? (some #(and (:atoms %) (v/boxes-intersect? box (:box %))) (:obstacles proposed))
                  former (if detailed? (detailed-condition-row before former unit) former)
                  row (if detailed? (detailed-condition-row doc row unit) row)
                  gap (condition-gap style)]
              (if-let [away (avoid-added-overlap former row gap)]
                (let [offset (or (local-condition-offset (assoc proposed :side (:side (projected-box frame box))) row style away)
                                 (condition-offset frame side (:obstacles proposed) box (v/box-center box) gap))]
                  (m/transform-selection doc items #(v/translate % offset)))
                doc)))
          document local))

(defn- caption-on-row [style {:keys [frame side box] :as row} caption]
  (let [ink (caption-box style caption (:pos caption))
        along (v/inner-product (:axis frame) (v/displacement (v/box-center ink) (v/box-center box)))
        gap (- (caption-shaft-gap row [0 0]) (caption-shaft-gap (assoc row :box ink) [0 0]))
        offset (v/translate (v/scale (:axis frame) along) (v/scale (:normal frame) (* side gap)))]
    (update caption :pos v/translate offset)))

(defn- fit-followed-caption [before {:keys [frame side obstacles] :as after} style caption]
  (let [gap (condition-gap style)
        unit (:bond-length style)
        offset (avoid-added-overlap before after gap)
        position (partial caption-on-row style after)
        natural (captions/release-auto-wrap caption)
        expanded (when (:auto-wrap? caption) (position natural))
        ink (or (when expanded (caption-box style expanded (:pos expanded))) (:box after))
        row (assoc after :box ink)
        clearance #(condition-offset frame side obstacles ink (v/box-center ink) %)
        near-edge (caption-shaft-gap after [0 0])]
    (or (when expanded
          (let [outward (clearance (max 0 (min gap near-edge)))
                adjusted (if (< (v/len-squared outward) 1e-16) outward
                             (compact-caption-offset after row style outward))]
            (when (<= (caption-shaft-gap row adjusted) (+ near-edge (* 0.25 unit)))
              (update expanded :pos v/translate adjusted))))
        (when (and offset (not (or (:wrap-width natural) (:wrap-breaks natural)))
                   (> (caption-shaft-gap after offset) (* 2 unit)))
          (close-condition row style natural position (if expanded (clearance gap) offset)))
        (cond-> caption offset (update :pos v/translate offset)))))

(defn- carried-captions [before document rows]
  (into #{} (for [row rows
                  [kind caption :as item] row
                  :when (and (= :objects kind) (= :text (get-in document (conj item :kind)))
                             (= #{item} (m/expand-selection before #{item})))]
              caption)))

(defn- fit-carried-captions [before document id captions & [painted-shaft?]]
  (let [old-frame (when (seq captions) (condition-fit-frame before id painted-shaft?))
        frame (when old-frame (condition-fit-frame document id painted-shaft?))]
    (if frame
      (let [excluded (cond-> captions (not painted-shaft?) (conj id))
            old-boxes (into {} (map (fn [caption] [caption (drawing/bounds before [] [caption])])) captions)
            distance #(:outside (projected-box old-frame (old-boxes %)))]
        ;; Work outwards so an inner caption can make room in the next row without swapping their order.
        (:document
         (reduce (fn [{:keys [document previous current]} caption]
                   (let [item [:objects caption]
                         box (drawing/bounds document [] [caption])
                         old (old-boxes caption)
                         entry (get-in document item)
                         style (drawing/style document entry)
                         layout (fn [frame box obstacles]
                                  {:frame frame :box box :obstacles obstacles
                                   :side (:side (projected-box frame box))})
                         former (layout old-frame old previous)
                         proposed (layout frame box current)
                         ;; A caption can sit inside a molecular box without touching the drawing.
                         ;; Compare the ink on both sides before allowing a new overlap.
                         detailed? (some #(and (:atoms %) (v/boxes-intersect? box (:box %))) current)
                         unit (:bond-length style)
                         fitted (if detailed?
                                  (fit-followed-caption (detailed-condition-row before former unit)
                                                        (detailed-condition-row document proposed unit) style entry)
                                  (fit-followed-caption former proposed style entry))
                         changed? (not= entry fitted)]
                     {:document (cond-> document changed? (assoc-in item fitted))
                      :previous (conj previous {:box old})
                      :current (conj current {:box (if changed? (caption-box style fitted (:pos fitted)) box)})}))
                 {:document document
                  :previous (vec (condition-obstacles before excluded))
                  :current (vec (condition-obstacles document excluded))}
                 (sort-by (juxt distance identity) captions))))
      document)))

(defn- existing-condition-rows [document rows]
  (keep #(not-empty (into #{} (filter (partial get-in document)) %)) rows))

(defn- follow-step-arrow [before document id updated rows]
  (let [rows (existing-condition-rows document rows)
        motion (condition-motion before document id updated rows)
        moved (if (= (get-in before [:objects id]) updated) document (move-arrow before document id updated motion))
        fitted (fit-local-conditions before (fit-carried-reagents before moved id (:rows motion)) id motion)]
    (fit-carried-captions before fitted id (carried-captions before document (:rows motion)))))

(defn- lane-molecules [step arrow]
  (mapv #(mapv set (% step)) (reactions/endpoint-roles arrow)))

(defn- distance-to-box [[x y :as point] [l t r b]]
  (v/distance-squared point [(max l (min x r)) (max t (min y b))]))

(defn- nearest-molecule [boxes molecules point & [document]]
  (let [candidates (filter boxes molecules)
        distance (if document
                   #(reduce min js/Infinity
                            (map (fn [{:keys [box]}] (distance-to-box point box))
                                 (molecular-ink-regions document %)))
                   #(distance-to-box point (boxes %)))]
    (if (next candidates)
      (first (sort-by (juxt distance #(apply min %)) candidates))
      (first candidates))))

(defn end-molecules [boxes step arrow & [document]]
  (mapv #(nearest-molecule boxes %1 %2 document) (lane-molecules step arrow) [(:from arrow) (:to arrow)]))

(defn- ordered-lane [boxes axis molecules]
  (sort-by (juxt #(v/inner-product axis (v/box-center (boxes %))) #(apply min %))
           (filter boxes molecules)))

(defn- moved-step-layout [before after step {:keys [from to] :as arrow}]
  (let [axis (v/displacement from to)
        changed-lanes (mapv (fn [lane]
                              (when (next lane)
                                (let [old (vec (ordered-lane before axis lane))
                                      new (vec (ordered-lane after axis lane))]
                                  (when (and (= (count old) (count new) (count lane)) (not= old new))
                                    [old new]))))
                            (lane-molecules step arrow))
        ends (end-molecules before step arrow)
        ;; A staggered layout may already aim at a different molecule than the innermost one.
        reordered (mapv (fn [end inward [old new]]
                          (if (and old (= end (inward old))) (inward new) end))
                        ends [peek first] changed-lanes)
        retargeted? (not= ends reordered)
        reversed? (when retargeted?
                    (let [[start finish] (participant-endpoints after arrow reordered)]
                      (not (pos? (v/inner-product axis (v/displacement start finish))))))]
    (if reversed?
      {:ends ends}
      {:ends reordered :retargeted? retargeted?
       :reordered-pairs (into {} (mapcat (fn [[old new]]
                                           (map vector (partition 2 1 old) (partition 2 1 new))))
                              (keep identity changed-lanes))})))

(defn- gap-point [a b offset]
  (when (and a b)
    (let [start (v/box-center a)
          end (v/box-center b)
          exit (second (v/segment-box-interval start end a))
          enter (first (v/segment-box-interval start end b))]
      (when (and exit enter (< exit enter))
        (curves/interpolate start end (+ (/ (+ exit enter) 2) (* offset (- enter exit))))))))

(defn gap-center [a b]
  (gap-point a b 0))

(defn- separator-pair [boxes step arrow position & [estimate-gap?]]
  (let [axis (v/displacement (:from arrow) (:to arrow))
        along #(v/inner-product axis (v/displacement (:from arrow) %))
        here (along position)
        center #(along (v/box-center (boxes %)))
        matches (for [lane (lane-molecules step arrow)
                      [a b] (partition 2 1 (ordered-lane boxes axis lane))
                      :when (< (center a) here (center b))
                      :let [gap (or (gap-center (boxes a) (boxes b))
                                    (when estimate-gap?
                                      (curves/interpolate (v/box-center (boxes a))
                                                          (v/box-center (boxes b)) 0.5)))]
                      :when gap]
                  [(v/distance-squared position gap) [a b] gap])]
    (rest (first (sort-by first matches)))))

(defn step-separators [document boxes step arrow]
  (into {} (keep (fn [id]
                   (when (reactions/plus-sign? (get-in document [:objects id]))
                     (let [box (drawing/bounds document [] [id])
                           [pair] (separator-pair boxes step arrow (v/box-center box))]
                       (when pair [id {:pair pair :box box}])))))
        (:pluses step)))

(defn- translate-box [[l t r b] [dx dy]]
  [(+ l dx) (+ t dy) (+ r dx) (+ b dy)])

(defn separator-paint-regions [document mark box]
  (if (= :plus (:kind mark))
    (drawing/plus-paint-regions document mark)
    [{:box box}]))

(defn- separator-shift [document object box deltas obstructed? & [mark-contacts]]
  (let [placements (for [delta (distinct deltas)
                         :let [placed (translate-box box delta)
                               shifted (m/transform-object object #(v/translate % delta))
                               ink (delay (vec (separator-paint-regions document shifted placed)))]
                         :when (not (obstructed? placed ink))
                         :let [artwork (into (drawing/foreground-artwork-contact
                                              document @ink #(not (identical? object %)))
                                            (when mark-contacts (mark-contacts @ink)))]]
                     {:object shifted :artwork artwork})]
    (or (first (remove (comp seq :artwork) placements))
        {:artwork (into #{} (mapcat :artwork) placements)})))

(defn- separator-mark-contacts [document id]
  (let [marks (for [[other {:keys [kind] :as object}] (:objects document)
                    :when (and (not= id other) (#{:arrow :plus} kind))]
                [other (delay (if (= :arrow kind)
                                (drawing/arrow-paint-regions document object)
                                (drawing/plus-paint-regions document object)))])]
    (fn [ink]
      (into #{} (for [[other paint] marks
                      :when (some (fn [part] (some #(drawing/ink-contact? part %) @paint)) ink)]
                  other)))))

(defn- ink-separator-shift [before document id pair pair-boxes]
  (let [object (get-in document [:objects id])
        box (drawing/bounds document [] [id])
        style (drawing/style document object)
        paint (vec (separator-paint-regions document object box))
        collisions (molecular-contacts document (participant-boxes document) style)
        existing ((molecular-contacts before (participant-boxes before) (drawing/style before object))
                  (vec (separator-paint-regions before object (drawing/bounds before [] [id]))))]
    (if (every? existing (collisions paint))
      {:object object}
      (let [[a b] (map (comp v/box-center pair-boxes) pair)
            axis (v/normalize (v/displacement a b) 1)
            normal (arrows/normal axis)
            margin (:margin style)
            half (+ (box-radius box normal) margin)
            frame {:origin (v/box-center box) :axis axis :normal normal :extent [(- half) half]}
            [left right] (lane-ink-edges document frame pair)
            end (+ (box-radius box axis) margin)
            deltas (when (and left right)
                     (let [low (+ left end), high (- right end)]
                       (when (<= low high)
                         (map #(v/scale axis (+ low (* % (- high low))))
                              [0.5 0.375 0.625 0.25 0.75 0 1]))))]
        (separator-shift document object box deltas
                         (fn [_ ink] (seq (collisions @ink)))
                         (separator-mark-contacts document id))))))

(defn- moved-separator-shifts [document changes]
  (let [boxes (vals (participant-boxes document))
        obstructed? (fn [placed _] (some #(v/boxes-intersect? placed %) boxes))
        shift (fn [drawing [id {:keys [object box deltas reordered?]}]]
                [id (separator-shift drawing object box deltas obstructed?
                                     (when reordered? (separator-mark-contacts drawing id)))])]
    (if (some (comp :reordered? second) changes)
      (loop [pending changes, parked {}]
        (let [drawing (update document :objects #(apply dissoc % (map first pending)))
              fits (into {} (map (partial shift drawing)) pending)
              blocked (into {} (remove (comp :object val)) fits)]
          ;; Once a sign has to stay at its old position, check that position against the other moves.
          (if (< 0 (count blocked) (count fits))
            (recur (remove (comp blocked first) pending) (into parked blocked))
            (into parked fits))))
      (map (partial shift document) changes))))

(defn- movable-separators [before document step excluded]
  (let [uses (frequencies (mapcat :pluses (mapcat val (:schemes before))))]
    (for [id (:pluses step)
          :let [item [:objects id], object (get-in before item)]
          :when (and (= 1 (uses id)) (not (excluded item)) (reactions/plus-sign? object)
                     (= object (get-in document item))
                     (= #{item} (m/expand-selection before #{item})))]
      [id object])))

(defn- reordered-separators [before document step arrow boxes excluded pairs]
  (when (seq pairs)
    (into #{} (keep (fn [[id]]
                     (let [position (v/box-center (drawing/bounds before [] [id]))
                           [pair] (separator-pair boxes step arrow position)]
                       (when (contains? pairs pair) id))))
          (movable-separators before document step excluded))))

(defn- follow-separators [before result step arrow old-boxes boxes current excluded & [{:keys [ink-edit? reordered-pairs]}]]
  (let [document (:document result)
        ;; The same two molecules still bound the gap after a long label
        ;; extends beyond either molecule's old rectangle.
        pair-boxes (if ink-edit?
                     (into {} (map (fn [atoms]
                                     [atoms (v/points-box (map #(get-in before [:nodes % :pos]) atoms))]))
                           (keys old-boxes))
                     old-boxes)
        changes (for [[id object] (movable-separators before document step excluded)
                     :let [box (drawing/bounds before [] [id])
                           position (v/box-center box)
                           [pair old-center] (separator-pair pair-boxes step arrow position ink-edit?)
                           reordered (get reordered-pairs pair)
                           updated (mapv #(boxes (current % position)) (or reordered pair))]
                     :when (and pair (or ink-edit? (not= (mapv old-boxes pair) updated)))
                     :let [[a b] updated
                           center (gap-center a b)
                           deltas (when center
                                    (into [(v/displacement old-center center) (v/displacement position center)]
                                          (map #(v/displacement position (gap-point a b %)))
                                          [-0.125 0.125 -0.25 0.25]))]]
                  [id {:object object :box box :deltas deltas :pair pair :reordered? (some? reordered)}])
        shifts (if ink-edit?
                 (map (fn [[id {:keys [pair]}]]
                        [id (ink-separator-shift before document id pair pair-boxes)]) changes)
                 (moved-separator-shifts document changes))]
    (reduce (fn [result [id {:keys [object artwork]}]]
              (if object
                (assoc-in result [:document :objects id] object)
                (cond-> (assoc result :separator-blocked? true)
                  (seq reordered-pairs) (update :blocked-separators (fnil conj #{}) id)
                  (seq artwork) (update :separator-artwork (fnil into #{}) artwork))))
            result shifts)))

(defn- participant-step-paths [document scheme molecule]
  (when molecule
    (into [] (keep-indexed (fn [index step]
                            (when (some #(contains? (reactions/molecule-sets step %) molecule)
                                        m/reaction-molecule-roles)
                              [:schemes scheme index])))
          (get-in document [:schemes scheme]))))

(defn reaction-end [document id end]
  (when-let [index ({:from 0 :to 1} end)]
    (when-let [{:keys [scheme steps active]} (reactions/linked-step document id)]
      (let [step (steps active)
            arrow (get-in document [:objects id])
            role (get (reactions/endpoint-roles arrow) index)]
        (when (and (= id (reactions/participant-arrow document step))
                   (seq (get step role)))
          (let [layout (delay (let [boxes (step-participant-boxes document step (participant-boxes document))]
                                {:boxes boxes :ends (end-molecules boxes step arrow)}))]
            {:id id :index index :arrow arrow :step step :role role :path [:schemes scheme active]
             :side (if (= role :reactants) :reactant :product)
             :layout layout
             :participant-steps (delay (participant-step-paths document scheme (get (:ends @layout) index)))}))))))

(defn- fit-reaction-step [document {:keys [id arrow step path]} boxes [source product :as ends]]
  (if-not (and (some boxes ends)
               (every? (fn [[role end]] (or (empty? (get step role)) (boxes end)))
                       (map vector (reactions/endpoint-roles arrow) ends)))
    {:error "Assign a molecule before fitting the arrow"}
    (let [step (assoc step :follow-participants? true)
          rows (condition-rows document #{id} #{})
          {:keys [arrow error] :as fit} (arrow-between document boxes source product arrow
                                                       (participant-endpoints boxes arrow ends)
                                                       {:carried-objects (condition-object-ids rows)
                                                        :obstacle-boxes (participant-boxes document)})]
      (cond
        error (select-keys fit [:error :artwork])
        (not= ends (end-molecules boxes step arrow)) {:error "Leave more space from the other molecules in the step"}
        :else {:document (follow-step-arrow document (assoc-in document path step) id arrow rows)}))))

(defn prepare-step-edit
  ([document id] (prepare-step-edit document id :insert-intermediate))
  ([document id operation]
   (let [unlink? (= operation :unlink-participant)
         target (or (reaction-end document id :from) (when unlink? (reaction-end document id :to)))]
     (when-not (and target (reactions/unlinkable-step document id)
                    (or unlink? (reactions/single-participant-arrow document (:step target))))
       (throw (ex-info "Choose a linked step with its own reaction arrow" {})))
     target)))

(defn- separate-step-pluses [document boxes step arrow]
  (let [reactants (reactions/molecule-sets step :reactants)]
    (reduce (fn [lanes id]
              (let [plus (get-in document [:objects id])
                    point (when (reactions/plus-sign? plus) (v/box-center (drawing/bounds document [] [id])))
                    [[molecule]] (when point (separator-pair boxes step arrow point))]
                (if molecule
                  (update lanes (if (reactants molecule) :reactants :products) conj id)
                  (reduced nil))))
            {:reactants [] :products []} (:pluses step))))

(defn removable-participants [step]
  (let [participants (into {} (for [role m/reaction-molecule-roles, atoms (step role)]
                                [(set atoms) role]))]
    (if (< 1 (count participants)) participants {})))

(defn- participant-in [participants picked]
  (or (some #{picked} participants)
      (when (seq picked)
        (let [[owner other] (filter #(set/subset? picked %) participants)]
          (when-not other owner)))))

(defn replacement-sources [{:keys [step role layout]}]
  (select-keys (:boxes @layout) (reactions/molecule-sets step role)))

(defn replacement-target [document {:keys [step role path] :as target} picked]
  (when-let [participant (participant-in (reactions/molecule-sets step role) picked)]
    (assoc target :participant participant
           :participant-steps (delay (participant-step-paths document (second path) participant)))))

(defn unlink-participant [document {:keys [arrow step path layout] :as target} picked]
  (let [{:keys [boxes ends]} @layout
        participants (removable-participants step)
        molecule (participant-in (keys participants) picked)
        box (boxes molecule)
        role (participants molecule)]
    (if-not (and box role)
      {:molecule-box (or box (boxes picked))
       :error (if (seq participants) "Choose a reactant or product assigned to this step"
                  "Keep at least one reactant or product in the step")}
      (let [detached (into {} (keep (fn [[id {:keys [pair box]}]] (when (some #{molecule} pair) [id box])))
                           (step-separators document boxes step arrow))
            revised (-> step (update role #(filterv (fn [atoms] (not= molecule (set atoms))) %))
                        (update :pluses #(filterv (complement detached) %)))
            roles (reactions/atom-roles revised)
            revised (reactions/update-maps revised #(filterv (partial reactions/valid-pair? roles) %))
            open-end? (empty? (revised role))
            refit (when (and (:follow-participants? step) (not open-end?))
                    (let [next-ends (end-molecules boxes revised arrow)]
                      (when (not= next-ends ends)
                        (fit-reaction-step document (assoc target :step revised) boxes next-ends))))
            manual? (boolean (:error refit))]
        {:document (or (:document refit)
                       (assoc-in document path (cond-> revised
                                                 manual? (dissoc :follow-participants?)
                                                 open-end? (assoc :detached-participant {:role role :atoms (vec (sort molecule))}))))
         :role role :molecule-box box :detached-boxes detached :manual? manual? :open-end? open-end?
         :selection #{[:objects (:id target)]}}))))

(defn- intermediate-map-notice [carried unresolved]
  (cond
    (pos? carried) (str carried (if (= carried 1) " atom pair carried through as a suggestion" " atom pairs carried through as suggestions")
                        (when (pos? unresolved) (str " · " unresolved " to remap")))
    (pos? unresolved) (str unresolved (if (= unresolved 1) " atom pair to remap" " atom pairs to remap"))))

(defn- map-split-steps [document original upstream-path downstream-path]
  (if-let [{:keys [upstream downstream unresolved]}
           (mapping/through-intermediate document original (get-in document upstream-path) (get-in document downstream-path))]
    {:document (cond-> document
                 (seq upstream) (-> (update-in upstream-path assoc :atom-map upstream :auto-map upstream)
                                    (update-in downstream-path assoc :atom-map downstream :auto-map downstream)))
     :mapping-notice (intermediate-map-notice (count upstream) unresolved)}
    {:document document}))

(defn insert-intermediate [document {:keys [id arrow step path layout] :as target} molecule]
  (let [{:keys [boxes ends]} @layout
        box (boxes molecule)
        pluses (when box (separate-step-pluses document boxes step arrow))]
    (merge {:molecule-box box}
           (cond
             (not (every? boxes (conj ends molecule)))
             {:error "Choose a molecule and a step with a reactant and product"}
             (some molecule (m/step-atoms step))
             {:error "This molecule already has a role in the step"}
             (nil? pluses)
             {:error "Place each linked plus sign between molecules on the same side first"}
             :else
             (let [[scheme index] (subvec path 1)
                   steps (get-in document [:schemes scheme])
                   retro? (reactions/retrosynthetic? arrow)
                   first-ends (assoc ends (if retro? 0 1) molecule)
                   next-ends (assoc ends (if retro? 1 0) molecule)
                   intermediate [(vec (sort molecule))]
                   new-id (m/next-id document)
                   new-arrow (select-keys arrow [:kind :from :to :arc :control :control2 :beziers :outer-controls
                                                :arrow-type :head :tail :head-type :line-type :dash-starts :no-go :no-go-size
                                                :shaft-spacing :equilibrium-ratio :reflected-shafts? :equilibrium-head-profile :style])
                   upstream (-> step (assoc :products intermediate :pluses (:reactants pluses))
                                (reactions/update-maps (constantly [])))
                   downstream {:arrows [new-id] :reactants intermediate :products (:products step)
                               :pluses (:products pluses) :follow-participants? true}
                   revised (into (conj (subvec steps 0 index) upstream downstream) (subvec steps (inc index)))
                   [planned _] (reactions/save-scheme (assoc-in document [:objects new-id] new-arrow) scheme revised)
                   next-path [:schemes scheme (inc index)]
                   next-target {:id new-id :arrow new-arrow :path next-path :step (get-in planned next-path)}
                   {next-doc :document next-error :error next-artwork :artwork}
                   (fit-reaction-step planned next-target boxes next-ends)]
               (if next-error {:error next-error :obstructing-artwork next-artwork}
                 (let [{first-doc :document first-error :error first-artwork :artwork}
                       (fit-reaction-step next-doc (assoc target :step upstream) boxes first-ends)]
                   (cond
                     first-error {:error first-error :obstructing-artwork first-artwork}
                     (and (not (identical? (:nodes document) (:nodes first-doc)))
                          (arrow-obstructed? first-doc (participant-boxes first-doc)
                                             (first next-ends) (second next-ends) (get-in first-doc [:objects new-id])))
                     {:error "A linked reagent would cross the new arrow"}
                     :else (assoc (map-split-steps first-doc step path next-path)
                                  :arrow new-id :selection #{[:objects id] [:objects new-id]})))))))))

(defn refit-reaction-arrow [document id]
  (when-let [{:keys [layout] :as target} (or (reaction-end document id :from) (reaction-end document id :to))]
    (let [{:keys [boxes ends]} @layout]
      (fit-reaction-step document target boxes ends))))

(defn- participant-highlight [boxes role atoms]
  (when-let [box (boxes atoms)]
    {:kind ({:reactants :reactant :products :product} role) :item atoms :box box}))

(defn- participant-highlights [boxes arrow ends]
  (into [] (keep (fn [[role atoms]] (participant-highlight boxes role atoms)))
        (map vector (reactions/endpoint-roles arrow) ends)))

(defn- replacement-highlights [boxes arrow ends role replacement]
  (let [highlights (participant-highlights boxes arrow ends)]
    (if-let [extra (when-not (some #{replacement} ends) (participant-highlight boxes role replacement))]
      (conj highlights extra)
      highlights)))

(defn- replace-step-participant [step previous replacement]
  (let [replace (fn [atoms] (if (= previous (set atoms)) (vec (sort replacement)) atoms))
        step (reduce #(update %1 %2 (partial mapv replace)) step m/reaction-molecule-roles)
        roles (reactions/atom-roles step)]
    (reactions/update-maps step #(filterv (partial reactions/valid-pair? roles) %))))

(defn- reconnect-step [document {:keys [arrow step path] :as target} boxes ends previous replacement]
  (if (some replacement (m/step-atoms step))
    {:error "This molecule already has a role in the step"}
    (let [replace #(if (= previous %) replacement %)
          next-step (replace-step-participant step previous replacement)
          ;; A co-reactant can become the nearest participant to this arrow.
          next-ends (if (some #{previous} ends) (mapv replace ends)
                        (end-molecules boxes next-step arrow))
          {updated :document error :error :as fit}
          (cond
            (not= ends next-ends) (fit-reaction-step document (assoc target :step next-step) boxes next-ends)
            (arrow-obstructed? document
                               (filter #(set/subset? (key %) replacement) (participant-boxes document))
                               (first ends) (second ends) arrow)
            {:error "The replacement would cross a reaction arrow"}
            :else {:document (assoc-in document path next-step)})]
      (if error
        fit
        (let [shifted (when (seq (:pluses step))
                        (follow-separators document {:document updated} step arrow boxes boxes (fn [atoms _] (replace atoms)) #{}))]
          (if (:separator-blocked? shifted)
            (if-let [artwork (seq (:separator-artwork shifted))]
              {:error "Foreground artwork blocks the linked plus sign" :artwork artwork}
              {:error "Leave more space for the linked plus sign"})
            (let [role (some #(when (contains? (reactions/molecule-sets next-step %) replacement) %)
                             m/reaction-molecule-roles)]
              {:document (:document shifted updated)
               :cleared-pairs (- (count (reactions/mapped-pairs step)) (count (reactions/mapped-pairs next-step)))
               :highlights (replacement-highlights boxes arrow next-ends role replacement)})))))))

(defn- reconnect-route [document paths previous replacement]
  (let [arrow-uses (frequencies (mapcat :arrows (mapcat val (:schemes document))))]
    (reduce (fn [{current :document :keys [highlights cleared-pairs]} path]
              (let [step (get-in current path)
                    id (reactions/participant-arrow current step)
                    arrow (get-in current [:objects id])
                    boxes (step-participant-boxes current step (participant-boxes current))
                    boxes (with-participant-boxes current boxes [replacement])
                    target {:path path :step step :id id :arrow arrow}
                    result (if (= 1 (arrow-uses id))
                             (reconnect-step current target boxes (end-molecules boxes step arrow) previous replacement)
                             {:error "Each affected step needs its own reaction arrow"})]
                (if (:error result)
                  (reduced (select-keys result [:error :artwork]))
                  (-> result
                      (update :highlights #(into highlights %))
                      (update :cleared-pairs + cleared-pairs)))))
            {:document document :highlights [] :cleared-pairs 0} paths)))

(defn replacement-map-notice [count]
  (when (and count (pos? count))
    (str count (if (= count 1) " atom pair will be cleared" " atom pairs will be cleared"))))

(defn retarget-end [document {:keys [index arrow step role path layout participant participant-steps] :as target} picked & [scope]]
  (let [{:keys [boxes ends]} @layout
        endpoint? (or (nil? participant) (= participant (ends index)))
        previous (or participant (ends index))
        replacement (if (and (seq picked) (set/subset? picked previous))
                      previous
                      (reactions/participant-for-pick document picked (get-in document (pop path))))
        boxes (with-participant-boxes document boxes [replacement])
        next-ends (if endpoint? (assoc ends index replacement) ends)
        paths (when (= scope :route) @participant-steps)
        result {:document document :highlights (replacement-highlights boxes arrow next-ends role replacement)}]
    (cond
      (not (and (boxes previous) (boxes replacement)))
      (assoc result :error "Choose a molecule to reconnect the arrow")

      (= previous replacement)
      (if (or (not endpoint?) (:follow-participants? step))
        (assoc result :unchanged? true)
        (merge result (fit-reaction-step document target boxes ends) {:rejoining? true}))

      (next paths)
      (let [updated (reconnect-route document paths previous replacement)]
        (if-let [error (:error updated)]
          (merge result updated {:error (str "Could not reconnect the route. " error)})
          (assoc updated :route-count (count paths)
                 :highlights (vec (vals (into {} (map (juxt :item identity)) (:highlights updated)))))))

      :else (merge result (reconnect-step document target boxes ends previous replacement)))))

(defn- snapped-ends [participants origin axis lane-fraction split-gap? gap]
  (let [normal (arrows/normal axis)
        height #(v/inner-product normal (v/displacement origin %))
        boxes (mapv #(padded-box % gap) participants)
        spans (mapv (fn [box]
                      (let [middle (height (v/box-center box))
                            radius (box-radius box normal)]
                        [(- middle radius) (+ middle radius)]))
                    boxes)
        low (apply max (map first spans))
        high (apply min (map second spans))
        ;; Only the nearest angle can split a cross-track gap between distant molecules.
        lane (if (<= low high)
               (let [centre (max low (min 0 high))
                     limit (if (neg? lane-fraction) low high)]
                 (+ centre (* (abs lane-fraction) (- limit centre))))
               (when (and split-gap? (zero? lane-fraction)) (/ (+ low high) 2)))]
    (when lane
      (let [point (v/translate origin (v/scale normal lane))
            ends (mapv (fn [box end direction]
                         (or (edge-on-axis point axis box 0 end)
                             (when split-gap?
                               (let [nearest (juxt #(abs (- lane (height %)))
                                                   #(* direction (v/inner-product axis (v/displacement origin %))))
                                     corner (first (sort-by nearest (v/box-corners box)))]
                                 (v/translate corner (v/scale normal (- lane (height corner))))))))
                       boxes [second first] [-1 1])]
        (when (every? some? ends) ends)))))

(defn- neighbouring-axes [axis chord]
  (->> [arrows/angle-step (- arrows/angle-step)]
       (map #(v/rotate-degrees axis %))
       (sort-by #(- (v/inner-product chord %)))))

(defn- fit-snapped-reaction-arrow [document boxes arrow source product clearance]
  (let [participants (mapv boxes [source product])
        [from to] (mapv v/box-center participants)
        chord (v/displacement from to)
        axis (v/normalize (arrows/snap-direction chord) 1)
        origin (curves/interpolate from to 0.5)
        attempt (fn [axis split-gap? fraction]
                  (when-let [ends (fit-ends document arrow axis #(snapped-ends participants origin axis fraction split-gap? %))]
                    (check-arrow-fit document boxes source product (fit-arrow arrow ends) clearance)))
        clear-lane (fn [axis split-gap? fractions]
                     (some (fn [fraction]
                             (let [candidate (attempt axis split-gap? fraction)]
                               (when (:arrow candidate) candidate)))
                           fractions))
        other-lanes [-0.33 0.33 -0.67 0.67 -1 1]
        distinct-centres? (not= from to)
        preferred (when distinct-centres? (attempt axis true 0))
        ;; A short centre lane may have a longer path near the edge of each molecule.
        alternate (when (and distinct-centres? (nil? (:arrow preferred)))
                    (or (clear-lane axis true other-lanes)
                        (some #(clear-lane % false (cons 0 other-lanes)) (neighbouring-axes axis chord))))]
    (assoc (or alternate preferred (check-arrow-fit document boxes source product nil clearance))
           :angle-snap? true)))

(defn fit-open-reaction-arrow [document boxes arrow source product snap-angle? & [clearance]]
  (let [[from to :as points] (participant-endpoints boxes arrow [source product])
        fixed (if source to from)
        box (boxes (or source product))
        snapped (when (and box snap-angle? (not= from to))
                  (let [chord (v/displacement from to)
                        axis (v/normalize (arrows/snap-direction chord) 1)
                        attempt (fn [axis]
                                  (let [clip (fn [gap]
                                               (when-let [end (edge-on-axis fixed axis box gap (if source second first))]
                                                 (if source [end fixed] [fixed end])))]
                                    (when-let [ends (fit-ends document arrow axis clip)]
                                      (check-arrow-fit document boxes source product (fit-arrow arrow ends) clearance))))
                        preferred (attempt axis)]
                    (if (:arrow preferred)
                      preferred
                      (or (some (fn [axis]
                                  (let [alternate (attempt axis)]
                                    (when (:arrow alternate) alternate)))
                                (neighbouring-axes axis chord))
                          preferred))))]
    ;; If the nearest ray misses and its neighbours offer no clear fit, follow at the free angle.
    (if snapped
      (assoc snapped :angle-snap? true)
      (arrow-between document boxes source product arrow points clearance))))

(defn- arrow-for-moved-participants [document boxes {:keys [arrow source product offsets retargeted?]} snap-angle? clearance]
  (let [offset (first offsets)]
    (cond
      (not (and source product))
      (fit-open-reaction-arrow document boxes arrow source product snap-angle? clearance)

      (and (not retargeted?) (every? #(< (v/distance-squared offset %) 1e-16) (rest offsets)))
      (let [updated (m/transform-object arrow #(v/translate % offset))]
        (check-arrow-fit document boxes source product updated clearance))

      (not (and (boxes source) (boxes product))) nil

      (not snap-angle?)
      (arrow-between document boxes source product arrow (mapv (comp v/box-center boxes) [source product]) clearance)

      :else
      (fit-snapped-reaction-arrow document boxes arrow source product clearance))))

(defn- first-new-arrow-crossing [ids ink contacts]
  (some (fn [id]
          (when-let [arrow (ink id)]
            (when-let [other (->> (drawing/paint-contacts (:ink arrow) (dissoc ink id))
                                  (remove (contacts id))
                                  sort first)]
              [id other])))
        ids))

(defn- separate-following-arrows [document fits plans original-ink contacts fit]
  (let [ids (sort (keys plans))
        obstacle #(drawing/arrow-obstacle document (:arrow %))]
    (loop [fits fits
           ink (into {} (keep (fn [[id pose]] (when-let [part (obstacle pose)] [id part]))) fits)]
      (if-let [[first-id second-id] (first-new-arrow-crossing ids ink contacts)]
        ;; Give either shaft a chance to use another lane or neighbouring angle.
        (if-let [[id pose] (some (fn [id]
                                  (let [pose (fit (plans id) (dissoc ink id))]
                                    (when (:arrow pose) [id pose])))
                                [second-id first-id])]
          (recur (assoc fits id pose) (assoc ink id (obstacle pose)))
          ;; Prefer keeping the first shaft only if it can clear the other's old pose.
          (let [keep-first? (:arrow (fit (plans first-id) (select-keys original-ink [second-id])))
                [kept parked] (if keep-first? [first-id second-id] [second-id first-id])]
            (update fits parked assoc :arrow nil :crossing? true :artwork #{kept})))
        fits))))

(defn- following-arrow-fits [before document plans fit]
  (let [original-ink (drawing/arrow-obstacles before)
        refitting (set (map :id plans))
        contacts (into {} (map (fn [{:keys [id arrow]}]
                                 [id (drawing/paint-contacts (drawing/arrow-paint-regions before arrow)
                                                     (dissoc original-ink id))])) plans)
        same-style? (= (:style before) (:style document))
        stationary (into {} (keep (fn [[id arrow]]
                                    (when (and (not (refitting id)) (= :arrow (:kind arrow)))
                                      (when-let [ink (if (and same-style? (= arrow (get-in before [:objects id])))
                                                       (original-ink id)
                                                       (drawing/arrow-obstacle document arrow))]
                                        [id ink]))))
                         (:objects document))
        parked? (fn [fits {:keys [id arrow]}]
                  (let [updated (get-in fits [id :arrow])]
                    (or (nil? updated) (= arrow updated))))]
    (loop [plans plans, stationary stationary, settled {}]
      (let [captions (into #{} (mapcat :captions) plans)
            reagents (into #{} (comp (mapcat :rows) cat (keep (fn [[kind id]] (when (= :nodes kind) id)))) plans)
            propose (fn [{:keys [id carried] :as plan} other-arrows]
                      (fit plan {:carried-objects (into captions carried)
                                 :carried-atoms reagents
                                 :stationary-arrows (apply dissoc (into stationary other-arrows) (contacts id))}))
            candidates (into {} (map (fn [plan] [(:id plan) (propose plan nil)])) plans)
            fits (if (and (next plans) (not-any? (partial parked? candidates) plans))
                   (separate-following-arrows document candidates (into {} (map (juxt :id identity)) plans)
                                              original-ink contacts propose)
                   candidates)
            [parked pending] ((juxt filter remove) (partial parked? fits) plans)
            parked-ids (map :id parked)]
        ;; Treat future positions as provisional. A step that keeps its old
        ;; shaft also keeps its old conditions in the clearance check.
        (if (and (seq parked) (seq pending))
          (recur pending (into stationary (select-keys original-ink parked-ids))
                 (into settled (select-keys fits parked-ids)))
          (into settled fits))))))

(defn- place-following-arrows [before document plans fits]
  (let [motions (mapv (fn [{:keys [id arrow rows] :as plan}]
                        (let [updated (or (get-in fits [id :arrow]) arrow)]
                          (assoc plan :updated updated :motion (condition-motion before document id updated rows)))) plans)
        translated (reduce (fn [doc {:keys [id arrow updated motion]}]
                             (if (= arrow updated) doc (move-arrow before doc id updated motion)))
                           document motions)
        reagents (reduce (fn [doc {:keys [id motion]}] (fit-carried-reagents before doc id (:rows motion)))
                         translated (sort-by :id motions))
        local (reduce (fn [doc {:keys [id motion]}] (fit-local-conditions before doc id motion)) reagents motions)
        ;; Every caption sees the other shafts and reagents at their fitted positions.
        placed (reduce (fn [doc {:keys [id motion]}]
                         (fit-carried-captions before doc id (carried-captions before doc (:rows motion))))
                       local motions)]
    (reduce-kv (fn [result id {:keys [arrow artwork angle-snap? crossing?]}]
              (cond-> result
                angle-snap? (assoc :angle-snap? true)
                (or crossing? (and (nil? arrow) (some #(= :arrow (get-in document [:objects % :kind])) artwork)))
                (assoc :arrow-crossing? true)
                (nil? arrow) (-> (assoc :blocked? true)
                                 (update :blocked-arrows (fnil conj #{}) id))
                (seq artwork) (-> (assoc :covered-arrow? true)
                                  (update :arrow-artwork (fnil into #{}) artwork))))
            {:document placed} fits)))

(declare refit-stationary-arrow)

(defn reflow-participants [before document selection & [snap-angle?]]
  (let [steps (for [[scheme steps] (:schemes before)
                    [index {:keys [follow-participants?] :as step}] (map-indexed vector steps)
                    :when follow-participants?
                    :let [id (reactions/participant-arrow before step)] :when id]
                {:id id :path [:schemes scheme index] :step step
                 :atoms (apply set/union (reactions/atom-roles step))})]
    (if (seq steps)
      (let [selected (if (seq selection) (set selection) (m/all-items before))
            selected-atoms (m/selection-nodes before selected)
            moved (fn [id] (v/displacement (get-in before [:nodes id :pos]) (get-in document [:nodes id :pos])))
            before-boxes (delay (participant-boxes before))
            boxes (delay (participant-boxes document))
            ;; A fragment with a fixed atom is reshaped in place. Its overall
            ;; bounding box can change even when the shaft's corridor is clear.
            translated-atoms (delay (into #{} (comp (filter #(every? selected-atoms %))
                                                    (filter #(every? (fn [id] (not= [0 0] (moved id))) %))
                                                    cat)
                                          (keys @before-boxes)))
            affected (vec (for [{:keys [id step atoms] :as entry} steps
                                :let [item [:objects id]
                                      arrow (get-in before item)
                                      updated (get-in document item)
                                      assigned-ends (keep (fn [[end role]] (when (seq (get step role)) end))
                                                          (map vector [:from :to] (reactions/endpoint-roles arrow)))
                                      independent? (and (selected item) (not (every? selected-atoms atoms))
                                                        (some #(not= (arrow %) (updated %)) assigned-ends))]
                                :when (or independent?
                                          (and (some selected-atoms atoms) (every? (:nodes document) atoms)
                                               (some #(not= [0 0] (moved %)) atoms)))]
                            (assoc entry :arrow arrow :independent? independent?
                                   :reshape? (not-any? @translated-atoms atoms)
                                   :before-boxes (step-participant-boxes before step @before-boxes)
                                   :boxes (step-participant-boxes document step @boxes))))
            plans (vec (for [{:keys [id arrow step independent? before-boxes boxes reshape?] :as entry} affected
                             :when (and (not independent?) (not (selected [:objects id])))
                             :let [{:keys [ends retargeted? reordered-pairs]}
                                   (if reshape?
                                     {:ends (end-molecules before-boxes step arrow before)}
                                     (moved-step-layout before-boxes boxes step arrow))
                                   [source product] ends]
                             :when (or source product)
                             :let [rows (existing-condition-rows document (condition-rows before #{id} selected))]]
                         (assoc entry :source source :product product :offsets (mapv moved (set/union source product))
                                :retargeted? retargeted? :reordered-pairs reordered-pairs
                                :moving-separators (reordered-separators before document step arrow before-boxes selected reordered-pairs)
                                :rows rows :carried (condition-object-ids rows)
                                :captions (carried-captions before document rows))))
            gaps (into {} (map (juxt :id :reordered-pairs)) plans)
            moving (into #{} (mapcat :moving-separators) plans)
            follow (fn [result {:keys [id path step arrow independent? before-boxes boxes reshape?]}]
                     (cond independent? (update-in result (into [:document] path) dissoc :follow-participants?)
                           (seq (:pluses step)) (follow-separators before result step arrow before-boxes boxes
                                                                  (fn [atoms _] atoms) selected
                                                                  {:ink-edit? reshape? :reordered-pairs (gaps id)})
                           :else result))]
        (loop [parked #{}]
          (let [pending (if (seq moving)
                          (mapv (fn [{:keys [moving-separators] :as plan}]
                                  (update plan :carried into (remove parked moving-separators))) plans)
                          plans)
                parked-ink (into {} (keep (fn [id]
                                            (let [mark (get-in document [:objects id])]
                                              (when (= :plus (:kind mark))
                                                [id (drawing/painted-obstacle (drawing/plus-paint-regions document mark))])))) parked)
                fits (when (seq pending)
                       (following-arrow-fits before document pending
                         (fn [{:keys [source product reshape?] :as plan} clearance]
                           (let [clearance (-> clearance (assoc :obstacle-boxes @boxes)
                                               (update :stationary-arrows into parked-ink))]
                             (if reshape?
                               (refit-stationary-arrow before document @before-boxes @boxes
                                 (assoc plan :ink-only? true :old-source source :old-product product
                                        :old-boxes (mapv (:before-boxes plan) [source product]))
                                 clearance)
                               (arrow-for-moved-participants document (:boxes plan) plan snap-angle? clearance))))))
                placed (reduce follow (place-following-arrows before document pending fits) affected)
                blocked (set/intersection moving (:blocked-separators placed))]
            ;; Imported plus signs can be captions. Include any that could not move in the shaft's clearance.
            (if (some #(not (parked %)) blocked)
              (recur (into parked blocked))
              (dissoc placed :blocked-separators)))))
      {:document document})))

(defn follow-participants [before document selection]
  (:document (reflow-participants before document selection)))

(defn- clip-shaft-ink [document {:keys [origin axis] :as frame} participants]
  (when-let [[left right] (lane-ink-edges document frame participants)]
    (fn [gap]
      (mapv #(v/translate origin (v/scale axis %)) [(+ left gap) (- right gap)]))))

(defn- resized-arrow [before document boxes
                      {:keys [source product old-source old-product old-boxes arrow ink-only?]} clearance]
  (let [unit (get-in document [:style :bond-length])
        gap (* 0.5 unit)
        {:keys [from to]} arrow
        axis (v/normalize (v/displacement from to) 1)
        current-boxes [(boxes source) (boxes product)]
        clip (fn [[a b] padding]
               (when (and a b)
                 (let [start (edge-on-axis from axis a padding second)
                       end (edge-on-axis from axis b padding first)]
                   (when (and start end) [start end]))))
        previous-ink (when (and ink-only? (not (curved-path? arrow)))
                       (clip-shaft-ink before (arrow-frame before arrow) [old-source old-product]))
        current-ink (when previous-ink (clip-shaft-ink document (arrow-frame document arrow) [source product]))
        width (:line-width (drawing/style document arrow))
        different-lane? (fn [ink boxes]
                          (let [rectangle (clip boxes gap)]
                            (or (nil? rectangle) (some #(> % width) (map v/distance (ink gap) rectangle)))))
        ;; Keep the established clearance when the difference is just the
        ;; painted edge of a bond. Use the local corridor for real overhangs.
        use-ink? (and current-ink (or (different-lane? previous-ink old-boxes)
                                      (different-lane? current-ink current-boxes)))
        previous-clip (if use-ink? previous-ink (partial clip old-boxes))
        current-clip (if use-ink? current-ink (partial clip current-boxes))
        [old-a old-b] (previous-clip gap)
        [new-a new-b] (current-clip gap)]
    (if (and old-a new-a)
      ;; Preserve the previous clearances unless one of the arrangements needs a compact arrow.
      (let [relative [(v/translate from (v/displacement old-a new-a))
                      (v/translate to (v/displacement old-b new-b))]
            preferred? (and (>= (shaft-length axis [old-a old-b]) (- unit 1e-8))
                            (>= (shaft-length axis relative) (- unit 1e-8)))
            ends (cond
                   (and ink-only? (= [old-a old-b] [new-a new-b])) [from to]
                   preferred? relative
                   :else (fit-ends document arrow axis current-clip))
            updated (when ends (fit-arrow arrow ends))]
        (check-arrow-fit document boxes source product updated clearance))
      (arrow-between document boxes source product arrow (participant-endpoints boxes arrow [source product]) clearance))))

(defn- arrow-molecule-contacts [document boxes arrow]
  (let [contacts (molecular-contacts document boxes (drawing/style document arrow))]
    #(contacts (vec (drawing/arrow-paint-regions document %)))))

(defn- arrow-gained-contact? [before document old-boxes boxes arrow]
  (let [existing ((arrow-molecule-contacts before old-boxes arrow) arrow)
        contacts ((arrow-molecule-contacts document boxes arrow) arrow)]
    (some (complement existing) contacts)))

(defn- inset-arrow [document arrow balances fit]
  (let [{:keys [from to]} arrow
        chord (v/displacement from to)
        length (v/len chord)
        available (- length (:minimum-length (shaft-clearance document arrow)))]
    (when (and (pos? available) (seq balances))
      (let [axis (v/scale chord (/ 1 length))
            attempt (fn [[start finish] inset]
                      (let [ends [(v/translate from (v/scale axis (* start inset)))
                                  (v/translate to (v/scale axis (* (- finish) inset)))]
                            result (fit (fit-arrow arrow ends))]
                        (when (:arrow result) result)))
            step (/ available 8)
            ;; Find the first clear interval, then refine the actual fit at the
            ;; edited end. A clear interval need not extend to the shortest arrow.
            [distance balance fitted] (first (for [i (range 1 9), balance balances
                                                   :let [distance (* i step)
                                                         result (attempt balance distance)]
                                                   :when result]
                                               [distance balance result]))]
        (when fitted
          (loop [low (- distance step), high distance, fitted fitted]
            (if (< (- high low) 0.05) fitted
              (let [middle (/ (+ low high) 2)]
                (if-let [closer (attempt balance middle)]
                  (recur low middle closer)
                  (recur middle high fitted))))))))))

(defn- refit-stationary-arrow [before document previous-boxes boxes {:keys [arrow source product] :as plan} clearance]
  (let [existing ((arrow-molecule-contacts before previous-boxes arrow) arrow)
        contacts (arrow-molecule-contacts document (stationary-molecule-boxes boxes (:carried-atoms clearance)) arrow)
        new-contacts #(set/difference (contacts %) existing)
        clearance (assoc clearance :molecule-obstructed? (comp seq new-contacts))
        fit #(check-arrow-fit document boxes source product % clearance)
        original (fit arrow)]
    (if (:arrow original) original
      (let [blocking (into #{} (map first) (new-contacts arrow))
            blocked? (fn [participant] (some #(set/subset? % participant) blocking))
            balances (cond
                       (and (blocked? source) (blocked? product)) [[0.5 0.5] [1 0] [0 1]]
                       (blocked? source) [[1 0]]
                       (blocked? product) [[0 1]])
            fitted (or (inset-arrow document arrow balances fit)
                       (resized-arrow before document (:boxes plan) plan clearance))]
        (if (:arrow fitted) fitted original)))))

(defn- reconnected-atoms [before after]
  (when-not (identical? before after)
    (into #{}
          (mapcat (fn [id]
                    (let [old (:nodes (before id))
                          new (:nodes (after id))]
                      (when (not= old new) (concat old new)))))
          (into (set (keys before)) (keys after)))))

(defn reflow-edited-participants [before document & [transferred-atoms]]
  (if (and (seq (:schemes before))
           (not (every? #(identical? (before %) (document %)) [:nodes :bonds :style])))
    (let [previous-boxes (delay (participant-boxes before))
          boxes (delay (participant-boxes document))
          edited (delay (drawing/changed-components document before))
          restyled? (not= (:style before) (:style document))
          stationary? #(= (get-in before [:nodes % :pos]) (get-in document [:nodes % :pos]))
          same-bonds? (identical? (:bonds before) (:bonds document))
          bond-only? (and (not same-bonds?) (not restyled?) (identical? (:nodes before) (:nodes document)))
          reconnected (delay (reconnected-atoms (:bonds before) (:bonds document)))
          transferred (or transferred-atoms #{})
          ;; A construction preview can still hold its old role vectors.
          ;; Read the provisional participants after the same reconciliation
          ;; used when committing the bond edit.
          schemes (:schemes (if (or (seq @reconnected) (not= (count (:nodes before)) (count (:nodes document))))
                              (m/reconcile-schemes document before)
                              document))
          stationary-geometry? #(and (every? stationary? %)
                                     (not-any? (fn [atom] (contains? @reconnected atom)) %))
          plans (for [[scheme steps] schemes
                        step steps :when (:follow-participants? step)
                        :let [id (reactions/participant-arrow document step)
                              old (some #(when (= (:id step) (:id %)) %) (get-in before [:schemes scheme]))
                              arrow (get-in before [:objects id])]
                        :when (and id (:follow-participants? old)
                                   (= id (reactions/participant-arrow before old))
                                   (= arrow (get-in document [:objects id])))
                        :let [old-lanes (lane-molecules old arrow)
                              old-molecules (mapcat identity old-lanes)
                              old-atoms (mapcat identity old-molecules)
                              ;; Bond order, placement and width change ink without moving a participant.
                              stationary-ink? (and (or same-bonds? bond-only?) (or restyled? (some @edited old-atoms))
                                                   (stationary-geometry? old-atoms))
                              separator-ink? (and stationary-ink? (seq (:pluses old)))
                              lanes (mapv set (lane-molecules step arrow))
                              membership (into {} (for [lane lanes, participant lane, atom participant] [atom participant]))
                              old-pieces (fn [atoms]
                                           (into #{} (comp (remove transferred) (keep membership)) atoms))
                              prior-boxes (step-participant-boxes before old @previous-boxes)
                              trial-boxes (step-participant-boxes document step @boxes)
                              current (fn [atoms point] (nearest-molecule trial-boxes (old-pieces atoms) point))
                              [old-source old-product] (end-molecules prior-boxes old arrow
                                                                    (when stationary-ink? before))
                              source (or (current old-source (:from arrow))
                                         (nearest-molecule trial-boxes (first lanes) (:from arrow)))
                              product (or (current old-product (:to arrow))
                                          (nearest-molecule trial-boxes (second lanes) (:to arrow)))
                              a (trial-boxes source)
                              b (trial-boxes product)
                              old-boxes [(prior-boxes old-source) (prior-boxes old-product)]
                              same-boxes? (= [a b] old-boxes)
                              stroke-only? (and bond-only? same-boxes?)
                              ink-only? (and (or (and a b) (curved-path? arrow))
                                             (or same-bonds? stroke-only?)
                                             (= [source product] [old-source old-product])
                                             (stationary-geometry? (concat source product)))
                              resizing? (or (not same-boxes?)
                                            (and ink-only?
                                                 (or restyled? (some @edited (concat source product)))))]
                        :when (and (or a b) (not= source product)
                                   (= (mapv some? [old-source old-product]) (mapv some? [a b]))
                                   (= lanes (mapv #(into #{} (mapcat old-pieces) %) old-lanes))
                                   (or resizing? separator-ink?
                                       (some (fn [molecule]
                                               (let [parts (old-pieces molecule)]
                                                 (or (not= 1 (count parts))
                                                     (not= (prior-boxes molecule) (trial-boxes (first parts))))))
                                             old-molecules)))
                        :let [rows (existing-condition-rows document (condition-rows before #{id} #{}))]]
                    {:id id :step old :arrow arrow :current current :rows rows
                     :boxes trial-boxes :before-boxes prior-boxes
                     :source source :product product :old-source old-source :old-product old-product
                     :old-boxes old-boxes :resizing? resizing? :ink-only? ink-only?
                     :stroke-only? stroke-only? :separator-ink? separator-ink?
                     :carried (condition-object-ids rows) :captions (carried-captions before document rows)})
          fits (when (seq plans)
                 (following-arrow-fits before document plans
                   (fn [{:keys [source product resizing? ink-only? stroke-only? separator-ink? arrow] :as plan} clearance]
                     (let [clearance (assoc clearance :obstacle-boxes @boxes)
                           fit (cond
                                 (and resizing? ink-only? (or stroke-only? (curved-path? arrow)))
                                 (refit-stationary-arrow before document @previous-boxes @boxes plan clearance)
                                 resizing? (resized-arrow before document (:boxes plan) plan clearance)
                                 (or (not (arrow-obstructed? document @boxes source product arrow (:carried-atoms clearance)))
                                     (and separator-ink?
                                          (not (arrow-gained-contact? before document @previous-boxes @boxes arrow))))
                                 {:arrow arrow})]
                       (if-let [resized (:arrow fit)]
                         (assoc fit :arrow
                                (reduce (fn [result end]
                                          (if (< (v/distance-squared (arrow end) (result end)) 1e-16)
                                            (assoc result end (arrow end)) result))
                                        resized [:from :to]))
                         fit)))))
          placed (place-following-arrows before document plans fits)]
      (reduce (fn [result {:keys [step arrow current separator-ink? before-boxes boxes]}]
                (if (seq (:pluses step))
                  (follow-separators before result step arrow before-boxes boxes current #{} {:ink-edit? separator-ink?})
                  result))
              placed plans))
    {:document document}))

(defn follow-edited-participants [before document & [transferred-atoms]]
  (:document (reflow-edited-participants before document transferred-atoms)))

(defn update-arrow [document id updated follow?]
  (let [arrow (get-in document [:objects id])
        selection #{[:objects id]}
        rows (when (and follow? (not= arrow updated)) (condition-rows document #{id} #{}))]
    (follow-participants document (follow-step-arrow document document id updated rows) selection)))

(defn- check-arrow-appearance! [document id updated allow-overlap?]
  (when (and (not allow-overlap?) (not= updated (get-in document [:objects id])))
    (when-let [blocked? (bend-clearance document id)]
      (when-let [obstacles (blocked? updated true)]
        (throw (ex-info (str "This arrow would cross " (mechanism-arrows/obstruction-description obstacles))
                        {:feature :reaction-arrow-clearance :arrow id :obstacles obstacles}))))))

(defn- touches-paint? [paint ink]
  (some #(drawing/ink-contact? % ink) paint))

(defn- clear-condition-ink [document items paint]
  (let [atoms (m/selection-nodes document items)
        bonds (keep (fn [[kind id]] (when (= kind :bonds) id)) items)
        ink (into (molecule-ink document atoms bonds)
                  (mapcat #(drawing/object-ink-regions document %))
                  (condition-object-ids [items]))]
    (remove (partial touches-paint? paint) ink)))

(defn- gained-condition-contact? [document id before after]
  (when-let [rows (seq (condition-rows document #{id} #{}))]
    (let [previous (drawing/arrow-paint-regions document before)
          proposed (drawing/arrow-paint-regions document after)]
      (some #(some (partial touches-paint? proposed) (clear-condition-ink document % previous)) rows))))

(defn- reverse-arrow-geometry [document id]
  (let [before (get-in document [:objects id])
        reversed (arrows/reverse-direction before)
        fitted (mechanism-arrows/refit-appearance document id reversed {:original-ends {:from :to :to :from}})]
    (assoc-in document [:objects id] fitted)))

(defn reverse-arrows [document ids & [steps]]
  (let [ids (set ids)
        updated (reduce reverse-arrow-geometry document (sort ids))
        rows (condition-row-plans document (or steps (mapcat val (:schemes document))) ids #{})]
    (reduce (fn [result {:keys [arrows items]}]
              ;; Compare the entire step after turning its arrows. The shaft
              ;; that gains contact supplies the normal for clearing the row.
              (let [old-paint (into [] (mapcat #(drawing/arrow-paint-regions document (get-in document [:objects %]))) arrows)
                    free-ink (clear-condition-ink document items old-paint)
                    shaft (when (seq free-ink)
                            (some (fn [id]
                                    (let [paint (drawing/arrow-paint-regions updated (get-in updated [:objects id]))]
                                      (when (some (partial touches-paint? paint) free-ink) id)))
                                  arrows))]
                (if shaft
                  (let [row [items]]
                    (fit-carried-captions document (fit-carried-reagents document result shaft row true) shaft
                                         (carried-captions document result row) true))
                  result)))
            updated rows)))

(defn reverse-arrow [document id]
  (reverse-arrows document [id]))

(defn update-arrow-appearance [document id updated & [{:keys [allow-overlap? clearance-base]}]]
  (let [before (get-in document [:objects id])
        fitted (mechanism-arrows/refit-appearance document id updated {:allow-overlap? allow-overlap?})]
    (check-arrow-appearance! (or clearance-base document) id fitted allow-overlap?)
    ;; The centreline did not move. Leave placed conditions where they are
    ;; unless the new stroke or head actually reaches their ink.
    (if (and (= (arrows/path before) (arrows/path fitted))
             (not (gained-condition-contact? document id before fitted)))
      (assoc-in document [:objects id] fitted)
      (update-arrow document id fitted true))))

(defn match-arrow-stroke [document ids sample-id options]
  (let [sample (get-in document [:objects sample-id])
        ids (remove #{sample-id} (distinct ids))
        fields [:color :line-width :bold-width :hash-spacing]
        sampled (select-keys (drawing/style document sample) fields)
        pattern (:line-type sample :solid)]
    (when-not (and (= :arrow (:kind sample)) (seq ids)
                   (every? #(= :arrow (get-in document [:objects % :kind])) ids))
      (throw (ex-info "Choose another arrow to sample its stroke settings" {})))
    (reduce (fn [placed id]
              (let [arrow (get-in placed [:objects id])
                    style (drawing/style placed arrow)
                    changes (into {} (remove (fn [[field value]] (= (style field) value))) sampled)
                    settings (cond-> (select-keys changes [:line-width])
                               (not= pattern (:line-type arrow :solid)) (assoc :line-type pattern))]
                (if (or (seq changes) (seq settings))
                  (let [updated (arrows/edit-appearance arrow style settings)]
                    (update-arrow-appearance placed id (update updated :style merge changes) options))
                  placed)))
            document ids)))

(defn arrow-type-options [document id]
  (let [arrow (get-in document [:objects id])
        linked (reactions/linked-step document id)
        shared-shaft? (some #(and (some #{id} (:arrows %)) (next (:arrows %)))
                            (mapcat val (:schemes document)))
        allowed (cond-> (if linked reactions/participant-arrow-types arrows/arrow-types)
                  shared-shaft? (disj :retrosynthetic)
                  (seq (:anchors arrow)) (disj :equilibrium :retrosynthetic))]
    (conj (if (and shared-shaft? (reactions/retrosynthetic? arrow)) #{} allowed) (:arrow-type arrow :normal))))

(defn set-arrow-type [document id type & [allow-overlap?]]
  (let [arrow (get-in document [:objects id])]
    (when-not (and (= :arrow (:kind arrow)) ((arrow-type-options document id) type))
      (throw (ex-info "This arrow style is unavailable for the current attachments or reaction step" {:arrow id})))
    (if (= type (:arrow-type arrow :normal))
      document
      (let [updated (arrows/with-type arrow type)
            reverse? (and (not= (reactions/retrosynthetic? arrow) (reactions/retrosynthetic? updated))
                          (reactions/linked-step document id))
            basis (if reverse? (assoc-in document [:objects id] (arrows/reverse-direction arrow)) document)
            updated (if reverse? (arrows/reverse-direction updated) updated)
            fitted (mechanism-arrows/refit-appearance basis id updated {:allow-overlap? allow-overlap?})]
        (check-arrow-appearance! document id fitted allow-overlap?)
        ;; Keep the reactant and product roles, and measure condition clearance from the same physical path.
        (update-arrow basis id fitted true)))))

(defn set-arrow-handle [document id handle point follow? & [allow-overlap?]]
  (let [arrow (get-in document [:objects id])
        updated (arrows/set-handle arrow handle point)
        fitted (mechanism-arrows/clear-fixed-end document arrow updated handle)]
    (when-not fitted
      (throw (ex-info "The arrow would cross its fixed attachment"
                      {:feature :mechanism-clearance :arrow id})))
    (when (and (not allow-overlap?)
               (or (reactions/linked-step document id)
                   (and (get-in fitted [:anchors :from]) (get-in fitted [:anchors :to]))))
      (mechanism-arrows/check-neighbouring-arrows! document id fitted))
    (update-arrow document id fitted follow?)))
