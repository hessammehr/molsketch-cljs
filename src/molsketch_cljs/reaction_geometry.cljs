(ns molsketch-cljs.reaction-geometry
  "Place reaction arrows and update linked artwork during edits."
  (:require [clojure.set :as set]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn participant [document item]
  (when-let [atom (first (m/selection-nodes document [item]))]
    (m/component document atom)))

(defn participant-boxes [document]
  (into {} (map (fn [atoms] [atoms (drawing/bounds document atoms [])])) (m/components document)))

(defn- padded-box [[l t r b] margin]
  (v/segment-box [[l t] [r b]] margin))

(defn- obstructed? [boxes source product from to margin]
  (some (fn [[atoms box]]
          (and (not (#{source product} atoms))
               (v/segment-intersects-box? from to (padded-box box margin))))
        boxes))

(defn- shaft-length [axis [from to]]
  (v/inner-product axis (v/displacement from to)))

(defn- fit-ends [document arrow axis clip]
  (let [unit (get-in document [:style :bond-length])
        gap (* 0.5 unit)]
    (when-let [preferred (clip gap)]
      (let [preferred-length (shaft-length axis preferred)]
        (if (>= preferred-length unit)
          preferred
          (let [{:keys [margin line-width bold-width head-length]} (arrows/head-style (drawing/style document arrow))
                width (if (= :bold (:line-type arrow)) bold-width line-width)
                head-count (count (remove #{:none} [(arrows/head-shape arrow) (arrows/tail-shape arrow)]))
                head-count (if (= :equilibrium (:arrow-type arrow)) (min 1 head-count) head-count)
                minimum (min unit (+ (* head-count head-length) (max (* 3 width) (* 0.22 unit))))]
            (when-let [tight (clip (min gap (+ margin width)))]
              (let [available (shaft-length axis tight)]
                (when (>= available minimum)
                  (if (<= available unit) tight
                    (let [fraction (/ (- available unit) (- available preferred-length))]
                      (mapv #(curves/interpolate %1 %2 fraction) tight preferred))))))))))))

(defn arrow-between [document boxes source product {:keys [from to] :as arrow}]
  (let [axis (v/normalize (v/displacement from to) 1)
        source-box (boxes source) product-box (boxes product)
        clip (fn [gap]
               (let [start (or (second (v/segment-box-interval from to (padded-box source-box gap))) 0)
                     end (or (first (v/segment-box-interval from to (padded-box product-box gap))) 1)]
                 [(curves/interpolate from to start) (curves/interpolate from to end)]))
        [tail head :as ends] (fit-ends document arrow axis clip)
        error (cond (not ends) "Leave more space between the molecules"
                    (obstructed? boxes source product tail head (* 0.25 (get-in document [:style :bond-length])))
                    "Another molecule is between the arrow ends")]
    {:error error :arrow (when-not error (assoc arrow :from tail :to head))}))

(defn- claims [step]
  (let [atoms (concat (mapcat identity (mapcat step m/reaction-molecule-roles))
                      (mapcat :atoms (mapcat step m/reaction-condition-roles)))]
    (concat (map #(vector :nodes %) atoms)
            (map #(vector :objects %) (m/step-objects step)))))

(defn- condition-items [document uses {:keys [atoms object]}]
  (let [items (cond
                (and (seq atoms) (every? (:nodes document) atoms)
                     (= (set atoms) (m/component document (first atoms))))
                (m/molecular-items document (set atoms))

                (and (#{:text :plus} (get-in document [:objects object :kind]))
                     (get-in document [:objects object :pos]))
                #{[:objects object]})]
    (when (every? #(or (= :bonds (first %)) (= 1 (uses %))) items)
      items)))

(defn- condition-rows [document arrow-ids excluded]
  (when (seq arrow-ids)
    (let [steps (mapcat val (:schemes document))
          moving (filter #(and (seq (:arrows %)) (every? arrow-ids (:arrows %))) steps)
          uses (frequencies (mapcat claims steps))]
      (for [step moving
            role m/reaction-condition-roles
            :let [entries (remove #(some excluded %) (keep (partial condition-items document uses) (get step role)))
                  allowed (into #{} cat entries)
                  items (into #{} cat (filter #(set/subset? (m/expand-selection document %) allowed) entries))]
            :when (seq items)]
        items))))

(defn with-conditions [document selection]
  (let [arrows (into #{} (keep (fn [[kind id]]
                                (when (and (= :objects kind) (= :arrow (get-in document [kind id :kind]))) id))) selection)]
    (into selection cat (condition-rows document arrows #{}))))

(defn- arrow-frame [document {:keys [from to] :as arrow}]
  (let [chord (v/displacement from to)
        length (v/len chord)]
    (when (> length 1e-8)
      (let [axis (v/scale chord (/ 1 length))
            normal (arrows/normal axis)
            local (fn [p] (let [offset (v/displacement from p)]
                            [(v/inner-product axis offset) (v/inner-product normal offset)]))
            style (drawing/style document arrow)
            heights (map second (arrows/bounds-points (m/transform-object arrow local) style))
            width (if (= :bold (:line-type arrow)) (:bold-width style) (:line-width style))]
        {:origin from :length length :axis axis :normal normal
         :extent [(- (reduce min 0 heights) (/ width 2)) (+ (reduce max 0 heights) (/ width 2))]}))))

(defn- row-clearance [{:keys [normal extent]} half-size side]
  (+ (if (neg? side) (- (first extent)) (second extent))
     (v/inner-product (mapv abs normal) half-size)))

(defn- box-radius [[l t r b] axis]
  (v/inner-product [(/ (- r l) 2) (/ (- b t) 2)] (mapv abs axis)))

(defn place-condition [document arrow-id step role caption]
  (let [arrow (get-in document [:objects arrow-id])
        {:keys [origin length axis normal extent]} (arrow-frame document arrow)
        center (v/translate origin (v/scale axis (/ length 2)))
        [nx ny] normal
        above-side (if (or (neg? ny) (and (zero? ny) (neg? nx))) 1 -1)
        side (if (= :above role) above-side (- above-side))
        outward (v/scale normal side)
        caption-style (drawing/style document caption)
        box (vec (mapcat identity (or (typography/bounds caption-style caption (:runs caption [{:text (:text caption)}]) [0 0])
                                      (typography/bounds caption-style caption [{:text "Ag"}] [0 0]))))
        along-radius (box-radius box axis)
        obstacle-edges (for [{:keys [atoms object]} (mapcat step m/reaction-condition-roles)
                             :let [bounds (drawing/bounds document atoms (when object [object]))
                                   offset (v/displacement center (v/box-center bounds))]
                             :when (< (abs (v/inner-product axis offset)) (+ along-radius (box-radius bounds axis)))]
                         (+ (v/inner-product outward offset) (box-radius bounds outward)))
        shaft-edge (if (neg? side) (- (first extent)) (second extent))
        gap (* 0.3 (:bond-length caption-style))
        distance (+ (reduce max shaft-edge obstacle-edges) gap (box-radius box outward))
        ink-center (v/translate center (v/scale outward distance))]
    (assoc caption :pos (v/displacement (v/box-center box) ink-center))))

(defn- row-offset [before after [l t r b :as box]]
  (let [center (v/box-center box)
        half-size [(/ (- r l) 2) (/ (- b t) 2)]
        offset (v/displacement (:origin before) center)
        fraction (/ (v/inner-product (:axis before) offset) (:length before))
        height (v/inner-product (:normal before) offset)
        side (if (neg? height) -1 1)
        gap (- (abs height) (row-clearance before half-size side))
        along (v/scale (:axis after) (* fraction (:length after)))
        across (v/scale (:normal after) (* side (+ gap (row-clearance after half-size side))))]
    (v/displacement center (v/translate (:origin after) (v/translate along across)))))

(defn- move-arrow [before document id updated rows]
  (let [changed (assoc-in document [:objects id] updated)
        original-frame (when (seq rows) (arrow-frame before (get-in before [:objects id])))
        updated-frame (when original-frame (arrow-frame document updated))]
    (if updated-frame
      (reduce (fn [drawing items]
                (let [object-ids (keep (fn [[kind id]] (when (= kind :objects) id)) items)
                      box (drawing/bounds before (m/selection-nodes before items) object-ids)
                      offset (row-offset original-frame updated-frame box)]
                  (m/transform-selection drawing items #(v/translate % offset))))
              changed rows)
      changed)))

(defn- arrow-for-moved-participants [document boxes arrow source product offsets]
  (if (apply = offsets)
    (m/transform-object arrow #(v/translate % (first offsets)))
    (when (and (@boxes source) (@boxes product))
      (:arrow (arrow-between document @boxes source product
                              (assoc arrow :from (v/box-center (@boxes source)) :to (v/box-center (@boxes product))))))))

(defn reflow-participants [before document selection]
  (let [steps (for [[scheme steps] (:schemes before)
                    [index {:keys [follow-participants? reactants products] :as step}] (map-indexed vector steps)
                    :when follow-participants?
                    :let [id (reactions/single-straight-arrow before step)] :when id]
                [scheme index id (set (first reactants)) (set (first products))])]
    (if (seq steps)
      (let [selected (if (seq selection) (set selection) (m/all-items before))
            selected-atoms (m/selection-nodes before selected)
            moved (fn [id] (v/displacement (get-in before [:nodes id :pos]) (get-in document [:nodes id :pos])))
            boxes (delay (participant-boxes document))]
        (reduce (fn [{doc :document :as result} [scheme index id source product]]
                  (let [atoms (set/union source product)
                        path [:objects id]
                        arrow (get-in before path)
                        written (get-in document path)]
                    (if (selected path)
                      (cond-> result
                        (and (not (every? selected-atoms atoms)) (not= arrow written))
                        (update-in [:document :schemes scheme index] dissoc :follow-participants?))
                      (if (and (some selected-atoms atoms) (every? (:nodes document) atoms))
                        (let [offsets (mapv moved atoms)]
                          (if (some #(not= [0 0] %) offsets)
                            (if-let [updated (arrow-for-moved-participants document boxes arrow source product offsets)]
                              (assoc result :document (move-arrow before doc id updated (condition-rows before #{id} selected)))
                              (assoc result :blocked? true))
                            result))
                        result))))
                {:document document} steps))
      {:document document})))

(defn follow-participants [before document selection]
  (:document (reflow-participants before document selection)))

(defn- remaining-participant [document ids]
  (when-let [ids (seq (filter (:nodes document) ids))]
    (let [molecule (m/component document (first ids))]
      (when (every? molecule ids) molecule))))

(defn- edge-on-axis [origin axis box gap interval-end]
  (let [box (padded-box box gap)
        center (v/inner-product axis (v/displacement origin (v/box-center box)))
        radius (box-radius box axis)
        start (v/translate origin (v/scale axis (- center radius)))
        end (v/translate origin (v/scale axis (+ center radius)))]
    (when-let [interval (v/segment-box-interval start end box)]
      (curves/interpolate start end (interval-end interval)))))

(defn- resized-arrow [document boxes source product previous-boxes {:keys [from to] :as arrow}]
  (let [unit (get-in document [:style :bond-length])
        gap (* 0.5 unit)
        axis (v/normalize (v/displacement from to) 1)
        current-boxes [(boxes source) (boxes product)]
        clip (fn [[a b] padding]
               (when (and a b)
                 (let [start (edge-on-axis from axis a padding second)
                       end (edge-on-axis from axis b padding first)]
                   (when (and start end) [start end]))))
        [old-a old-b] (clip previous-boxes gap)
        [new-a new-b] (clip current-boxes gap)]
    (if (and old-a new-a)
      ;; Preserve the previous clearances unless one of the arrangements needs a compact arrow.
      (let [relative [(v/translate from (v/displacement old-a new-a))
                      (v/translate to (v/displacement old-b new-b))]
            preferred? (and (>= (shaft-length axis [old-a old-b]) (- unit 1e-8))
                            (>= (shaft-length axis relative) (- unit 1e-8)))
            [start end :as ends] (if preferred? relative
                                   (fit-ends document arrow axis #(clip current-boxes %)))]
        (when (and ends (not (obstructed? boxes source product start end (/ gap 2))))
          (assoc arrow :from start :to end)))
      (:arrow (arrow-between document boxes source product
                             (assoc arrow :from (v/box-center (first current-boxes))
                                          :to (v/box-center (second current-boxes))))))))

(defn reflow-edited-participants [before document]
  (if (and (seq (:schemes before))
           (not (every? #(identical? (before %) (document %)) [:nodes :bonds :style])))
    (let [previous-boxes (delay (participant-boxes before))
          boxes (delay (participant-boxes document))
          changes (for [[scheme steps] (:schemes document)
                        step steps :when (:follow-participants? step)
                        :let [id (reactions/single-straight-arrow document step)
                              old (some #(when (= (:id step) (:id %)) %) (get-in before [:schemes scheme]))
                              arrow (get-in before [:objects id])]
                        :when (and id (:follow-participants? old)
                                   (= id (reactions/single-straight-arrow before old))
                                   (= arrow (get-in document [:objects id])))
                        :let [old-source (set (first (:reactants old)))
                              old-product (set (first (:products old)))
                              source (remaining-participant document (first (:reactants step)))
                              product (remaining-participant document (first (:products step)))
                              a (@boxes source)
                              b (@boxes product)
                              old-boxes [(@previous-boxes old-source) (@previous-boxes old-product)]]
                        :when (and a b (not= source product)
                                   (= source (remaining-participant document old-source))
                                   (= product (remaining-participant document old-product))
                                   (not= [a b] old-boxes))
                        :let [resized (resized-arrow document @boxes source product old-boxes arrow)
                              updated (when resized
                                        (reduce (fn [result end]
                                                  (if (< (v/distance-squared (arrow end) (result end)) 1e-16)
                                                    (assoc result end (arrow end)) result))
                                                resized [:from :to]))]
                        :when (not= arrow updated)]
                    [id updated])]
      (reduce (fn [{drawing :document :as result} [id arrow]]
                (if arrow
                  (assoc result :document (move-arrow before drawing id arrow (condition-rows before #{id} #{})))
                  (assoc result :blocked? true)))
              {:document document} changes))
    {:document document}))

(defn follow-edited-participants [before document]
  (:document (reflow-edited-participants before document)))

(defn update-arrow [document id updated follow?]
  (let [arrow (get-in document [:objects id])
        selection #{[:objects id]}
        rows (when (and follow? (not= arrow updated)) (condition-rows document #{id} #{}))]
    (follow-participants document (move-arrow document document id updated rows) selection)))

(defn set-arrow-handle [document id handle point follow?]
  (let [arrow (get-in document [:objects id])]
    (update-arrow document id (arrows/set-handle arrow handle point) follow?)))
