(ns molsketch-cljs.mechanism-arrows
  "Fit attached mechanism arrows around the marks they point to."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.label-annotations :as label-annotations]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(defn bond-ends [document id]
  (mapv #(get-in document [:nodes % :pos]) (m/ends (get-in document [:bonds id]))))

(defn bond-contact [document [_ id :as item] [a b :as ends] fraction point]
  (let [contact (curves/interpolate a b fraction)
        shape (get (drawing/bond-artwork document) id)]
    (when-let [ink (crossings/band (drawing/bond-primitives shape) ends contact 0)]
      {:point contact :ink ink :approach (v/displacement contact point)
       :anchor {:item item :fraction fraction}})))

(defn pointed-bond-contact [document [_ id :as item] point ink-point]
  (let [[a b :as ends] (bond-ends document id)
        axis (v/displacement a b)
        length (v/len-squared axis)]
    (when (> length 1e-8)
      (let [fraction (/ (v/inner-product axis (v/displacement a ink-point)) length)]
        (when (< 0 fraction 1)
          (when-let [contact (bond-contact document item ends fraction point)]
            (let [{:keys [axis low high]} (:ink contact)
                  offset (crossings/projection (:point contact) axis ink-point)
                  pointer-offset (crossings/projection (:point contact) axis point)
                  bond (get-in document item)
                  width (:line-width (drawing/style document bond))
                  exposed? (fn [offset]
                             (let [edge (v/translate (:point contact) (v/scale axis offset))]
                               (not (selection/covering-object document edge item))))
                  ;; A pick between exposed parallel strokes leaves the departure side to the curve.
                  in-gap? (and (>= (:order bond) 2) (not= point ink-point)
                               (< low pointer-offset high) (exposed? low) (exposed? high))]
              (cond-> (assoc contact :visible-point (if in-gap? point ink-point))
                (and (not in-gap?) (> (abs offset) (+ (/ width 2) 1e-8)))
                (assoc :stroke-side (js/Math.sign offset))))))))))

(defn atom-contact [document [_ id :as item]]
  (when-let [point (get-in document [:nodes id :pos])]
    {:atom id :point point :anchor {:item item}}))

(defn- mark-contact [document id {:keys [pos symbol] :as mark}]
  (let [pair? (= :lone-pair symbol)]
    {:mark mark :point pos
     :dots (if pair? (symbols/dot-centres mark) [pos])
     :radius (if pair? (symbols/lone-pair-radius (symbols/lone-pair-separation mark))
                 (symbols/electron-radius (drawing/style document mark)))
     :anchor (assoc (select-keys mark [:pair-id :electron-id]) :item [:nodes id])}))

(defn- mark-distance [point [a b]]
  (if b (v/distance-line-section a b point) (v/distance a point)))

(defn- dot-contact [point dot radius]
  (let [offset (v/displacement dot point)]
    (if (<= (v/len-squared offset) (* radius radius))
      point
      (v/translate dot (v/normalize offset radius)))))

(defn- exposed-mark [document pointer padding {site :point :keys [dots radius anchor] :as contact}]
  (let [reach (+ radius padding)
        covered? #(selection/covering-object document % (:item anchor) m/layerable-artwork?)]
    (when (and (<= (mark-distance pointer dots) reach) (not (covered? pointer)))
      (let [exposed (into [] (keep (fn [dot]
                                    (let [ink (dot-contact pointer dot radius)]
                                      (when-not (covered? ink) [dot ink])))) dots)]
        (when (seq exposed)
          (let [distance (mark-distance pointer (map first exposed))]
            (when (<= distance reach)
              [distance (cond-> contact
                          (or (< (count exposed) (count dots)) (covered? site))
                          (assoc :visible-point (second (apply min-key #(v/distance pointer (second %)) exposed))))])))))))

(defn mark-at [document point zoom fishhook?]
  (let [padding (min 1.25 (/ 3 zoom))
        eligible? #(or (:pair-id %) (and fishhook? (= :electron (:symbol %))))
        candidates (for [[id node] (:nodes document)
                         :let [inline (when fishhook? (drawing/inline-doublet document id))]
                         :when (or inline (some eligible? (:chemical-symbols node)))
                         :let [numbered (if fishhook? (symbols/identify-electrons node) node)
                               painted (mapv #(merge %2 (select-keys %1 [:electron-id]))
                                             (symbols/marks numbered) (drawing/atom-symbols document id))]
                         mark (cond-> painted inline (conj inline))
                         :when (eligible? mark)
                         :let [contact (mark-contact document id mark)
                               [distance contact] (exposed-mark document point padding contact)]
                         :when contact]
                     [distance id contact])]
    (some-> (first (sort-by #(subvec % 0 2) candidates)) peek)))

(defn remember-electron-sites [document arrow]
  ;; Keep the chosen dot at its painted position if another dot is later removed.
  (reduce (fn [doc {:keys [electron-id item]}]
            (if electron-id
              (let [id (second item)
                    inline (drawing/inline-doublet doc id)
                    node (symbols/identify-electrons (get-in doc item))
                    mark (symbols/electron-by-id node electron-id)]
                (cond
                  (= electron-id (:electron-id inline))
                  (assoc-in doc item (label-annotations/detach-electron doc id inline (:pos inline)))

                  (and mark (nil? (:offset mark)))
                  (let [painted (map vector (symbols/marks node) (drawing/atom-symbols doc id))
                        point (some (fn [[raw drawn]] (when (= mark raw) (:pos drawn))) painted)
                        offset (v/displacement (:pos node) point)]
                    (assoc-in doc item (update node :chemical-symbols
                                               #(mapv (fn [other] (if (= mark other) (assoc other :offset offset) other)) %))))

                  :else (assoc-in doc item node)))
              doc))
          document (vals (:anchors arrow))))

(defn attached-contact [document point {:keys [item fraction pair-id electron-id fragment-site] :as anchor}]
  (let [[kind id] item]
    (case kind
      :nodes (if-let [key (cond pair-id :pair-id electron-id :electron-id)]
               (when-let [mark (some #(when (= (or pair-id electron-id) (key %)) %) (drawing/atom-symbols document id))]
                 (mark-contact document id mark))
               (when-let [contact (atom-contact document item)]
                 (cond-> contact fragment-site (assoc :anchor anchor))))
      :bonds (let [[a b :as ends] (bond-ends document id)]
               (when (and a b (not= a b) (number? fraction))
                 (bond-contact document item ends fraction point)))
      nil)))

(defn- nearest-bond-contact [document point {:keys [item fraction] :as anchor}]
  (or (attached-contact document point anchor)
      (let [[_ id] item
            [a b :as ends] (bond-ends document id)
            axis (v/displacement a b)
            length (v/len axis)]
        (when (> length 1e-8)
          (let [projection #(/ (v/inner-product axis (v/displacement a %)) (* length length))
                ;; Leave room for coordinate rounding at the edge of the stroke.
                inset (/ 0.04 length)
                shape (get (drawing/bond-artwork document) id)
                positions (for [primitive (drawing/bond-primitives shape)
                                [_ outline] (crossings/ink primitive true) :when (seq outline)
                                :let [values (map projection outline)
                                      lo (max 0 (apply min values))
                                      hi (min 1 (apply max values))
                                      pad (min inset (/ (- hi lo) 2))]
                                :when (< lo hi)]
                            (min (- hi pad) (max (+ lo pad) fraction)))]
            (some #(bond-contact document item ends % point)
                  (sort-by #(abs (- fraction %)) positions)))))))

(defn- clear-mark [{:keys [point dots radius]} tangent gap]
  (let [direction (v/normalize tangent 1)
        radius (+ gap radius)
        exits (keep (fn [dot]
                      (let [offset (v/displacement point dot)
                            along (v/inner-product direction offset)
                            remaining (+ (- (* radius radius) (v/len-squared offset)) (* along along))]
                        (when (>= remaining 0) (+ along (js/Math.sqrt remaining)))))
                    dots)]
    (v/translate point (v/scale direction (reduce max gap exits)))))

(defn- charge-box [document charge padding]
  (v/segment-box (symbols/bounds charge)
                 (+ padding (* 0.395 (:line-width (drawing/style document charge))))))

(defn- clear-atom-charge [document atom point endpoint gap]
  (if-let [charges (seq (filter (comp symbols/charge-signs :symbol) (drawing/atom-symbols document atom)))]
    (let [axis (v/displacement point endpoint)
          length (v/len axis)
          reach (+ length (get-in document [:style :bond-length]))
          beyond (v/translate point (v/normalize axis reach))
          start (/ length reach)
          exit (reduce max start
                       (keep #(second (v/segment-box-interval point beyond (charge-box document % gap))) charges))]
      (if (> exit start) (curves/interpolate point beyond exit) endpoint))
    endpoint))

(defn clear-end [document {:keys [atom mark point ink approach stroke-side] :as contact} tangent {:keys [margin line-width]}]
  (cond
    mark (clear-mark contact tangent (+ margin (/ line-width 2)))
    atom
    (let [direction (v/normalize tangent 1)
          clipped (drawing/clip-label document atom (v/translate point direction) line-width margin)
          gap (+ margin (/ line-width 2))
          end (v/translate point (v/scale direction gap))
          endpoint (if (= clipped point)
                     (if (selection/bond-at document end (/ gap 2))
                       ;; When the tangent follows a bond into the atom, find a nearby gap in the ink.
                       (or (some (fn [angle]
                                   (let [candidate (v/translate point (v/rotate-degrees (v/scale direction (* 2 gap)) angle))]
                                     (when-not (selection/bond-at document candidate (/ gap 2)) candidate)))
                                 [0 15 -15 30 -30 45 -45 60 -60])
                           end)
                       end)
                     clipped)]
      (clear-atom-charge document atom point endpoint gap))
    :else (let [{:keys [axis low high]} ink
          direction (v/inner-product tangent axis)
          side (or stroke-side (if (< (abs direction) 1e-8) (v/inner-product approach axis) direction))
          offset (if (neg? side) (- low margin) (+ high margin))]
      (v/translate point (v/scale axis offset)))))

(defn inward-tangent [path end]
  (if (= end :from) (curves/direction (first path) 0)
    (v/invert (curves/direction (peek path) 1))))

(defn clear-span? [from to start end width]
  (let [chord (v/displacement from to)]
    (> (v/inner-product chord (v/displacement start end)) (* width (v/len chord)))))

(defn- polygon [points]
  {:points points :box (v/points-box points)
   :edges (mapv vector points (concat (rest points) [(first points)]))})

(defn- overlaps? [{a :points ax :box ae :edges} {b :points bx :box be :edges}]
  (and (v/boxes-intersect? ax bx)
       (or (some #(v/inside-polygon? ae %) b)
           (some #(v/inside-polygon? be %) a)
           (some (fn [edge] (some #(crossings/crossing-point [edge %]) be)) ae))))

(defn- contact-ink [document {:keys [atom anchor]}]
  (let [[kind id] (:item anchor)
        bonds (cond atom (keep (fn [[id bond]] (when (contains? (:nodes bond) atom) id)) (:bonds document))
                    (= :bonds kind) [id])
        artwork (when (seq bonds) (drawing/bond-artwork document))]
    (into []
          (comp (mapcat #(drawing/bond-primitives (artwork %)))
                (mapcat #(crossings/ink % true))
                (keep (fn [[paint points]]
                        (when (and paint (not= "none" paint) (seq points)) (polygon points)))))
          bonds)))

(defn- head-index [arrow end]
  (let [headed? (not= :none (arrows/head-shape arrow))]
    (case end
      :to (when headed? 0)
      :from (when (not= :none (arrows/tail-shape arrow)) (if headed? 1 0)))))

(defn- head-overlap? [layout index ink]
  (when-let [contour (get-in layout [:heads index :contour])]
    (let [outline (polygon (curves/samples contour))]
      (some #(overlaps? outline %) ink))))

(defn- move-end [arrow end target]
  (m/with-arrow-anchors (arrows/set-handle arrow end target) (:anchors arrow)))

(defn- fit-contact-head [arrow end {:keys [point atom]} style ink]
  (if-let [index (when (seq ink) (head-index arrow end))]
    (let [collides? #(head-overlap? (arrows/layout % style) index ink)]
      (if (collides? arrow)
        (let [{:keys [from to]} arrow
              endpoint (arrow end)
              offset (v/displacement point endpoint)
              step (max 0.45 (:line-width style))
              limit (* 0.5 (:bond-length style))
              ;; Keep the bent shaft and shorten or sidestep its end. A bond
              ;; contact stays on the normal of its chosen attachment point.
              directions (map #(v/rotate-degrees (v/normalize offset 1) %)
                              (if atom [0 45 -45 90 -90] [0]))]
          (or (first (for [distance (range step limit step)
                           direction directions
                           :let [placed (move-end arrow end (v/translate endpoint (v/scale direction distance)))]
                           :when (and (clear-span? from to (:from placed) (:to placed) (:line-width style))
                                      (not (collides? placed)))]
                       placed))
              arrow))
        arrow))
    arrow))

(defn fit-contact-heads [document arrow contacts & [head-obstacles]]
  (let [style (drawing/style document arrow)]
    (reduce-kv (fn [arrow end contact]
                 (if (and contact (head-index arrow end))
                   (fit-contact-head arrow end contact style
                                     (if head-obstacles (get head-obstacles end) (contact-ink document contact)))
                   arrow))
               arrow contacts)))

(defn fit-attached-heads [document arrow]
  (let [contacts (into {} (map (fn [[end anchor]] [end (attached-contact document (arrow end) anchor)]))
                       (:anchors arrow))]
    (fit-contact-heads document arrow contacts)))

(defn- charge-obstructions [document paint ids]
  (for [id ids :let [node (get-in document [:nodes id])]
        :when (some (comp symbols/charge-signs :symbol) (:chemical-symbols node))
        charge (drawing/atom-symbols document id)
        :when (symbols/charge-signs (:symbol charge))
        :let [box (charge-box document charge 0)]
        :when (some #(drawing/ink-contact? % {:box box}) paint)]
    id))

(defn- artwork-obstructions [document paint ids]
  (for [id ids
        :when (and (m/layerable-artwork? (get-in document [:objects id]))
                   (not (m/background-artwork? document id)))
        :let [regions (drawing/object-ink-regions document id)]
        :when (some (fn [mark] (some #(drawing/ink-contact? mark %) regions)) paint)]
    id))

(defn- contact-atom [{[kind id] :item}]
  (when (= kind :nodes) id))

(defn- electron-anchor? [{:keys [pair-id electron-id]}]
  (or pair-id electron-id))

(defn obstructions
  [document {:keys [anchors] :as arrow} & [{:keys [arrow-id candidates base]}]]
   (let [complete? (and (:from anchors) (:to anchors))
         sites (vals anchors)
         electrons (into #{} (comp (filter electron-anchor?) (keep contact-atom)) sites)
         bonds-at-site (into #{} (keep (fn [{[kind id] :item}] (when (= kind :bonds) id))) sites)
         support (into electrons (mapcat #(get-in document [:bonds % :nodes])) bonds-at-site)
         ;; A free end may cross the drawing beyond its attachment and supporting labels.
         atoms (cond complete? (if candidates (:nodes candidates) (keys (:nodes document)))
                     candidates (set/intersection support (:nodes candidates))
                     :else support)
         attached-bonds (if candidates (set/intersection bonds-at-site (:bonds candidates)) bonds-at-site)]
     (when (or complete? (seq atoms) (seq attached-bonds))
       (let [paint (lazy-seq (drawing/arrow-paint-regions document arrow))
             direct (into #{} (comp (keep contact-atom) (remove electrons)) sites)
             labels (drawing/atom-label-contact document paint direct atoms)
             charges (charge-obstructions document paint atoms)
             ink (into (into #{} (map #(vector :nodes %)) labels) (map #(vector :charges %)) charges)]
         (if complete?
           (let [bonds (if candidates (:bonds candidates) (keys (:bonds document)))
                 participants (when (seq bonds) (drawing/arrow-participant-atoms document anchors))
                 objects (if candidates
                           (artwork-obstructions document paint (:objects candidates))
                           (drawing/foreground-artwork-contact document paint))
                 arrows (dissoc (drawing/arrow-obstacles document) arrow-id)
                 arrows (if candidates (select-keys arrows (:arrows candidates)) arrows)
                 ink (into (into ink (map #(vector :objects %)) objects)
                           (map #(vector :stationary-arrow %)) (drawing/paint-contacts paint arrows))]
             (into ink
                   (map #(vector :bonds %)) (drawing/bond-ink-contact document paint participants bonds base)))
           (into ink (map #(vector :bonds %)) (drawing/bond-ink-contact document paint #{} attached-bonds base)))))))

(defn obstruction-description [items]
  (let [kinds (set (map first items))]
    (str/join " and " (keep (fn [[kind name]] (when (kinds kind) name))
                          [[:bonds "a bond"] [:nodes "an atom label"] [:charges "a charge sign"] [:lone-pairs "another lone pair"]
                           [:stationary-arrow "another arrow"]
                           [:molecule "a molecule"] [:objects "foreground artwork"]]))))

(defn new-obstructions
  [before after id updated]
  (let [options {:arrow-id id}]
    (when-let [hits (not-empty (obstructions after updated options))]
      (not-empty (set/difference hits (obstructions before (get-in before [:objects id]) options))))))

(defn check-neighbouring-arrows! [document id candidate]
  (let [others (dissoc (drawing/arrow-obstacles document) id)
        contacts #(drawing/paint-contacts (drawing/arrow-paint-regions document %) others)
        hits (contacts candidate)]
    (when (seq hits)
      (when-let [blocked (seq (set/difference hits (contacts (get-in document [:objects id]))))]
        (throw (ex-info "The arrow would cross another arrow"
                        {:feature :mechanism-clearance :arrow id
                         :obstacles (into #{} (map #(vector :stationary-arrow %)) blocked)}))))))

(defn- changed-obstruction-items [before after]
  (let [atoms (drawing/changed-components after before)
        bonds (when (seq atoms)
                (into #{} (keep (fn [[id bond]] (when (some atoms (:nodes bond)) id))) (:bonds after)))
        changed (remove (fn [[id object]] (identical? object (get-in before [:objects id]))) (:objects after))
        artwork (into #{} (keep (fn [[id object]] (when (m/layerable-artwork? object) id))) changed)
        arrows (into #{} (keep (fn [[id object]] (when (= :arrow (:kind object)) id))) changed)]
    {:nodes atoms :bonds bonds :objects artwork :arrows arrows}))

(defn check-arrow-clearance [before after]
  (when-not (identical? before after)
    (let [changed (delay (changed-obstruction-items before after))]
      (doseq [[id original] (:objects before)
              :let [arrow (get-in after [:objects id])]
              :when (seq (:anchors arrow))]
        (if (= original arrow)
          (let [candidates @changed]
            (when-let [hits (not-empty (obstructions after arrow {:arrow-id id :candidates candidates :base before}))]
              (when (seq (set/difference hits (obstructions before original {:arrow-id id :candidates candidates})))
                (throw (ex-info "The edit would cross a mechanism arrow"
                                {:feature :mechanism-clearance :arrow id :obstacles #{[:stationary-arrow id]}})))))
          (when-let [blocked (new-obstructions before after id arrow)]
            (throw (ex-info (str "The mechanism arrow would cross " (obstruction-description blocked))
                            {:feature :mechanism-clearance :arrow id :obstacles blocked}))))))))

(defn- atom-label-box [document atom]
  (when atom
    (let [{[a b] :box :keys [runs]} (drawing/label-layout document atom)]
      (when (seq runs) (into a b)))))

(defn crosses-contact-label? [document arrow contacts]
  (let [paint (lazy-seq (drawing/arrow-paint-regions document arrow))]
    (some (fn [{:keys [anchor]}]
            (when-let [box (atom-label-box document (contact-atom anchor))]
              (some #(drawing/ink-contact? % {:box box}) paint)))
          contacts)))

(defn- clearance-style [document arrow]
  (let [style (drawing/style document arrow)]
    (cond-> style
      (= :bold (:line-type arrow)) (update :line-width max (:bold-width style)))))

(defn- move-ends [arrow [from to :as endpoints]]
  (if (:arc arrow)
    (m/fit-arrow-ends arrow endpoints)
    (-> arrow (move-end :from from) (move-end :to to))))

(defn- clearance-shortfall [document endpoint contact tangent style]
  (let [minimum (clear-end document contact tangent style)]
    (v/inner-product (v/normalize tangent 1) (v/displacement endpoint minimum))))

(defn- preserves-clearance? [{before :document original :arrow :keys [original-ends]} document arrow contacts style]
  (let [path (arrows/path arrow)
        previous-path (arrows/path original)
        previous-style (clearance-style before original)]
    (every? (fn [[end {:keys [point] :as contact}]]
              (let [original-end (get original-ends end end)
                    endpoint (arrow end)
                    offset (v/displacement point endpoint)
                    tangent (inward-tangent path end)
                    old-anchor (get-in original [:anchors original-end] (:anchor contact))
                    old (attached-contact before (original original-end) old-anchor)]
                (and old (pos? (v/inner-product offset tangent))
                     (<= (clearance-shortfall document endpoint contact tangent style)
                         (+ (max 0 (clearance-shortfall before (original original-end) old
                                                        (inward-tangent previous-path original-end) previous-style))
                            1e-8)))))
            contacts)))

(defn- fit-ends [document arrow contacts & [previous]]
  (let [ends [:from :to]
        [from to :as centres] (mapv #(get-in contacts [% :point] (arrow %)) ends)
        style (clearance-style document arrow)
        width (:line-width style)]
    (when (> (v/distance from to) width)
      (let [path (arrows/path (move-ends arrow centres))
            [start end :as clipped] (mapv (fn [end]
                                           (if-let [contact (contacts end)]
                                             (clear-end document contact (inward-tangent path end) style)
                                             (arrow end))) ends)]
        (when (clear-span? from to start end width)
          (let [anchors (reduce-kv #(assoc %1 %2 (:anchor %3)) (:anchors arrow) contacts)
                placed (if (and previous (clear-span? from to (:from arrow) (:to arrow) width)
                                (preserves-clearance? previous document arrow contacts style))
                         arrow
                         (move-ends arrow clipped))
                fitted (m/with-arrow-anchors placed anchors)]
            (fit-contact-heads document fitted contacts (:head-obstacles previous))))))))

(defn- appearance-contacts [document arrow]
  (into (array-map)
        (keep (fn [end]
                (when-let [contact (attached-contact document (arrow end) (get-in arrow [:anchors end]))]
                  [end contact])))
        [:from :to]))

(defn- contact-obstacles [document {:keys [anchor] :as contact}]
  (let [[kind id] (:item anchor)
        atom (when (= kind :nodes) id)
        label (atom-label-box document atom)]
    (cond-> (contact-ink document (assoc contact :atom atom))
      label (conj (polygon (vec (v/box-corners label)))))))

(defn- new-label-overlap? [document original arrow contacts]
  (let [paint (delay (drawing/arrow-paint-regions document arrow))
        original-paint (delay (drawing/arrow-paint-regions document original))]
    (some (fn [{:keys [anchor]}]
            (let [[kind id] (:item anchor)]
              (when-let [box (when (= kind :nodes) (atom-label-box document id))]
                (let [hit? #(drawing/ink-contact? % {:box box})]
                  (and (some hit? @paint) (not (some hit? @original-paint)))))))
          contacts)))

(defn clear-fixed-end [document original arrow moved-end]
  (let [end ({:from :to :to :from} moved-end)
        anchor (get-in arrow [:anchors end])]
    (if (and anchor (new-label-overlap? document original arrow [{:anchor anchor}]))
      ;; Keep the same site, but let the shaft approach it from the new side.
      (when-let [contact (attached-contact document (arrow end) anchor)]
        (when-let [fitted (fit-ends document arrow {end contact})]
          (when-not (new-label-overlap? document original fitted (vals (appearance-contacts document fitted)))
            fitted)))
      arrow)))

(defn attach-end [document arrow end contact]
  (let [opposite (if (= end :from) :to :from)
        other (attached-contact document (arrow opposite) (get-in arrow [:anchors opposite]))
        original (get-in arrow [:anchors end])
        contact (cond-> contact
                  (and (:fragment-site original) (= (:anchor contact) (select-keys original [:item])))
                  (assoc :anchor original))]
    (when (and (:point contact)
               (or (nil? other) (> (v/distance (:point contact) (:point other))
                                    (:line-width (drawing/style document arrow)))))
      (when-let [fitted (fit-ends document arrow {end contact})]
        (clear-fixed-end document arrow fitted end)))))

(defn refit-appearance [document id arrow & [{:keys [original-ends allow-overlap?]}]]
  (let [original (get-in document [:objects id])
        contacts (when (and (not= original arrow) (seq (:anchors arrow))) (appearance-contacts document arrow))]
    (if (seq contacts)
      (let [old-layout (arrows/layout original (drawing/style document original))
            obstacles (update-vals contacts #(contact-obstacles document %))
            head-obstacles (into {} (map (fn [[end ink]]
                                          (let [index (head-index original (get original-ends end end))]
                                            [end (remove #(head-overlap? old-layout index [%]) ink)])))
                                 obstacles)
            fitted (fit-ends document arrow contacts
                             {:document document :arrow original :head-obstacles head-obstacles
                              :original-ends original-ends})]
        (when-not fitted
          (throw (ex-info "Leave more space between the attached arrow ends, or choose a thinner stroke"
                          {:feature :mechanism-clearance :arrow id})))
        (let [layout (arrows/layout fitted (drawing/style document fitted))]
          (when (or (new-label-overlap? document original fitted (vals contacts))
                    (some (fn [[end ink]] (head-overlap? layout (head-index fitted end) ink)) head-obstacles))
            (throw (ex-info "The arrow would cover its attachment, a nearby label, a bond, or artwork. Choose a smaller head or stroke."
                            {:feature :mechanism-clearance :arrow id})))
          (when-let [blocked (not-empty (cond->> (new-obstructions document document id fitted)
                                            allow-overlap? (remove #(= :stationary-arrow (first %)))))]
            (throw (ex-info (if (some #(= :stationary-arrow (first %)) blocked)
                              (str "The arrow would cross " (obstruction-description blocked))
                              "The arrow would cover its attachment, a nearby label, a bond, or artwork. Choose a smaller head or stroke.")
                            {:feature :mechanism-clearance :arrow id :obstacles blocked})))
          fitted))
      arrow)))

(defn defer-anchored-arrows [document moving]
  ;; A layout moves its parts separately. Fit the arrows that follow those
  ;; parts from the original paths once all attachment positions are known.
  (let [arrows (into {} (filter (fn [[id {:keys [anchors]}]]
                                   (and (seq anchors) (not (contains? moving [:objects id]))))) (:objects document))]
    {:document (update document :objects #(apply dissoc % (keys arrows)))
     :restore (fn [placed]
                (m/reposition-anchored-arrows document (update placed :objects merge arrows)))}))

(defn- edited-bond-anchor? [ids {[kind id] :item}]
  (and (= :bonds kind) (contains? ids id)))

(defn- moved-anchors [original arrow edited-bonds merged-items]
  (keep (fn [end]
          (when-let [anchor (get-in arrow [:anchors end])]
            (when (or (and (= anchor (get-in original [:anchors end]))
                           (or (not= (original end) (arrow end)) (edited-bond-anchor? edited-bonds anchor)))
                      (and merged-items (merged-items (:item anchor))))
              [end anchor])))
        [:from :to]))

(defn- rigid-translation? [before after]
  (< (v/distance-squared (v/displacement (:from before) (:from after))
                         (v/displacement (:to before) (:to after))) 1e-16))

(defn- clearance-error [id & [message]]
  (ex-info (or message "Leave more space between the attached mechanism arrow ends")
           {:feature :mechanism-clearance :arrow id}))

(defn- translation-anchors [after original arrow moved]
  (if (= 1 (count moved))
    (let [[moved-end moved-anchor] (first moved)
          end (if (= :from moved-end) :to :from)
          anchor (get-in arrow [:anchors end])
          fixed (:point (attached-contact after (arrow end) anchor))
          moving (:point (attached-contact after (arrow moved-end) moved-anchor))]
      ;; A moved molecule can pass the fixed attachment and approach its other side.
      (if (and fixed moving (= anchor (get-in original [:anchors end]))
               (let [outward (v/displacement fixed (arrow end))]
                 (and (neg? (v/inner-product outward (v/displacement fixed moving)))
                      (neg? (v/inner-product outward (inward-tangent (arrows/path arrow) end))))))
        (sort-by first (conj (vec moved) [end anchor]))
        moved))
    moved))

(defn refit-transformed-anchors [before after & [{:keys [require-clearance? translation? edited-bonds merged-items]}]]
  ;; Upright type and stroke widths do not follow the coordinate transform.
  (reduce-kv (fn [document id original]
               (let [arrow (get-in document [:objects id])
                     merged? (and merged-items (some (comp merged-items :item) (vals (:anchors arrow))))
                     moved (when (and (seq (:anchors arrow))
                                      (or merged? (not (and translation? (rigid-translation? original arrow)))))
                             (moved-anchors original arrow edited-bonds merged-items))
                     moved (if translation? (translation-anchors after original arrow moved) moved)
                     contacts (into (array-map) (keep (fn [[end anchor]]
                                                        (when-let [contact (if (edited-bond-anchor? edited-bonds anchor)
                                                                             (nearest-bond-contact after (arrow end) anchor)
                                                                             (attached-contact after (arrow end) anchor))]
                                                          [end contact]))) moved)
                     fitted (when (seq contacts)
                              (fit-ends after arrow contacts (when translation? {:document before :arrow original})))
                     missing (when require-clearance?
                               (some (fn [[end anchor]]
                                       (when (and (nil? (contacts end))
                                                  (attached-contact before (original end) (get-in original [:anchors end] anchor)))
                                         anchor)) moved))]
                 (cond
                   (edited-bond-anchor? edited-bonds missing)
                   (throw (clearance-error id "The edited bond would leave no visible attachment for the mechanism arrow"))

                   (and require-clearance? (or missing (and (seq contacts) (nil? fitted))))
                   (throw (clearance-error id))

                   (and fitted (or (not= (:anchors fitted) (:anchors arrow))
                                   (some #(> (v/distance-squared (fitted %) (arrow %)) 1e-16) [:from :to])))
                   (assoc-in document [:objects id] fitted)

                   :else document)))
             after (:objects before)))

(defn refit-translated-anchors [before after]
  (refit-transformed-anchors before after {:require-clearance? true :translation? true}))

(defn refit-merged-anchors [before after receiving-atoms]
  ;; A retained site may have different ink after a label or seam takes on new neighbours.
  (let [bonds (into #{} (keep (fn [[id bond]] (when (some receiving-atoms (:nodes bond)) id))) (:bonds after))
        sites (into (into #{} (map #(vector :nodes %)) receiving-atoms) (map #(vector :bonds %)) bonds)]
    (refit-transformed-anchors before after {:require-clearance? true :translation? true
                                            :edited-bonds bonds :merged-items sites})))

(defn- reclip-end [before after arrow end old current]
  (when (and old current)
    (let [offset (v/displacement (:point old) (arrow end))
          direction (if (> (v/len-squared offset) 1e-12) offset (inward-tangent (arrows/path arrow) end))
          old-end (clear-end before old direction (drawing/style before arrow))
          new-end (clear-end after current direction (drawing/style after arrow))]
      ;; Compare required clearances in local coordinates so a rigid move leaves the gap alone.
      (when (or (and (:mark current) (not= (:point old) (:point current)))
                (> (v/distance-squared (v/displacement (:point old) old-end)
                                       (v/displacement (:point current) new-end)) 1e-12))
        new-end))))

(defn- refit-edited-heads [before after arrow style previous current]
  (reduce-kv (fn [arrow end contact]
               (if (head-index arrow end)
                 (let [ink (contact-ink after contact)]
                   (if (and (seq ink) (not= ink (contact-ink before (previous end))))
                     (fit-contact-head arrow end contact style ink)
                     arrow))
                 arrow))
             arrow current))

(defn- moved-mark-contacts [previous current]
  (into (array-map)
        (filter (fn [[end {:keys [mark point]}]]
                  (and mark (previous end) (not= (:point (previous end)) point))))
        current))

(defn- alternate-mark-curves [{:keys [from to arc] :as arrow}]
  (let [geometry (select-keys arrow [:arc :beziers :control :control2 :outer-controls])
        reflected (m/transform-object geometry (v/reflection-through from to))
        length (v/distance from to)]
    (cond-> [arrow (merge arrow reflected)]
      arc (into (for [fraction [0.5 -0.5 0.6 -0.6]]
                  (arrows/set-handle arrow :bend (arrows/bend-point arrow (* fraction length))))))))

(defn- crosses-site-ink? [document arrow {:keys [anchor]}]
  (when-let [atom (contact-atom anchor)]
    (drawing/arrow-overlaps-label? document arrow atom)))

(defn refit-recovered-ends [document id ends]
  (let [arrow (get-in document [:objects id])
        sites (appearance-contacts document arrow)
        ;; A native edit can also change the ink at the end that stayed attached.
        ends (into ends (keep (fn [[end site]]
                                (when (and (not (ends end)) (crosses-site-ink? document arrow site))
                                  end)))
                   sites)
        contacts (select-keys sites ends)
        fit (fn [pose]
              (when-let [fitted (fit-ends document pose contacts)]
                (when-let [candidate (if (= 1 (count ends))
                                       (clear-fixed-end document arrow fitted (first ends))
                                       fitted)]
                  (when (and (not-any? #(crosses-site-ink? document candidate %) (vals contacts))
                             (empty? (new-obstructions document document id candidate)))
                    candidate))))
        fitted (when (= (count ends) (count contacts))
                 (some fit (distinct (alternate-mark-curves arrow))))]
    (if fitted
      (assoc-in document [:objects id] fitted)
      (update document :warnings (fnil conj [])
              {:kind :recovered-mechanism-clearance
               :items #{[:objects id]}
               :message "A recovered mechanism arrow needs more room around its attachments."}))))

(defn- refit-moved-marks [before after id original arrow contacts moved]
  (let [direct (remove (comp electron-anchor? :anchor) (vals contacts))
        moved-atoms (into #{} (keep (comp contact-atom :anchor)) (vals moved))
        margin (:margin (drawing/style after arrow))
        labels (into {} (keep (fn [atom]
                                (when-let [[l t r b] (atom-label-box after atom)]
                                  [atom {:box (v/segment-box [[l t] [r b]] margin)}])))
                     moved-atoms)
        existing (delay (into #{}
                              (remove (fn [[kind atom]]
                                        (and (#{:nodes :charges} kind) (moved-atoms atom))))
                              (obstructions before original {:arrow-id id})))
        collisions (fn [candidate]
                     (let [hits (obstructions after candidate {:arrow-id id})]
                       (into (if (seq hits) (set/difference hits @existing) #{})
                             (for [{:keys [anchor] :as contact} direct
                                   :when (new-label-overlap? after original candidate [contact])]
                               [:nodes (contact-atom anchor)]))))
        roomy? (fn [candidate]
                 (let [paint (drawing/arrow-paint-regions after candidate)]
                   (not-any? (fn [[_ box]] (some #(drawing/ink-contact? % box) paint)) labels)))
        blocked (collisions arrow)]
    (if (or (seq blocked) (not (roomy? arrow)))
      (let [adjusted (keep #(fit-ends after % moved) (distinct (alternate-mark-curves arrow)))
            clear (filter #(empty? (collisions %)) (cond->> adjusted (empty? blocked) (cons arrow)))]
        (or (first (filter roomy? clear))
            (first clear)
            (throw (ex-info (str "The arrow would cross " (obstruction-description blocked))
                            {:feature :mechanism-clearance :arrow id :obstacles blocked}))))
      arrow)))

(defn- covered-bond-ends [document previous current]
  (into (array-map)
        (keep (fn [[end {:keys [anchor]}]]
                (let [[kind id] (:item anchor)]
                  (when (and (= :bonds kind) (not (current end)) (get-in document [:bonds id]))
                    [end anchor]))))
        previous))

(defn- retained-arrow-pose [original arrow]
  (let [anchors (:anchors arrow)]
    (when (and (seq anchors)
               (= anchors (select-keys (:anchors original) (keys anchors)))
               (= arrow (m/with-arrow-anchors original anchors)))
      arrow)))

(defn- refit-fragment-ends [before after id original arrow]
  (let [changed (filter (fn [end]
                          (let [old (get-in original [:anchors end])
                                new (get-in arrow [:anchors end])]
                            (and new (not= old new) (or (:fragment-site old) (:fragment-site new)))))
                        [:from :to])]
    (when (seq changed)
      (let [all-contacts (appearance-contacts after arrow)
            contacts (select-keys all-contacts changed)
            distinct-sites? (or (< (count all-contacts) 2)
                                (not= (get-in all-contacts [:from :point]) (get-in all-contacts [:to :point])))
            fitted (when (and distinct-sites? (= (count changed) (count contacts)))
                     (when-let [fitted (fit-ends after arrow contacts)]
                       (if (= 1 (count changed))
                         (clear-fixed-end after original fitted (first changed))
                         fitted)))]
        (when-not fitted
          (throw (clearance-error id "Leave room between the mechanism arrow's attachments when editing the abbreviation")))
        (when-let [blocked (new-obstructions before after id fitted)]
          (throw (ex-info (str "The mechanism arrow would cross " (obstruction-description blocked))
                          {:feature :mechanism-clearance :arrow id :obstacles blocked})))
        fitted))))

(defn- reflow-retained-ink [before after id original {:keys [from to] :as arrow}
                           {:keys [require-mark-clearance? require-bond-clearance?]}]
  (let [style (drawing/style after arrow)
        previous (appearance-contacts before original)
        current (appearance-contacts after arrow)
        moved-marks (when require-mark-clearance? (moved-mark-contacts previous current))
        _ (when (and (seq moved-marks)
                     (<= (v/distance (get-in current [:from :point] from)
                                     (get-in current [:to :point] to))
                         (:line-width (clearance-style after arrow))))
            (throw (clearance-error id)))
        start (or (reclip-end before after arrow :from (previous :from) (current :from)) from)
        end (or (reclip-end before after arrow :to (previous :to) (current :to)) to)
        reclipped (cond
                    (= [from to] [start end]) arrow
                    (clear-span? from to start end (:line-width style)) (m/fit-arrow-ends arrow [start end])
                    (seq moved-marks) (or (fit-ends after arrow moved-marks) (throw (clearance-error id)))
                    :else arrow)
        covered (covered-bond-ends after previous current)
        exposed (into (array-map)
                      (keep (fn [[end anchor]]
                              (when-let [contact (nearest-bond-contact after (arrow end) anchor)]
                                [end contact])))
                      covered)
        adjusted (refit-edited-heads before after reclipped style previous current)
        fitted (when (seq exposed) (fit-ends after adjusted exposed))
        adjusted (or fitted adjusted)
        adjusted (if (seq moved-marks)
                   (refit-moved-marks before after id arrow adjusted current moved-marks)
                   adjusted)]
    (when (and require-bond-clearance? (seq covered) (or (not= (count covered) (count exposed)) (nil? fitted)))
      (throw (clearance-error id "Leave some visible bond for the attached mechanism arrow")))
    adjusted))

(defn reflow-edited-ink [before after & [options]]
  (if (every? #(identical? (before %) (after %)) [:nodes :bonds :style])
    after
    (reduce-kv
     (fn [result id original]
       (let [arrow (get-in after [:objects id])
             adjusted (or (refit-fragment-ends before after id original arrow)
                          (when (retained-arrow-pose original arrow)
                            (reflow-retained-ink before after id original arrow options)))]
         (if (and adjusted (not= adjusted arrow)) (assoc-in result [:objects id] adjusted) result)))
     after (:objects before))))
