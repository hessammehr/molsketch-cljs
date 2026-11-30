(ns molsketch-cljs.templates
  (:require [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.chair-templates :as chair-templates]
            [molsketch-cljs.circle-style :as circle-style]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.glycoside-templates :as glycosides]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.util :as v]))

;; The chair's foreground edges use the document's bold stroke. Lengths
;; are relative; each new template is sized from the current bond length.
(def chair-points [[-1.18 -0.06] [-0.67 -0.79] [0.30 -0.54]
                   [1.29 -0.81] [0.72 0.12] [-0.29 0.40]])
(def chair-bonds [[0 1] [1 2] [2 3] [3 4 :bold] [4 5 :bold] [5 0 :bold]])

(def decalin
  (let [h (/ (js/Math.sqrt 3) 2) w (* 2 h)]
    {:id :decalin :name "Decalin"
     :points [[(- w) -0.5] [(- h) -1] [0 -0.5] [h -1] [w -0.5]
              [w 0.5] [h 1] [0 0.5] [(- h) 1] [(- w) 0.5]]
     :bonds (conj (mapv vector (range 10) [1 2 3 4 5 6 7 8 9 0]) [2 7])}))

(defn- bridged-hexagon [definition length sweep]
  (let [ring (construction/ring-points [-1 0] 6 1 0)
        bridge (bridges/bridge-points (ring 0) (ring 3) length sweep :left)
        path (concat [0] (range 6 (+ 5 length)) [3])]
    (assoc definition
           :points (into ring (subvec bridge 1 length))
           :bonds (into [[0 1] [1 2] [2 3] [3 4] [4 5] [5 0]] (map vector path (rest path))))))

(def norbornane (bridged-hexagon {:id :norbornane :name "Norbornane"} 2 76))

(def bicyclo-octane
  (bridged-hexagon {:id :bicyclo-2-2-2-octane :name "Bicyclo[2.2.2]octane"
                   :anchor 1 :point-units :bond-length} 3 126))

(def oxanorbornane
  (bridged-hexagon {:id :7-oxanorbornane :name "7-Oxanorbornane" :anchor 1 :elements {6 :O}} 2 76))

(def nortropane
  {:id :nortropane :name "Nortropane" :anchor 8 :elements {7 :N}
   ;; Keep the nitrogen on the outside face so its third bond can leave the cage.
   :points [[-0.95 0] [-0.48 0.42] [0.48 0.42] [0.95 0]
            [0.92 0.99] [0 1.46] [-0.92 0.99] [0 -0.79]]
   :bonds [[0 1] [1 2] [2 3] [3 4] [4 5] [5 6] [6 0] [0 7] [7 3]]})

(def adamantane
  (let [h (/ (js/Math.sqrt 3) 2)
        rim [[0 -1] [h -0.5] [h 0.5] [0 1] [(- h) 0.5] [(- h) -0.5]]
        link [-0.33 -0.54]
        ;; Three bent paths connect alternating rim carbons to the fourth
        ;; bridgehead. Each bend makes the intervening carbon visible.
        inner (map #(v/rotate-degrees link %) [0 -120 120])]
    {:id :adamantane :name "Adamantane" :anchor 1 :point-units :bond-length
     :points (into (conj rim [0 0]) inner)
     :bonds [[0 1] [1 2] [2 3] [3 4] [4 5] [5 0]
             [0 7] [7 6] [2 8] [8 6] [4 9] [9 6]]}))

(def cubane
  (let [face [[-0.5 -0.5] [0.5 -0.5] [0.5 0.5] [-0.5 0.5]]]
    {:id :cubane :name "Cubane" :anchor 8 :point-units :bond-length
     :points (into (mapv #(v/translate % [0.48 -0.42]) face) face)
     ;; Paint the front face last at the two projected crossings.
     :bonds [[0 1] [1 2] [2 3] [3 0] [0 4] [1 5] [2 6] [3 7]
             [4 5] [5 6] [6 7] [7 4]]}))

(def androstane
  (let [h (/ (js/Math.sqrt 3) 2)
        pentagon-turn (* 2 (/ js/Math.PI 5))
        spread (js/Math.sin pentagon-turn)
        slope (js/Math.cos pentagon-turn)
        tip (+ spread (js/Math.sin (/ js/Math.PI 5)))
        right (* 4 h)]
    {:id :5alpha-androstane :name "5α-Androstane" :mol-chiral 1
     ;; Standard steroid carbon numbering, including the angular methyls 18 and 19.
     :points [[0 -1] [(- h) -0.5] [(- h) 0.5] [0 1] [h 0.5]
              [(* 2 h) 1] [(* 3 h) 0.5] [(* 3 h) -0.5] [(* 2 h) -1] [h -0.5]
              [(* 2 h) -2] [(* 3 h) -2.5] [right -2] [right -1]
              [(+ right spread) (+ -1 slope)] [(+ right tip) -1.5] [(+ right spread) (- -2 slope)]
              [right -3] [h -1.5]]
     :bonds (mapv (fn [[a b display]] [(dec a) (dec b) display])
                  [[1 2] [2 3] [3 4] [5 4 :wedge] [5 6] [6 7] [8 7 :hash] [8 9] [9 10] [10 1] [10 5]
                   [9 11 :wedge] [11 12] [12 13] [13 14] [14 8] [14 15 :wedge] [15 16] [16 17] [17 13]
                   [13 18 :wedge] [10 19 :wedge]])}))

(defn glucose [id label anomeric-display]
  (let [h (/ (js/Math.sqrt 3) 2)
        w (* 2 h)]
    {:id id :name label :mol-chiral 1 :anchor 7
     ;; Ring oxygen, C1-C5, then the four ring hydroxyls and C6-O6.
     :points [[0 -1] [h -0.5] [h 0.5] [0 1] [(- h) 0.5] [(- h) -0.5]
              [w -1] [w 1] [0 2] [(- w) 1] [(- w) -1] [(- w) -2]]
     :elements {0 :O 6 :O 7 :O 8 :O 9 :O 11 :O}
     :bonds [[0 1] [1 2] [2 3] [3 4] [4 5] [5 0] [1 6 anomeric-display]
             [2 7 :hash] [3 8 :wedge] [4 9 :hash] [5 10 :wedge] [10 11]]}))

(defn- ring-edges [vertices]
  (mapv vector vertices (concat (rest vertices) [(first vertices)])))

(def spiro-heptane
  (let [h (/ 1 (js/Math.sqrt 2))]
    {:id :spiro-3-3-heptane :name "Spiro[3.3]heptane" :anchor 3 :point-units :bond-length
     :points [[0 0] [(- h) (- h)] [(* -2 h) 0] [(- h) h] [h (- h)] [(* 2 h) 0] [h h]]
     :bonds (into (ring-edges [0 1 2 3]) (ring-edges [0 4 5 6]))}))

(defn- fused-aromatic [id name size elements]
  (let [top [0 -0.5] bottom [0 0.5]
        left (construction/polygon-from-edge top bottom 6 :left)
        right (construction/polygon-from-edge top bottom size :right)
        outer (take (- size 2) [6 7 8 9])
        edges (into (ring-edges [0 1 2 3 4 5]) (rest (ring-edges (into [0 1] outer))))
        doubles (cond-> #{[1 2] [3 4] [5 0] [6 7]} (= size 6) (conj [8 9]))]
    {:id id :name name :points (into left (drop 2 right)) :elements elements
     :bonds (mapv (fn [[a b :as edge]] [a b nil (if (doubles edge) 2 1)]) edges)}))

(defn- saturated-heterocycle [id name top]
  {:id id :name name :points (construction/ring-points [0 -1] 6 1 90)
   :elements {0 top 3 :N} :anchor 4 :bonds (ring-edges (range 6))})

(defn- aromatic-heterocycle [id name elements]
  (let [size (count elements)
        five? (= size 5)
        ;; The first atom donates a lone pair in the five-membered rings.
        double? (if five? odd? even?)]
    {:id id :name name :point-units :bond-length
     :points (construction/ring-points [0 0] size 1 (if five? -90 30))
     :elements (zipmap (range size) elements)
     :anchor (inc (first (keep-indexed #(when (= :C %2) %1) elements)))
     :bonds (mapv (fn [i [a b]] [a b nil (if (double? i) 2 1)])
                   (range size) (ring-edges (range size)))}))

(def common-heterocycles
  [(aromatic-heterocycle :pyrrole "Pyrrole" [:N :C :C :C :C])
   (aromatic-heterocycle :furan "Furan" [:O :C :C :C :C])
   (aromatic-heterocycle :thiophene "Thiophene" [:S :C :C :C :C])
   (aromatic-heterocycle :imidazole "Imidazole" [:N :C :N :C :C])
   (aromatic-heterocycle :pyridine "Pyridine" [:N :C :C :C :C :C])
   (aromatic-heterocycle :pyrimidine "Pyrimidine" [:N :C :N :C :C :C])])

(def catalog
  (into
  [{:id :cyclohexane-chair :name "Cyclohexane chair" :points chair-points :bonds chair-bonds}
   {:id :oxane-chair :name "Oxane chair" :points chair-points :bonds chair-bonds :elements {2 :O}}
   norbornane
   oxanorbornane
   nortropane
   bicyclo-octane
   adamantane
   cubane
   spiro-heptane
   decalin
   androstane
   glycosides/ouabagenin
   glycosides/alpha-l-rhamnose
   (glucose :alpha-d-glucose "α-D-Glucose" :hash)
   (glucose :beta-d-glucose "β-D-Glucose" :wedge)
   (fused-aromatic :indole "Indole" 5 {8 :N})
   (fused-aromatic :benzofuran "Benzofuran" 5 {8 :O})
   (fused-aromatic :benzothiophene "Benzothiophene" 5 {8 :S})
   (fused-aromatic :quinoline "Quinoline" 6 {9 :N})
   (fused-aromatic :isoquinoline "Isoquinoline" 6 {8 :N})
   (fused-aromatic :naphthalene "Naphthalene" 6 {})
   (saturated-heterocycle :morpholine "Morpholine" :O)
   (saturated-heterocycle :piperazine "Piperazine" :N)
   chair-templates/deoxystreptamine]
  (concat common-heterocycles
          [(aromatic-heterocycle :pyrazole "Pyrazole" [:N :N :C :C :C])
           (aromatic-heterocycle :oxazole "Oxazole" [:O :C :N :C :C])
           (aromatic-heterocycle :thiazole "Thiazole" [:S :C :N :C :C])
           (aromatic-heterocycle :pyridazine "Pyridazine" [:N :N :C :C :C :C])
           (aromatic-heterocycle :pyrazine "Pyrazine" [:N :C :C :N :C :C])]
          chair-templates/amino-pyranoses)))

(defn build [{:keys [points bonds elements label-alignments mol-chiral point-units]} style]
  (let [[fragment ids] (reduce (fn [[document ids] [index point]]
                                (let [label-alignment (get label-alignments index)
                                      node (cond-> {:elem (get elements index :C)}
                                             label-alignment (assoc :label-alignment label-alignment))
                                      [document id] (m/add-atom document point node)]
                                  [document (conj ids id)]))
                              [(cond-> (assoc m/blank :style style) mol-chiral (assoc :mol-chiral mol-chiral)) []]
                              (map-indexed vector points))
        fragment (reduce (fn [doc [a b display order]]
                           (m/connect doc (ids a) (ids b) {:display (or display :solid) :order (or order 1)}))
                         fragment bonds)]
    (if (= :bond-length point-units)
      (m/transform-selection fragment #{} #(v/scale % (:bond-length style)) false)
      (m/normalize-bonds fragment (:bond-length style)))))

(defn catalog-entry [definition style]
  (assoc (select-keys definition [:name :anchor :share-atom?]) :fragment (build definition style)))

(defn find-template [id style]
  (when-let [definition (some #(when (= id (:id %)) %) catalog)]
    (catalog-entry definition style)))

(defn- artwork-pose [fragment position angle]
  (let [center (arrange/center (drawing/bounds fragment))]
    [(arrange/rotate fragment #{} angle center) (v/displacement center position)]))

(defn positioned-import [fragment position angle]
  (let [[fragment offset] (artwork-pose fragment position angle)]
    (m/transform-selection fragment #{} #(v/translate % offset))))

(defn positioned [fragment position angle]
  (if (and (not (zero? angle)) (seq (:objects fragment)))
    (positioned-import fragment position angle)
    (let [center (arrange/center (drawing/bounds fragment))]
      (m/transform-selection fragment #{} #(v/translate position (v/rotate-degrees (v/displacement center %) angle))))))

(defn place [document fragment position angle]
  (m/append-document document (positioned fragment [0 0] angle) position))

(defn place-import [document fragment position angle]
  (let [[fragment offset] (artwork-pose fragment position angle)]
    (m/append-document document fragment offset)))

(def import-geometry-keys
  [:bond-length :line-width :bold-width :bond-spacing :bond-spacing-abs :margin :hash-spacing])

(defn match-import-style [document fragment]
  (let [source (drawing/style fragment {})
        target (drawing/style document {})
        geometry (select-keys target import-geometry-keys)
        length (:bond-length source)
        factor (if (pos? length) (/ (:bond-length target) length) 1)
        font-ratio (if (pos? (:font-size source)) (/ (:font-size target) (:font-size source)) 1)
        geometry-style #(merge (dissoc % :bond-spacing-abs) geometry)
        text-style (fn [style]
                     (cond-> (assoc (geometry-style style) :font (:font target)
                                    :font-size (* font-ratio (or (:font-size style) (:font-size source))))
                       (number? (:line-spacing style))
                       (update :line-spacing #(min captions/max-fixed-spacing (max captions/min-fixed-spacing (* % font-ratio))))))
        text-entity (fn [entity run-key]
                      (cond-> (update entity :style text-style)
                        (seq (get entity run-key))
                        (update run-key (fn [runs]
                                          (mapv (fn [run]
                                                  (cond-> (assoc (dissoc run :font-id) :font (:font target))
                                                    (:size run) (update :size * font-ratio))) runs)))))
        object-style (fn [object]
                       (let [styled (text-entity object :runs)]
                         (case (:kind object)
                           :text (cond-> styled
                                   (:wrap-width object) (-> (dissoc :wrap-breaks)
                                                            (update :wrap-width captions/scaled-wrap-width font-ratio)))
                           :arrow (let [original (drawing/style fragment object)
                                        width (:line-width original)
                                        ratio (if (pos? width) (/ (:line-width target) width) 1)
                                        dimensions (select-keys original arrows/head-dimensions)]
                                    (cond-> styled
                                      (seq dimensions) (update :style merge (update-vals dimensions #(* % ratio)))
                                      (:shaft-spacing object) (update :shaft-spacing * ratio)
                                      (:no-go-size object) (update :no-go-size * ratio)))
                           styled)))
        circle-style (fn [system]
                       (cond-> system
                         (:circle-style system) (assoc-in [:circle-style :line-width] (:line-width target))
                         (:face-styles system)
                         (update :face-styles update-vals #(cond-> % (:line-width %) (assoc :line-width (:line-width target))))))
        scaled (if (= 1 factor) fragment
                 (-> (m/transform-selection fragment #{} #(v/scale % factor))
                     (m/rescale-mol-units factor)))]
    (if (= :generated (m/import-style-mode fragment))
      (assoc scaled :style target)
      (-> scaled
          (update :style text-style)
          (update :nodes #(update-vals % (fn [node] (text-entity (dissoc node :label-pos :label-box) :label-runs))))
          (update :bonds #(update-vals % (fn [bond] (update bond :style geometry-style))))
          (update :objects update-vals object-style)
          (cond-> (seq (:aromatic scaled))
            (update :aromatic #(mapv (fn [entry] (update entry :systems (fn [systems] (mapv circle-style systems)))) %)))))))

(defn attachment-site? [document id]
  (when-let [node (get-in document [:nodes id])]
    (if-let [group (:abbreviation node)]
      (< (count (m/neighbours document id)) (if-let [ports (:ports group)] (count ports) 1))
      (and (atoms/simple-label? node)
           (>= (construction/substitutable-bond-room document id) 1)))))

(defn attachment-anchor [fragment]
  (first (sort-by (fn [id] [(get-in fragment [:nodes id :pos]) id])
                  (filter #(attachment-site? fragment %) (keys (:nodes fragment))))))

(defn attachment-directions [document id]
  (let [[other & others] (m/neighbours document id)]
    (if (and other (empty? others))
      (let [axis (v/angle (v/displacement (get-in document [:nodes id :pos]) (get-in document [:nodes other :pos])))]
        [(+ axis 120) (- axis 120)])
      [(construction/open-direction document id)])))

(defn branch-template [document id {:keys [fixed moving atoms]}]
  (let [position #(get-in document [:nodes % :pos])]
    {:name "branch" :anchor moving :join-kind :nodes :snap? true
     :fragment (m/copy-document document (m/molecular-items document atoms))
     :branch {:axis (v/displacement (position moving) (position fixed))
              :bond (select-keys (get-in document [:bonds id]) [:display :style])}}))

(defn- branch-junction? [document id]
  (let [node (get-in document [:nodes id])
        incident (m/incident-bonds document id)
        assigned-double? (fn [bond]
                           (when (= 2 (:order bond))
                             (let [other (first (disj (:nodes bond) id))]
                               (or (pos? (:mol-stereo bond 0))
                                   (and (< 1 (count incident))
                                        (or (< 1 (count (m/incident-bonds document other)))
                                            (= :N (get-in document [:nodes other :elem])))
                                        (not (m/crossed-double? bond))
                                        (not (m/ring-path document id other)))))))]
    (and (atoms/simple-label? node)
         (not (:abbreviation node))
         (not (:attachment-point node))
         (not (:mol-parity node))
         (not (m/tetrahedral-order document id))
         (not (:stereo-group node))
         (not-any? #(or (= id (m/wedged-atom %)) (assigned-double? %)) incident))))

(defn movable-branch? [document id {:keys [fixed atoms]}]
  (and fixed
       (branch-junction? document fixed)
       (seq (remove atoms (m/neighbours document fixed)))
       (not-any? #(some #{[:bonds id]} (:bracket-members %)) (vals (:objects document)))))

(defn- edge-points [document bond]
  (mapv #(get-in document [:nodes % :pos]) (m/ends bond)))

(defn- fragment-strokes [fragment bonds]
  (mapv (fn [bond]
          (let [style (drawing/style fragment bond)
                width (or (drawing/bond-clearance-width bond style) (:line-width style))]
            [(edge-points fragment bond) (/ width 2)]))
        bonds))

(defn- transform-strokes [transform strokes]
  (mapv (fn [[axis radius]] [(mapv transform axis) radius]) strokes))

(defn- atom-ink [document ids]
  (into [] (keep (fn [id]
                   (let [{:keys [runs box]} (drawing/label-layout document id)]
                     (when (seq runs) {:box (apply into box)})))) ids))

(defn- stroke-obstruction [document strokes attached]
  (let [objects (drawing/foreground-artwork-across document strokes)
        labels (drawing/atom-labels-across document strokes attached)
        arrows (drawing/mechanism-arrows-across document strokes attached)]
    (when (or (seq objects) (seq labels) (seq arrows))
      {:overlapping-artwork objects :colliding-atoms labels :mechanism-arrows arrows
       :template-edges (mapv first strokes)})))

(defn- ink-obstruction [document ink attached strokes]
  (when (seq ink)
    (let [labels (drawing/atom-label-contact document ink attached)
          bonds (drawing/bond-ink-contact document ink #{})
          objects (drawing/foreground-artwork-contact document ink)
          arrows (drawing/mechanism-arrow-contact document ink attached)]
      (when (or (seq labels) (seq bonds) (seq objects) (seq arrows))
        {:colliding-atoms labels :crossing-bonds bonds :overlapping-artwork objects
         :mechanism-arrows arrows :template-edges (mapv first strokes)}))))

(defn- stroke-obstruction-message [subject obstruction fallback]
  (cond
    (seq (:colliding-atoms obstruction)) (str subject " would touch an existing atom label")
    (seq (:crossing-bonds obstruction)) (str subject " would touch an existing bond")
    (seq (:mechanism-arrows obstruction)) (str subject " would cross a mechanism arrow")
    (seq (:overlapping-artwork obstruction)) (str subject " would overlap foreground artwork")
    :else fallback))

(defn- placement-object-ink [document id {:keys [kind] :as object}]
  (case kind
    :arrow (drawing/arrow-paint-regions document object)
    :plus (drawing/plus-paint-regions document object)
    (when-not (m/background-artwork? document id)
      (drawing/object-ink-regions document id))))

(defn clear-positioned
  "Position a separate template and check its visible ink against the drawing."
  [document fragment position angle]
  (let [posed (positioned fragment position angle)
        ink (into (atom-ink posed (keys (:nodes posed)))
                  (concat (mapcat drawing/bond-shape-regions (vals (drawing/bond-artwork posed)))
                          (mapcat (fn [[id object]] (placement-object-ink posed id object)) (:objects posed))))
        bonds (drawing/bond-ink-contact document ink #{})
        atoms (drawing/atom-label-contact document ink #{})
        marks (into {}
                    (keep (fn [[id {:keys [kind] :as object}]]
                            (when (#{:plus :bracket} kind)
                              (when-let [obstacle (drawing/painted-obstacle (placement-object-ink document id object))]
                                [id obstacle]))))
                    (:objects document))
        artwork (into (drawing/paint-contacts ink marks) (drawing/foreground-artwork-contact document ink))
        arrows (drawing/paint-contacts ink (drawing/arrow-obstacles document))]
    (when-let [message (cond
                         (seq atoms) "Template would touch an existing atom label"
                         (seq bonds) "Template would touch an existing bond"
                         (seq arrows) "Template would cross an arrow"
                         (seq artwork) "Template would overlap foreground artwork")]
      (throw (ex-info message
                      {:feature :template-placement
                       :ring-collision {:template-edges (mapv #(edge-points posed %) (vals (:bonds posed)))
                                        :template-artwork (when (seq (:objects posed)) posed)
                                        :crossing-bonds bonds :colliding-atoms atoms
                                        :overlapping-artwork artwork :blocking-arrows arrows}})))
    posed))

(defn place-clear [document fragment position angle]
  (m/append-document document (clear-positioned document fragment position angle) [0 0]))

(defn- attachment-blocked? [points edges occupied bonds start gap]
  (or (some (fn [point]
              (or (some #(< (v/distance point %) gap) occupied)
                  (some (fn [[a b]] (< (v/distance-line-section a b point) gap)) bonds)))
            points)
      (some (fn [[a b :as edge]]
              (or (some #(crossings/crossing-point [edge %]) bonds)
                  (some #(and (not= start %) (< (v/distance-line-section a b %) gap)) occupied)))
            edges)))

(defn- attachment-placement [document fragment target anchor
                             {:keys [angle turn axis clear? share? new-bond original-angle-priority place]}]
  (let [start (get-in document [:nodes target :pos])
        origin (get-in fragment [:nodes anchor :pos])
        length (if axis (v/len axis) (get-in document [:style :bond-length]))
        gap (* (if axis 0.35 0.23) (get-in document [:style :bond-length]))
        style (drawing/style document new-bond)
        radius (/ (or (drawing/bond-clearance-width new-bond style) (:line-width style)) 2)
        free-atoms (cond-> (:nodes fragment) share? (dissoc anchor))
        fragment-points (mapv :pos (vals free-atoms))
        labelled (when (and clear? share?)
                   (filterv #(seq (drawing/atom-runs fragment %)) (keys free-atoms)))
        artwork (when clear?
                  (keep (fn [[id object]]
                          (when (and (m/layerable-artwork? object) (not (m/background-artwork? fragment id))) id))
                        (:objects fragment)))
        reach (+ length gap (reduce max 0 (map #(v/distance origin %) fragment-points)))
        occupied (filterv #(< (v/distance start %) reach) (map :pos (vals (cond-> (:nodes document) share? (dissoc target)))))
        old-bonds (when clear?
                    (into [] (comp (map #(edge-points document %))
                                   (filter #(< (bridges/point-gap % start) reach))) (vals (:bonds document))))
        strokes (when clear? (fragment-strokes fragment (vals (:bonds fragment))))
        host-directions (if (some? angle) [angle] (attachment-directions document target))
        local-directions (cond
                           share? [(construction/open-direction fragment anchor)]
                           axis [(v/angle axis)]
                           :else (attachment-directions fragment anchor))
        original-direction (when original-angle-priority [(- (first local-directions) 180)])
        overlap (fn [point other] (max 0 (- 0.95 (/ (v/distance-squared point other) (* length length)))))
        poses (fn [directions]
                (sort-by :rank
                         (for [direction directions local local-directions
                               :let [direction (+ direction turn)
                                     endpoint (if share? start (v/translate start (v/rotate-degrees [length 0] direction)))
                                     rotation (- (+ direction 180) local)
                                     transform #(v/translate endpoint (v/rotate-degrees (v/displacement origin %) rotation))
                                     points (mapv transform fragment-points)
                                     bonds (when clear? (cond-> (transform-strokes transform strokes)
                                                          (not share?) (conj [[start endpoint] radius])))]
                               :when (not (and clear? (attachment-blocked? points (map first bonds) occupied
                                                                          old-bonds start gap)))]
                           {:transform transform :strokes bonds
                            :rank [(reduce + (for [p points q occupied] (overlap p q)))
                                   (abs (v/signed-angle rotation))]})))
        ;; Try the usual bond angles before looking for nearby clear alternatives.
        alternatives (when (and (not axis) (nil? angle) (zero? turn))
                       (for [offset [15 30 45 60 75 90]]
                         (for [direction host-directions sign [-1 1]] (+ direction (* sign offset)))))
        directions (if (= :first original-angle-priority)
                     (list* original-direction host-directions alternatives)
                     (concat [host-directions] alternatives [original-direction]))]
    (reduce (fn [blocked {:keys [transform strokes]}]
              (if-let [obstruction (when clear? (stroke-obstruction document strokes #{target}))]
                (or blocked {:ring-collision obstruction})
                (let [posed (when (or (seq labelled) (seq artwork))
                              (m/transform-selection fragment #{} transform false))
                      placement (when (and place (seq artwork)) (place transform))
                      painted (or (:document placement) posed)
                      ink (into (atom-ink posed labelled)
                                (mapcat #(drawing/object-ink-regions painted %)) artwork)]
                  (if-let [obstruction (ink-obstruction document ink #{target} strokes)]
                    (or blocked {:ring-collision obstruction})
                    (reduced {:transform transform :placement placement})))))
            nil
            (mapcat poses directions))))

(defn- require-visible-attachment! [document id target]
  (let [bond (get-in document [:bonds id])
        [from to] (::drawing/axis (meta (drawing/bond document id)))]
    (when (< (v/distance from to) (* 2 (:line-width (drawing/style document bond))))
      (throw (ex-info "Rotate the branch or template to leave room around its labels" {:atom target})))))

(defn attach
  "Join a rigid copy to an existing atom with a single bond."
  [document fragment target {:keys [anchor angle turn branch allow-overlap?] :or {turn 0}}]
  (let [anchor (or anchor (attachment-anchor fragment))]
    (when-not (or branch (attachment-site? fragment anchor))
      (throw (ex-info "The template needs an attachment atom with room for a single bond" {:atom anchor})))
    (when-not (attachment-site? document target)
      (throw (ex-info (if branch "This atom has no room for a copied branch" "This atom has no room for a template bond")
                      {:atom target})))
    (let [{f :transform :keys [ring-collision]}
          (attachment-placement document fragment target anchor
                                {:angle angle :turn turn :axis (:axis branch) :new-bond (:bond branch)
                                 :clear? (or branch (not allow-overlap?))})
          _ (when-not f
              (throw (ex-info (stroke-obstruction-message (if branch "The copied branch" "Template") ring-collision
                                                          (if branch "The copied branch would overlap existing artwork"
                                                            "Template overlaps nearby artwork · Drag to aim or hold ⌘/Ctrl to place through"))
                              {:atom target :ring-collision ring-collision
                               :feature (if branch :branch-placement :template-attachment)})))
          [added selection ids] (m/append-document document (m/transform-selection fragment #{} f) [0 0])
          id (m/next-id added)
          new-anchor (ids [:nodes anchor])
          imports (count (:cdx-imports added))
          replaced (construction/hydrogen-replacements added (cond-> {target 1} (nil? branch) (assoc new-anchor 1)))
          connected (reduce-kv construction/consume-hydrogens (m/connect added target new-anchor (:bond branch)) replaced)
          connected (drawing/reflow-imported-labels added connected [target new-anchor])
          joined (cond-> connected
                   (> imports (count (:cdx-imports document)))
                   (assoc-in [:cdx-imports (dec imports) :attachment] [id target new-anchor]))]
      (require-visible-attachment! joined id target)
      {:document joined :selection (conj selection [:bonds id]) :attachment id :atom target
       :replaced-hydrogens replaced})))

(defn- plain-carbon-vertex? [document id]
  (let [node (get-in document [:nodes id])]
    (and (m/skeletal-carbon? node)
         (empty? (:chemical-symbols node))
         (not-any? node [:ring-bond-count :unsaturation :substitution-count])
         (branch-junction? document id))))

(defn- plain-pi-bond? [bond orders]
  (and (orders (:order bond))
       (#{:solid :bold} (:display bond :solid))
       (nil? (:query-order bond))))

(defn- ring-bond-at? [document atom bond]
  (m/ring-path document atom (first (disj (:nodes bond) atom))))

(defn- plain-join-junction? [document atom]
  (and (branch-junction? document atom)
       (not-any? (get-in document [:nodes atom]) [:ring-bond-count :unsaturation :substitution-count :hydrogen-query])))

(defn- terminal-single? [document atom]
  (let [[bond & others] (m/incident-bonds document atom)]
    (and bond (empty? others) (construction/joinable-single-bond? atom bond) (plain-join-junction? document atom))))

(defn fitted-join-kind
  "Classify a receiving atom that can accept a rigid join preview."
  [document source target]
  (let [bonds (m/incident-bonds document target)
        source-node (get-in document [:nodes source])
        target-node (get-in document [:nodes target])
        carbon-donor? (= :C (:elem source-node :C))
        shareable? #(or (construction/joinable-single-bond? target %)
                        (and carbon-donor? (plain-pi-bond? % #{1.5 2}) (ring-bond-at? document target %)))]
    (cond
      (and (seq bonds) (plain-carbon-vertex? document target))
      (cond
        (and carbon-donor? (= 1 (count bonds)) (plain-pi-bond? (first bonds) #{2 3})) :unsaturated
        ;; An aromatic hydrogen can give way without changing the ring's bond orders.
        (every? shareable? bonds) :skeletal)
      (and (seq bonds) (not (m/skeletal-carbon? target-node)) (m/allowed-valences target-node)
           (plain-join-junction? document target) (every? shareable? bonds)
           (if carbon-donor?
             (construction/join-placeholder? document source)
             (and (= 1 (count bonds)) (terminal-single? document source)
                  (= (construction/join-identity source-node) (construction/join-identity target-node))))) :labelled)))

(defn- split-moving-fragment [document atoms items]
  (let [attached (m/attached-object-items document atoms)
        fragment (m/selected-document document (into items attached))
        object-ids (map second attached)]
    ;; Selection export also includes page-fixed captions, which stay put during a move.
    [(update fragment :objects select-keys object-ids)
     (-> document
         (update :nodes #(apply dissoc % atoms))
         (update :bonds #(apply dissoc % (keys (:bonds fragment))))
         (update :objects #(apply dissoc % object-ids)))]))

(defn- fit-shared-vertex [document atoms source target kind join]
  (let [items (m/molecular-items document atoms)
        [fragment stationary] (split-moving-fragment document atoms items)
        captions (analysis/marked-ids fragment)
        place (fn [transform]
                (let [joined (join (m/transform-selection document items transform false))]
                  (if (seq captions)
                    (update joined :document #(analysis/reconcile-captions document % captions))
                    joined)))
        linear? (and (= kind :unsaturated)
                     (m/linear-continuation? (:order (first (m/incident-bonds stationary target))) 1))
        original-angle-priority (when (and (= kind :labelled)
                                           (not-any? (partial ring-bond-at? stationary target)
                                                     (m/incident-bonds stationary target)))
                                  ;; Matching labels can carry a drawn linkage, for example between sugar chairs.
                                  (if (= :C (get-in document [:nodes source :elem] :C)) :last :first))
        options (cond-> {:turn 0 :clear? true :share? true :original-angle-priority original-angle-priority}
                  ;; A formula can widen when the two components become one molecule.
                  (seq captions) (assoc :place place)
                  linear? (assoc :angle (construction/open-direction stationary target)))
        {:keys [transform placement ring-collision]} (attachment-placement stationary fragment target source options)]
    (when-not transform
      (throw (ex-info (stroke-obstruction-message "The joined group" ring-collision
                                                  "There is no clear orientation for the joined group")
                      {:ring-collision ring-collision})))
    (or placement (place transform))))

(defn fitted-join-anchor? [document id]
  (let [node (get-in document [:nodes id])]
    (if (= :C (:elem node :C))
      (let [bonds (m/incident-bonds document id)]
        (and (seq bonds) (plain-carbon-vertex? document id)
             (every? #(construction/joinable-single-bond? id %) bonds)
             (pos? (construction/substitutable-bond-room document id))))
      (branch-junction? document id))))

(defn fit-atom-join
  "Fit a moving fragment at a skeletal or labelled join site."
  [document source target]
  (let [atoms (m/component document source)
        kind (fitted-join-kind document source target)
        labelled? (= :labelled kind)
        added-order (m/bond-order document target)]
    (when (and (not (atoms target))
               kind
               (fitted-join-anchor? document source)
               (or labelled? (>= (construction/substitutable-bond-room document source) added-order)))
      (fit-shared-vertex
       document atoms source target kind
       (fn [moved]
         (let [{joined :document :keys [vertex]}
               (if (or labelled? (= :C (get-in document [:nodes source :elem] :C)))
                 {:document (construction/join-atoms moved source target) :vertex target}
                 (let [replacements (construction/hydrogen-replacements document {source added-order})
                       joined (-> (m/join-atoms moved target source)
                                  (construction/consume-hydrogens source (get replacements source 0)))
                       joined (drawing/reflow-imported-labels document joined [source])]
                   (doseq [end (m/neighbours document target)]
                     (require-visible-attachment! joined (construction/edge-id joined source end) source))
                   {:document joined :vertex source}))]
           {:document (mechanism-arrows/refit-merged-anchors document joined #{vertex}) :vertex vertex}))))))

(defn move-branch
  "Rotate and reattach a branch, retaining its atom and bond IDs."
  [document id root target {:keys [angle turn] :or {turn 0}}]
  (let [{:keys [fixed moving atoms] :as side} (arrange/branch-copy-side document id root)]
    (when-not (movable-branch? document id side)
      (throw (ex-info "Choose an eligible single attachment bond" {:bond id})))
    (let [cut (update document :bonds dissoc id)]
      (when-not (and (not= fixed target) (not (atoms target)) (get-in document [:nodes target]))
        (throw (ex-info "Choose a stationary atom other than the original attachment" {:atom target})))
      (when-not (and (branch-junction? document target) (attachment-site? document target))
        (throw (ex-info "Choose an atom with room for the branch and no assigned stereochemistry" {:atom target})))
      (let [position #(get-in document [:nodes % :pos])
            selection (m/molecular-items cut atoms)
            [fragment stationary] (split-moving-fragment cut atoms selection)
            follows-branch? (fn [[_ {:keys [anchors]}]]
                              (some #(or (= [:bonds id] (:item %))
                                         (some atoms (m/anchor-atoms document %)))
                                    (vals anchors)))
            ;; Clearance uses the refitted arrows, after both ends of the
            ;; reattached bond are known.
            stationary (update stationary :objects #(into (empty %) (remove follows-branch?) %))
            axis (v/displacement (position moving) (position fixed))
            {:keys [transform ring-collision]} (attachment-placement stationary fragment target moving
                                                                      {:angle angle :turn turn :axis axis :clear? true
                                                                       :new-bond (get-in document [:bonds id])})]
        (when-not transform
          (throw (ex-info (stroke-obstruction-message "The branch" ring-collision
                                                      "The branch would overlap nearby artwork · Drag from the destination to aim")
                          {:atom target :ring-collision ring-collision :feature :branch-placement})))
        (let [bond (get-in document [:bonds id])
              ends (mapv #(if (= fixed %) target %) (m/ends bond))
              replacements (construction/hydrogen-replacements cut {target 1})
              moved (-> (m/transform-selection cut selection transform false)
                        (assoc-in [:bonds id] (assoc bond :nodes (set ends) :ends ends))
                        (construction/consume-hydrogens target (get replacements target 0)))
              restored (construction/restore-hydrogens document moved fixed -1)
              joined (drawing/reflow-imported-labels document restored [fixed moving target])
              joined (mechanism-arrows/refit-transformed-anchors document joined
                       {:require-clearance? true :edited-bonds #{id}})]
          (require-visible-attachment! joined id target)
          (let [placement {:document joined :selection (conj selection [:bonds id]) :attachment id :atom target
                           :replaced-hydrogens replacements}]
            (if ((m/component cut fixed) target) placement
                (merge placement {:transferred-atoms atoms}
                       (reactions/reconcile-branch-transfer joined fixed atoms)))))))))

(defn sharing-site? [document id]
  (let [node (get-in document [:nodes id])
        [bond & more] (m/incident-bonds document id)]
    (and bond (empty? more) (attachment-site? document id)
         (= 1 (:order bond 1)) (not (m/dative-bond? bond))
         (not= id (m/wedged-atom bond)) (nil? (:abbreviation node)))))

(defn share-atom
  "Place a rigid fragment with its terminal atom shared by the host."
  [document fragment target {:keys [anchor angle turn allow-overlap?] :or {turn 0}}]
  (let [identity (construction/join-identity (get-in document [:nodes target]))
        compatible? #(and (sharing-site? fragment %)
                          (= identity (construction/join-identity (get-in fragment [:nodes %]))))
        anchor (or anchor (first (filter compatible? (sort (keys (:nodes fragment))))))]
    (when-not (and (sharing-site? document target) (compatible? anchor))
      (throw (ex-info "Choose matching terminal atoms with room for the join" {:atom target})))
    (let [{:keys [transform ring-collision]}
          (attachment-placement document fragment target anchor
                                {:angle angle :turn turn :share? true :clear? (not allow-overlap?)})]
      (when-not transform
        (throw (ex-info (stroke-obstruction-message "Template" ring-collision
                                                    "Template overlaps nearby artwork · Drag to aim or hold ⌘/Ctrl to place through")
                        {:atom target :ring-collision ring-collision :feature :template-attachment})))
      (let [[added items ids] (m/append-document document (m/transform-selection fragment #{} transform) [0 0])
            moving (ids [:nodes anchor])
            joined (construction/join-atoms added moving target items)
            replaced (- (m/hydrogens document target) (m/hydrogens joined target))]
        {:document joined :selection (m/molecular-items joined (m/component joined target))
         :shared-atom target :ids (assoc ids [:nodes anchor] target)
         :replaced-hydrogens (when (pos? replaced) {target replaced})}))))

(defn fusion-bond-order [bond]
  (when (and bond (#{:solid :bold} (:display bond :solid)) (not= :dash (:display2 bond)))
    (:order bond 1)))

(defn fusion-atom [document id]
  (when-let [node (get-in document [:nodes id])]
    (let [{:keys [elem charge radical isotope hydrogen-count]
           :or {elem :C charge 0 radical 0}} node
          drawn-stereo? (some #(= id (m/wedged-atom %)) (m/incident-bonds document id))]
      (when (and (atoms/simple-label? node) (nil? (:abbreviation node)) (not drawn-stereo?)
                 (not-any? #(contains? node %) [:mol-parity :tetrahedral-order :stereo-group :atom-map]))
        [elem (or charge 0) (or radical 0) isotope hydrogen-count (:valence node) (:mass-difference node)]))))

(defn fusion-edge [fragment target-order edge]
  (when-let [order (fusion-bond-order (get-in fragment [:bonds edge]))]
    (let [[a b :as from] (m/ends (get-in fragment [:bonds edge]))
          origin (get-in fragment [:nodes a :pos])
          axis (v/displacement origin (get-in fragment [:nodes b :pos]))
          faces (when (= order target-order) (ring-fills/edge-faces fragment from))]
      (when (and (seq faces) (> (v/len axis) 1e-8))
        {:edge edge :ends from :origin origin :axis axis :sides (set (keys faces))}))))

(defn fusion-site? [fragment id]
  (let [bond (get-in fragment [:bonds id])
        order (fusion-bond-order bond)]
    (and order (<= order 2) (fusion-edge fragment order id)
         (every? #(fusion-atom fragment %) (m/ends bond)))))

(defn join-sites? [fragment]
  (or (some #(attachment-site? fragment %) (keys (:nodes fragment)))
      (some #(fusion-site? fragment %) (keys (:bonds fragment)))))

(defn- fusion-pose [document fragment target [a b] {:keys [edge ends origin axis sides]}]
  (let [at (get-in document [:nodes a :pos])
        along (v/displacement at (get-in document [:nodes b :pos]))
        rotate (v/xform-from-to axis along)
        unrotate (v/xform-from-to along axis)
        transform #(v/translate at (rotate (v/displacement origin %)))
        reversed? (not= a (first (m/ends (get-in document [:bonds target]))))
        sides (if reversed? (into #{} (map bridges/opposite-side) sides) sides)
        interior (into [] (keep (fn [[id {:keys [pos]}]] (when-not (some #{id} ends) (transform pos)))) (:nodes fragment))
        side (if (= 1 (count sides)) (first sides)
                 (or (construction/side-toward document target (v/box-center (v/points-box interior))) :left))
        occupied (vec (dissoc (:nodes document) a b))
        length (v/len-squared along)
        contacts (volatile! #{})
        crowding (reduce (fn [sum point]
                           (reduce (fn [sum [id {:keys [pos]}]]
                                     (let [distance (/ (v/distance-squared point pos) length)]
                                       (when (< distance 0.01) (vswap! contacts conj id))
                                       (+ sum (/ 1 (+ 0.01 distance)))))
                                   sum occupied))
                         0 interior)]
    {:transform transform :side side :reversed? reversed? :crowding crowding
     :contacts @contacts :sides sides :interior interior :edge edge
     :to-local #(v/translate origin (unrotate (v/displacement at %)))
     :shared {[:nodes (first ends)] a [:nodes (second ends)] b [:bonds edge] target}}))

(defn- crossed-bonds [document target edges]
  (let [axes (mapv #(vector % (v/segment-box % 0)) edges)]
    (into #{}
          (keep (fn [[id bond]]
                  (let [axis (edge-points document bond)
                        bounds (v/segment-box axis 0)]
                    (when (some (fn [[moving box]]
                                  (and (v/boxes-intersect? bounds box)
                                       (crossings/crossing-point [axis moving]))) axes)
                      id))))
          (dissoc (:bonds document) target))))

(defn- apply-cycle-orders [document orders]
  (reduce-kv (fn [doc id order]
               (m/edit-bond doc id {:order order :double-side nil :display2 nil}))
             document orders))

(defn- fusion-obstruction [document fragment target {:keys [edge transform sides interior contacts to-local moving-orders]}]
  (let [ends (m/ends (get-in document [:bonds target]))
        occupied (some (ring-fills/edge-faces document ends) sides)
        fragment (apply-cycle-orders fragment moving-orders)
        strokes (transform-strokes transform (fragment-strokes fragment (vals (dissoc (:bonds fragment) edge))))
        edges (mapv first strokes)]
    (when-let [details (or (when occupied {:occupied-face (:points occupied)})
                           (when (seq contacts) {:colliding-atoms contacts})
                           (when-let [crossing (not-empty (crossed-bonds document target edges))]
                             {:crossing-bonds crossing})
                           (when-let [enclosed (not-empty
                                               (into #{} (keep (fn [[id {:keys [pos]}]]
                                                                 (when (ring-fills/shape-at fragment (to-local pos)) id)))
                                                     (apply dissoc (:nodes document) ends)))]
                             {:enclosed-atoms enclosed})
                           (when-let [found (some #(ring-fills/shape-at document %) interior)]
                             {:occupied-face (:points found)})
                           (stroke-obstruction document strokes (set ends)))]
      (assoc details :template-edges edges))))

(defn- pi-ring-demand [document id]
  (let [{:keys [elem charge radical valence hydrogen-count] :or {elem :C} :as node}
        (get-in document [:nodes id])
        order (m/bond-order document id)
        bonds (m/incident-bonds document id)
        demand (- order (count bonds))
        capacity (case demand
                   0 ({:N 3 :O 2 :S 2} elem)
                   1 ({:C 4 :N 3} elem)
                   nil)]
    (when (and capacity (atoms/simple-label? node) (nil? valence)
               (zero? (or charge 0)) (zero? (or radical 0))
               (<= (+ order (or hydrogen-count 0)) capacity)
               (every? #(and (#{1 2} (fusion-bond-order %)) (not (:query-order %)) (not (m/dative-bond? %))) bonds))
      demand)))

(defn- aromatic-fusion-ring [document edge]
  (let [seam (m/ends (get-in document [:bonds edge]))]
    (some (fn [{:keys [face]}]
            (when (#{5 6} (count face))
              (let [demands (mapv #(pi-ring-demand document %) face)
                    pi-sites (into #{} (keep (fn [[atom demand]] (when (= 1 demand) atom))) (map vector face demands))
                    bonds (select-keys (:bonds document) (map #(apply construction/edge-id document %) (aromatic/paired face)))
                    double-ends (frequencies (mapcat :nodes (filter #(= 2 (:order %)) (vals bonds))))]
                (when (and (= (if (= 6 (count face)) {1 6} {0 1, 1 4}) (frequencies demands))
                           (every? pi-sites seam)
                           (every? (fn [[atom demand]] (= demand (get double-ends atom 0))) (map vector face demands))
                           (not-any? #(pos? (:mol-stereo % 0)) (vals bonds)))
                  {:face face :pi-sites pi-sites :bonds bonds}))))
          (vals (ring-fills/edge-faces document seam)))))

(defn- pi-matchings [neighbours remaining]
  (if-let [site (first (sort remaining))]
    (for [other (sort (filter remaining (neighbours site)))
          matching (pi-matchings neighbours (disj remaining site other))]
      (conj matching #{site other}))
    [#{}]))

(defn- changed-cycle-orders [bonds edges doubles]
  (into {} (for [[id pair] edges
                 :let [order (if (doubles pair) 2 1)]
                 :when (not= order (get-in bonds [id :order] 1))]
             [id order])))

(defn- fused-pi-orders [fixed moving stationary-ends moving-ends edge]
  (let [fixed-node #(vector :fixed %)
        shared (zipmap moving-ends (map fixed-node stationary-ends))
        moving-node #(get shared % [:moving %])
        edges (fn [bonds node] (update-vals bonds #(into #{} (map node) (:nodes %))))
        fixed-edges (edges (:bonds fixed) fixed-node)
        moving-edges (edges (dissoc (:bonds moving) edge) moving-node)
        neighbours (aromatic/adjacency (concat (vals fixed-edges) (vals moving-edges)))
        pi-sites (into (set (map fixed-node (:pi-sites fixed))) (map moving-node) (:pi-sites moving))]
    ;; Count the seam once and give each pi site exactly one double bond.
    ;; Keep the stationary bond orders whenever the full fused system permits it.
    (first
     (sort-by (juxt (comp count :fixed-orders) (comp count :moving-orders))
              (for [doubles (pi-matchings neighbours pi-sites)]
                {:fixed-orders (changed-cycle-orders (:bonds fixed) fixed-edges doubles)
                 :moving-orders (changed-cycle-orders (:bonds moving) moving-edges doubles)})))))

(defn- saturated-fusion-edge? [document edge]
  (let [seam (m/ends (get-in document [:bonds edge]))]
    (and (= 1 (fusion-bond-order (get-in document [:bonds edge])))
         (some (fn [{:keys [face]}]
                 (every? (fn [[a b]]
                           (let [bond (get-in document [:bonds (construction/edge-id document a b)])]
                             (and (= 1 (fusion-bond-order bond)) (nil? (:query-order bond)))))
                         (aromatic/paired face)))
               (vals (ring-fills/edge-faces document seam))))))

(defn- preserve-fused-circles [document fixed moving target edge aromatic-faces remap]
  (let [[fixed-face moving-face]
        (or aromatic-faces
            (when (or (seq (:aromatic fixed)) (seq (:aromatic moving)))
              ;; Sharing a single edge with a saturated face leaves the existing pi path.
              [(when (and (seq (:aromatic fixed)) (saturated-fusion-edge? moving edge))
                 (:face (aromatic-fusion-ring fixed target)))
               (when (and (seq (:aromatic moving)) (saturated-fusion-edge? fixed target))
                 (:face (aromatic-fusion-ring moving edge)))]))
        sources (for [[source face node-id] [[fixed fixed-face identity] [moving moving-face remap]]
                      :when (and face (seq (:aromatic source)))
                      :let [edges (set (aromatic/edges face))]
                      system (mapcat :systems (m/aromatic-entries source))
                      :when (some #(= edges (set (aromatic/edges %))) (drawing/aromatic-faces source system))]
                  {:document source :system system :node-id node-id})]
    (if (seq sources)
      (circle-style/fuse-systems document (cond-> []
                                           fixed-face (conj fixed-face)
                                           moving-face (conj (mapv remap moving-face))) sources)
      document)))

(defn fusion-poses [document fragment target edge & [include-blocked?]]
  (let [host (get-in document [:bonds target])
        order (fusion-bond-order host)
        ends (m/ends host)]
    (when-not (and order (<= order 2) (> (apply v/distance (map #(get-in document [:nodes % :pos]) ends)) 1e-8))
      (throw (ex-info "Choose a single, double or aromatic bond with a visible span to fuse the template" {:bond target})))
    (let [fixed-ring (when (#{1 2} order) (aromatic-fusion-ring document target))]
      (for [edge-id (if edge [edge] (sort (keys (:bonds fragment))))
            :let [moving-ring (when fixed-ring (aromatic-fusion-ring fragment edge-id))
                  moving-order (fusion-bond-order (get-in fragment [:bonds edge-id]))
                  match (fusion-edge fragment (if moving-ring moving-order order) edge-id)]
            :when match
            host-ends [ends (vec (rseq ends))]
            :let [signatures (mapv #(fusion-atom document %) host-ends)
                  local (:ends match)]
            :when (and (every? some? signatures) (= signatures (mapv #(fusion-atom fragment %) local))
                       (every? true? (map (fn [a b]
                                            (let [room (construction/available-hydrogens document b)]
                                              (if moving-ring
                                                (and (pos? room) (pos? (construction/available-hydrogens fragment a)))
                                                (<= (- (m/bond-order fragment a) order) room))))
                                          local host-ends)))
            :let [phases (when moving-ring (fused-pi-orders fixed-ring moving-ring host-ends local edge-id))]
            :when (or (nil? moving-ring) phases)
            :let [pose (fusion-pose document fragment target host-ends match)]
            :when (or include-blocked? (empty? (:contacts pose)))]
        (if moving-ring
          (assoc (merge pose phases) :aromatic-faces [(:face fixed-ring) (:face moving-ring)]
                 :rephased? (boolean (or (seq (:fixed-orders phases)) (seq (:moving-orders phases))
                                         (not= order moving-order))))
          pose)))))

(defn- choose-fusion [document fragment reflected target {:keys [edge side reversed? allow-overlap?]}]
  (let [matching (fn [candidate]
                   (for [pose (sort-by :crowding (fusion-poses document candidate target edge true))
                         :when (and (or (nil? side) (= side (:side pose)))
                                    (or (nil? reversed?) (= reversed? (:reversed? pose))))]
                     (cond-> pose
                       (or (not allow-overlap?) (seq (:contacts pose)))
                       (assoc :obstruction (fusion-obstruction document candidate target pose)))))
        poses (matching fragment)
        ready (first (remove :obstruction poses))
        other (when (and (not ready) @reflected) (matching @reflected))]
    {:fragment (if ready fragment (when (seq other) @reflected))
     :pose (or ready (first (remove :obstruction other)))
     :blocked (when-not ready (first (concat poses other)))}))

(defn fuse
  "Fit a template edge onto the target edge without replacing the target atoms or bond."
  [document fragment target {:keys [reverse? allow-overlap?] :as options}]
  (let [reflected (delay (when (seq (:bonds fragment)) (arrange/reflect fragment (m/all-items fragment) :y)))
        original (choose-fusion document fragment reflected target
                                (cond-> options reverse? (dissoc :allow-overlap?)))
        original (if (and reverse? allow-overlap? (nil? (:pose original)))
                   (choose-fusion document fragment reflected target options)
                   original)
        reversed (when-let [{:keys [edge side reversed?]} (and reverse? (:pose original))]
                   (choose-fusion document fragment reflected target
                                  (assoc options :edge edge :side side :reversed? (not reversed?))))
        {:keys [fragment pose blocked]} (or reversed original)
        {:keys [transform shared side fixed-orders moving-orders aromatic-faces]} pose]
    (when-not pose
      (if-let [{:keys [obstruction side contacts]} blocked]
        (throw (ex-info (cond
                          (:crossing-bonds obstruction) "Template would cross an existing bond"
                          (:enclosed-atoms obstruction) "Template would enclose existing atoms"
                          (:occupied-face obstruction) "A ring already occupies this side"
                          (seq contacts) "Template vertices overlap existing atoms"
                          :else (stroke-obstruction-message "Template" obstruction "A ring already occupies this side"))
                        {:feature :template-fusion :bond target :side side :ring-collision obstruction
                         :coincident? (boolean (seq contacts))}))
        (throw (ex-info (if reversed
                          "This template edge cannot fuse with its ends reversed"
                          "Choose a compatible template ring edge with matching atoms and bond order, and room for the new bonds")
                        {:bond target}))))
    (let [placed (-> (m/transform-selection fragment #{} transform) (apply-cycle-orders moving-orders))
          [appended selection ids] (m/append-document (apply-cycle-orders document fixed-orders) placed [0 0] shared)
          appended (preserve-fused-circles appended document fragment target (:edge pose) aromatic-faces #(ids [:nodes %]))]
      {:document (m/retain-groups appended) :selection selection :fusion target :side side})))

(defn- ring-side [document bond]
  (let [faces (ring-fills/edge-faces document (m/ends bond))]
    (when (= 1 (count faces)) (ffirst faces))))

(defn moving-ring [document edge selection]
  (when (and (every? #(#{:nodes :bonds} (first %)) selection) (fusion-site? document edge))
    (let [bond (get-in document [:bonds edge])
          atoms (m/component document (first (m/ends bond)))]
      (when (or (nil? selection) (= atoms (m/selection-nodes document selection)))
        (let [items (m/molecular-items document atoms)
              fragment (m/selected-document document items)
              [a b :as axis] (edge-points fragment bond)]
          (when (ring-side fragment bond)
            {:edge edge :items items :fragment fragment :axis axis
             :midpoint (v/scale (v/translate a b) 0.5)
             :stationary (-> document
                             (update :nodes #(apply dissoc % atoms))
                             (update :bonds #(apply dissoc % (keys (:bonds fragment)))))}))))))

(defn fuse-moving-ring
  "Share the two ends and bond of a selected ring with an existing ring edge."
  [document {:keys [edge items fragment axis stationary]} target & [{:keys [fit?]}]]
  (let [bond (get-in stationary [:bonds target])
        inside (when (fusion-site? stationary target) (ring-side stationary bond))]
    (when-not inside
      (throw (ex-info "Choose the outside edge of another ring" {:bond target})))
    (let [old-length (apply v/distance axis)
          new-length (apply v/distance (edge-points stationary bond))
          resize? (> (abs (- new-length old-length)) 0.01)
          [to] (m/ends bond)
          _ (when (and resize? (not fit?))
              (throw (ex-info "Both ring edges need the same bond length or an explicit fit" {:bond target})))
          poses (for [pose (fusion-poses stationary fragment target edge) :when (not= inside (:side pose))]
                  (assoc pose :obstruction (fusion-obstruction stationary fragment target pose)))
          {:keys [transform shared fixed-orders moving-orders aromatic-faces rephased?]} (first (remove :obstruction poses))]
      (when-not shared
        (if-let [collision (some (fn [{:keys [obstruction]}]
                                  (when (some (comp seq obstruction) [:overlapping-artwork :colliding-atoms :mechanism-arrows])
                                    obstruction)) poses)]
          (throw (ex-info (stroke-obstruction-message "Fused rings" collision nil) {:bond target :ring-collision collision}))
          (throw (ex-info "These edges cannot be fused with matching atoms, bond order and room for both rings" {:bond target}))))
      (let [pairs (into {} (keep (fn [[[kind id] matched]] (when (= kind :nodes) [id matched]))) shared)
            touched (into (set (keys pairs)) (vals pairs))
            touched-items (into (into #{[:bonds edge] [:bonds target]} (map #(vector :nodes %)) touched)
                                (map #(vector :bonds %)) (concat (keys fixed-orders) (keys moving-orders)))
            _ (when (some #(and (#{:unsupported-chemistry :unsupported-mol} (:kind %))
                                (or (nil? (:items %)) (some touched-items (:items %)))) (:warnings document))
                (throw (ex-info "Resolve the source atom or bond annotations before fusing rings" {:bond target})))
            merged (-> document (m/transform-selection items transform)
                       (apply-cycle-orders fixed-orders) (apply-cycle-orders moving-orders)
                       (m/merge-atom-pairs pairs {edge target}))
            merged (preserve-fused-circles merged stationary fragment target edge aromatic-faces #(get pairs % %))
            receiving (set (vals pairs))
            merged (drawing/reflow-imported-labels document merged receiving)
            merged (mechanism-arrows/refit-merged-anchors document merged receiving)
            step-ids #(into #{} (mapcat (fn [[scheme steps]] (map (fn [step] [scheme (:id step)]) steps))) (:schemes %))]
        (when (or (not= (count (:objects document)) (count (:objects merged)))
                  (not= (step-ids document) (step-ids merged)))
          (throw (ex-info "Fusing these rings would remove an existing reaction or repeat unit" {:bond target})))
        (cond-> {:document merged :selection (m/molecular-items merged (m/component merged to))
                 :target target :kind :bonds :shared shared :rephased? rephased?}
          resize? (assoc :fit-scale (/ new-length old-length)))))))
