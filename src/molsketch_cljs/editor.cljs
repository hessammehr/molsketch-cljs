(ns molsketch-cljs.editor
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.alternative-groups :as alternatives]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.circle-style :as circle-style]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.embedded-artwork :as artwork]
            [molsketch-cljs.formula-text :as formula-text]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.history :as h]
            [molsketch-cljs.math-formula :as math-formula]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.pick-bounds :as pick-bounds]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.reaction-edit :as reaction-edit]
            [molsketch-cljs.reaction-extension :as extension]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reaction-layout :as reaction-layout]
            [molsketch-cljs.reaction-suggestions :as reaction-suggestions]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.repeat-units :as repeat-units]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.selection :as selection :refer [covering-object]]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn create [document & [filename]]
  (cond-> {:history (h/create document) :selection #{} :tool :select :hover nil
           :view {:x -20 :y -20 :zoom 2.5} :size [900 600]}
    filename (assoc :drawing-bookmarks (sorted-map 0 {:filename filename}))))

(defn centered-view [[x y] zoom [width height]]
  {:zoom zoom :x (- x (/ width (* 2 zoom))) :y (- y (/ height (* 2 zoom)))})

(defn fitted-view [[left top right bottom] [width height :as size]]
  (let [available #(max 1 (- % (* 2 (min 40 (/ % 5)))))
        zoom (min 5 (/ (available width) (max 40 (- right left)))
                   (/ (available height) (max 40 (- bottom top))))]
    (centered-view [(/ (+ left right) 2) (/ (+ top bottom) 2)] zoom size)))

(defn fitted-views-beside-control
  "Try each side of a floating control, keeping the fitted zoom if there is room."
  [[left top right bottom :as bounds] [width height :as size] {:keys [zoom]} [control-width control-height]]
  (let [margin 6
        clearance 8
        horizontal (+ margin control-width clearance)
        vertical (+ margin control-height clearance)
        edge-x (- width margin)
        edge-y (- height margin)
        areas [[margin vertical edge-x edge-y]
               [margin margin edge-x (- height vertical)]
               [margin margin (- width horizontal) edge-y]
               [horizontal margin edge-x edge-y]]
        [x y] (v/box-center bounds)
        centre (v/scale size 0.5)]
    (map second
         (sort-by first
                  (for [[l t r b :as area] areas
                        :let [w (- r l) h (- b t)] :when (and (pos? w) (pos? h))
                        :let [scale (min zoom (/ w (max 1 (- right left))) (/ h (max 1 (- bottom top))))
                              [screen-x screen-y :as position] (v/box-center area)]]
                    [[(- scale) (v/distance-squared centre position)]
                     {:zoom scale :x (- x (/ screen-x scale)) :y (- y (/ screen-y scale))}])))))

(defn- reveal-padding [[width height]]
  (min 18 (/ (min width height) 4)))

(defn reveal-bounds
  "Pan bounds into view, zooming out when they cannot fit at the current scale."
  [{:keys [x y zoom] :as view} [width height :as size] [left top right bottom :as box]]
  (let [padding (reveal-padding size)
        fitting-zoom (min (/ (- width (* 2 padding)) (max 1 (- right left)))
                          (/ (- height (* 2 padding)) (max 1 (- bottom top))))
        origin (fn [current low high extent]
                 (max (- high (/ (- extent padding) zoom))
                      (min current (- low (/ padding zoom)))))]
    (if (< fitting-zoom zoom)
      (centered-view (v/box-center box) fitting-zoom size)
      (assoc view :x (origin x left right width) :y (origin y top bottom height)))))

(defn view-point [{:keys [x y zoom]} offset]
  (v/translate [x y] (v/scale offset (/ 1 zoom))))

(defn- placement-viewport [{:keys [view size]}]
  (let [pad (reveal-padding size)]
    (into (view-point view [pad pad]) (view-point view (mapv #(- % pad) size)))))

(defn view-center [{:keys [view size]}]
  (view-point view (v/scale size 0.5)))

(defn- view-bookmark [state]
  {:center (view-center state) :zoom (get-in state [:view :zoom])})

(defn track-pointer [{:keys [view pointer-offset ring-preview-paused? arrow-preview-paused? bond-preview-paused] :as state}
                     point modifiers]
  (let [{:keys [x y zoom]} view
        offset (v/scale (v/displacement [x y] point) zoom)
        moved? (or (nil? pointer-offset) (> (v/distance-squared pointer-offset offset) 1e-6))]
    (cond-> (assoc state :pointer-offset offset :pointer-modifiers modifiers)
      moved? (dissoc :bond-edit-warning)
      (and ring-preview-paused? moved?) (dissoc :ring-preview-paused?)
      (and arrow-preview-paused? moved?) (dissoc :arrow-preview-paused?)
      (and (= ::until-pointer-moves bond-preview-paused) moved?) (dissoc :bond-preview-paused))))

(defn pointer-position [{:keys [view size pointer-offset]}]
  (when (and pointer-offset (selection/inside-box? (into [0 0] size) pointer-offset))
    (view-point view pointer-offset)))

(defn document [state]
  ;; The inline field paints caption drafts. Their placement and prospective edits stay in :text-edit.
  (or (get-in state [:text-edit :base])
      (when-let [{:keys [preview before? inspecting? inspection-aromatic]} (:structure-preview state)]
        (when-not before?
          (cond-> preview inspecting? (assoc :aromatic inspection-aromatic))))
      (get-in state [:branch-edit :preview])
      (get-in state [:atom-edit :preview]) (get-in state [:arrow-edit :preview]) (get-in state [:bond-edit :preview])
      (get-in state [:style-edit :preview]) (get-in state [:math-edit :preview]) (get-in state [:caption-format :preview])
      (get-in state [:repeat-edit :preview])
      (get-in state [:number-edit :preview])
      (get-in state [:transform-edit :preview]) (get-in state [:reaction-edit :layout-preview])
      (when-let [draft (:reaction-edit state)] (reaction-edit/preview-artwork draft))
      (get-in state [:alternative-edit :preview :document])
      (get-in state [:reaction-extension :preview :document])
      (get-in state [:gesture :preview]) (get-in state [:nudge :preview]) (get-in state [:history :present])))

(defn zoomed-view [{:keys [view size] :as state} [px py] factor]
  (if (= 1 factor)
    view
    (let [{:keys [x y zoom]} view
          requested (* zoom factor)
          ;; Leave room to zoom out even when a large drawing fits below the usual minimum.
          fitted (when (< requested 0.2)
                   (:zoom (fitted-view (arrange/bounds (document state) nil) size)))
          minimum (if fitted (min 0.2 (/ fitted 4)) 0.2)
          next-zoom (min (max 20 zoom) (max (min minimum zoom) requested))
          ratio (/ zoom next-zoom)]
      (if (= zoom next-zoom)
        view
        {:zoom next-zoom :x (+ px (* (- x px) ratio)) :y (+ py (* (- y py) ratio))}))))

(defn drawing-colour [state]
  (or (:drawing-colour state) (:color (drawing/style (document state) {}))))

(defn- with-drawing-colour [state item]
  (if-let [colour (:drawing-colour state)] (m/restyle item {:color colour}) item))

(defn- colour-new-items [state before after]
  (if-let [colour (:drawing-colour state)]
    (let [items (for [kind [:nodes :bonds :objects]
                      :let [previous (kind before) current (kind after)]
                      :when (not (identical? previous current))
                      id (keys current) :when (not (contains? previous id))]
                  [kind id])]
      (m/style-items after items {:color colour}))
    after))

(defn- reaction-spacing-message [{:keys [blocked? separator-blocked? covered-arrow? separator-artwork arrow-crossing?]}]
  (cond arrow-crossing? "A linked arrow stays in place to avoid a crossing"
        covered-arrow? "Foreground artwork blocks the linked arrow"
        blocked? "Leave more space between the molecules for the linked arrow"
        (seq separator-artwork) "Foreground artwork blocks the linked plus sign"
        separator-blocked? "Leave more space between the molecules for the linked plus sign"))

(defn- reflow-annotations [before after & [options]]
  (let [after (m/retain-arrow-anchors (annotations/retain-lone-pairs before after))]
    (mechanism-arrows/reflow-edited-ink before after options)))

(defn- drawing-start [views history]
  ;; Each key is the first history depth of a drawing opened or created in this session.
  (or (when views (ffirst (rsubseq views <= (count (:past history))))) 0))

(defn opened-filename [{:keys [drawing-bookmarks history]}]
  (get-in drawing-bookmarks [(drawing-start drawing-bookmarks history) :filename]))

(defn- clear-drawing-transfers [state]
  (dissoc state :pending-imports :pending-open :last-insert :paste-placement? :transfer-request :transfer-details))

(defn report-open [state text]
  (assoc state :message {:open-result text}))

(defn open-message [state]
  (if-let [filename (get-in state [:pending-open :filename])]
    (str "Opening " filename "…")
    (get-in state [:message :open-result])))

(defn- dismiss-open-result [state]
  (cond-> state (get-in state [:message :open-result]) (dissoc :message)))

(defn- clear-hover-message [state]
  (cond-> state (nil? (get-in state [:message :open-result])) (dissoc :message)))

(defn- record-document [{:keys [history drawing-bookmarks] :as state} document spacing-message
                        & [{:keys [replace? force?]}]]
  (let [document (if replace? document (analysis/reconcile (:present history) document))
        items (m/all-items document)
        updated (h/commit history document force?)]
    (-> state dismiss-open-result (assoc :history updated)
        (assoc :reaction-spacing-message spacing-message)
        (dissoc :gesture :symbol-hover :ring-interior-hover :symbol-selection :nudge :atom-edit :bond-edit :style-edit :arrow-edit :stereo-edit :text-edit :caption-format :repeat-edit
                :transform-edit :alignment :branch-edit :reaction-edit :reaction-extension :bridge :structure-preview
                :stereocentre-edit :alternative-edit :math-edit :condense-edit :molecular-properties :sdf-edit
                :structure-search :similar-selection :chemistry-issue :chemistry-check :bond-preview-paused :blocked-arrow-message :arrow-preview-paused?
                :pending-arrow :bond-edit-warning)
        (update :selection #(m/expand-selection document (selection/retain-items % items)))
        (update :hover #(when (items %) %))
        (cond-> (and drawing-bookmarks (seq (:future history)) (not (identical? history updated)))
          (assoc :drawing-bookmarks (into (sorted-map) (subseq drawing-bookmarks <= (count (:past history)))))))))

(defn- prepare-edit [previous document & [reaction-base]]
  (let [mapped (reactions/retain-compatible-atom-maps document previous)
        removed-maps? (not= (:schemes document) (:schemes mapped))
        document (if (identical? (:bonds mapped) (:bonds previous)) mapped
                    (-> mapped m/retain-brackets m/synchronize-groups m/reconcile-schemes (ring-fills/reconcile previous)))
        {:keys [document] :as reflow} (reaction-geometry/reflow-edited-participants
                                      (or reaction-base previous) (reflow-annotations previous document))
        document (cip/discard-cold-values previous document)]
    {:document (if (seq (:aromatic document)) (m/retain-aromatic document) document)
     :spacing (reaction-spacing-message reflow) :removed-maps? removed-maps?
     :arrow-artwork (:arrow-artwork reflow)}))

(defn commit [state document & [reaction-base]]
  (let [{:keys [document spacing removed-maps?]} (prepare-edit (get-in state [:history :present]) document reaction-base)
        edit (or (:gesture state) (:nudge state) (:atom-edit state) (:bond-edit state) (:branch-edit state) (:structure-preview state))
        spacing (or spacing (:reaction-spacing-message edit))]
    (cond-> (record-document state document spacing)
      removed-maps? (assoc :message "Incompatible atom maps removed"))))

(defn set-shape-style [state targets flag enabled?]
  (let [doc (document state)
        eligible (filter #(shapes/appearance-option? (get-in doc %) flag) targets)]
    (if (seq eligible)
      (commit state (reduce #(update-in %1 %2 shapes/with-appearance {flag enabled?}) doc eligible))
      state)))

(defn replace-document [state document & [filename]]
  ;; Equal artwork opened under a different name is a separate drawing.
  (let [history (:history state)
        next (-> (assoc state :selection #{} :hover nil)
                 (record-document document nil {:replace? true :force? (not= filename (opened-filename state))})
                 clear-drawing-transfers
                 ;; Fitting a newly opened drawing must not repick at the previous drawing's pointer.
                 (dissoc :cursor :pointer-offset :pointer-modifiers
                         :template :template-point :template-preview :template-modifiers :touch)
                 (cond-> (= :template (:tool state)) (assoc :tool :select)))
        updated (:history next)]
    (cond-> next
      (not (identical? history updated))
      (update :drawing-bookmarks
              (fn [bookmarks]
                (-> (or bookmarks (sorted-map))
                    (update (drawing-start bookmarks history) merge (view-bookmark state))
                    (assoc (count (:past updated)) (when filename {:filename filename}))))))))

(defn- view-before-frame [{:keys [view] :as state} edit]
  (let [{:keys [framed-view previous-view]} (state edit)]
    (if (= view framed-view) previous-view view)))

(defn- frame-layout [state edit bounds]
  (let [previous (view-before-frame state edit)
        framed (reveal-bounds previous (:size state) bounds)]
    (-> (assoc state :view framed)
        (update edit assoc :frame-bounds bounds :framed-view framed :previous-view previous))))

(defn- unframe-layout [state edit]
  (-> (assoc state :view (view-before-frame state edit))
      (update edit dissoc :frame-bounds :framed-view :previous-view)))

(defn cancel [state]
  (cond-> (dissoc state :gesture :symbol-hover :ring-interior-hover :symbol-selection :nudge :atom-edit :bond-edit :style-edit :arrow-edit :stereo-edit :text-edit :caption-format :repeat-edit
                  :transform-edit :alignment :branch-edit :template-preview :reaction-extension :bridge :structure-preview
                  :stereocentre-edit :alternative-edit :number-edit :math-edit :condense-edit :molecular-properties :sdf-edit :structure-search
                  :paste-placement? :chemistry-issue :chemistry-check :bond-preview-paused :import-drop :blocked-arrow-message :arrow-preview-paused?
                  :pending-arrow :similar-selection :bond-edit-warning)
    (get-in state [:message :open-result]) dismiss-open-result
    (:alternative-edit state) (assoc :message "R-group cancelled")
    (:stereocentre-edit state) (assoc :message "Stereocentre edit cancelled")
    (:nudge state) (assoc :message "Move cancelled")
    (:similar-selection state) (assoc :tool (get-in state [:similar-selection :tool]) :hover nil :message nil)
    (:alignment state) (assoc :message (case (get-in state [:alignment :mode])
                                        (:stroke-style :arrow-stroke) "Stroke match cancelled"
                                        :text-size (if (get-in state [:alignment :includes-labels?])
                                                     "Text size match cancelled" "Caption size match cancelled")
                                        "Alignment cancelled"))
    (:branch-edit state) (assoc :message (case (get-in state [:branch-edit :operation])
                                           :flip-alkene "Alkene flip cancelled"
                                           :reflect "Branch reflection cancelled"
                                           "Branch rotation cancelled"))
    (:reaction-extension state) (assoc :view (view-before-frame state :reaction-extension) :message "Step placement cancelled")
    (get-in state [:structure-preview :frame-bounds]) (assoc :view (view-before-frame state :structure-preview))
    (get-in state [:transform-edit :frame-bounds]) (assoc :view (view-before-frame state :transform-edit))
    (= :bond (get-in state [:gesture :mode])) (dissoc :hover)
    (#{:bond :chain :ring :shape :template :box :lasso} (get-in state [:gesture :mode]))
    (assoc :selection (get-in state [:gesture :before-selection]))))

(defn nudge-ready? [state]
  (and (or (seq (:selection state)) (:symbol-selection state)) (#{:select :lasso} (:tool state))
       (not-any? state [:gesture :atom-edit :bond-edit :style-edit :arrow-edit :stereo-edit :reaction-edit :reaction-extension :template-panel
                        :condense-edit :text-edit :caption-format :math-edit :repeat-edit :transform-edit :alignment :branch-edit
                        :structure-input :structure-preview :alternative-edit :number-edit :sdf-edit :structure-search :similar-selection])))

(defn inline-source-active? [state]
  (or (:text-edit state) (:math-edit state)))

(defn editing? [state]
  (boolean
   (or (and (= :bridge (:tool state)) (get-in state [:bridge :start]))
       (some state [:gesture :nudge :atom-edit :bond-edit :style-edit :arrow-edit :stereo-edit
                    :text-edit :caption-format :math-edit :repeat-edit :transform-edit :alignment :branch-edit :reaction-extension :reaction-edit
                    :template-panel :template-preview :condense-edit :structure-input :structure-preview :alternative-edit :number-edit
                    :sdf-edit :structure-search :similar-selection]))))

(defn place-analysis-caption [state show]
  (let [{:keys [base data selection]} (:molecular-properties state)]
    (if (and data (identical? base (get-in state [:history :present])) (not (editing? state)))
      (let [{:keys [document id reveal]} (analysis/add-caption base selection data {:show show :viewport (placement-viewport state)})]
        (cond-> (assoc (commit state document) :tool :select :selection #{[:objects id]} :hover nil
                       :message "Live analysis caption added")
          reveal (assoc :view (reveal-bounds (:view state) (:size state) reveal))))
      state)))

(defn begin-sdf-edit [state [kind id]]
  (let [base (document state)
        atom (case kind :nodes id :bonds (first (m/ends (get-in base [:bonds id]))) nil)]
    (if-let [{:keys [record]} (sdf-data/record-source base atom)]
      (assoc (cancel state) :sdf-edit {:base base :atom atom :title (or (:name record) "")
                                      :fields (mapv vec (sort-by key (:properties record)))
                                      :items (m/molecular-items base (:nodes record))
                                      :components (count (filter #(some % (:nodes record)) (m/components base)))}
             :hover nil :message nil)
      state)))

(defn finish-sdf-edit [state apply?]
  (let [{:keys [base atom title fields] :as draft} (:sdf-edit state)
        state (dissoc state :sdf-edit)]
    (cond
      (or (not apply?) (nil? base)) state
      (not (identical? base (get-in state [:history :present])))
      (assoc state :message "The drawing changed. Open its SDF data again.")
      :else (try
              (let [updated (sdf-data/set-record base atom title fields)]
                (if (identical? base updated) state
                  (assoc (commit state updated) :message "SDF data updated")))
              (catch cljs.core.ExceptionInfo error
                (assoc state :sdf-edit (assoc draft :error (ex-message error))))))))

(defn preview-structure [state document summary]
  (let [{:keys [base]} (:structure-preview state)
        document (mechanism-arrows/reflow-edited-ink base document)
        {:keys [document] :as reflow} (reaction-geometry/reflow-edited-participants base document)]
    (update state :structure-preview assoc :preview document :summary summary
            :reaction-spacing-message (reaction-spacing-message reflow))))

(defn set-chair-options [state options]
  (let [{:keys [base chair-bond]} (:structure-preview state)
        atom (first (m/ends (get-in base [:bonds chair-bond])))
        items (m/molecular-items base (m/component base atom))
        bounds (v/points-box (mapcat #(v/box-corners (arrange/bounds % items)) (cons base options)))]
    (-> (assoc-in state [:structure-preview :chair-options] options)
        (frame-layout :structure-preview bounds))))

(defn flip-chair-preview [state]
  (let [{:keys [chair-options chair-index summary]} (:structure-preview state)]
    (if (next chair-options)
      (let [index (if (= 1 chair-index) 0 1)]
        (-> (preview-structure state (chair-options index) summary)
            (update :structure-preview assoc :chair-index index :before? false)))
      state)))

(defn begin-circle-edit [state face]
  (let [base (document state)]
    (if-let [entry (circle-style/site base face)]
      (let [{:keys [r stroke-width stroke]} (second (:shape entry))
            display #(.toFixed % 3)
            fields {:radius (display r) :line-width (display stroke-width) :color (str/upper-case stroke)}]
        (assoc (cancel state) :hover nil :message nil
               :structure-preview {:base base :selection (:selection state) :floating? true
                                   :circle-edit {:face face :fields fields}}))
      state)))

(defn change-circle-edit [state fields]
  (let [{:keys [base circle-edit]} (:structure-preview state)
        state (-> state
                  (update-in [:structure-preview :circle-edit]
                             #(-> % (update :fields merge fields) (update :edited merge fields)))
                  (update :structure-preview dissoc :before? :error :preview :summary :focus-drawer?))
        edits (get-in state [:structure-preview :circle-edit :edited])]
    (try
      (let [properties (update-vals (dissoc edits :color) #(when-not (str/blank? %) (js/Number %)))
            colour (when-some [value (:color edits)]
                     (or (ring-fills/hex-colour value)
                         (throw (ex-info "Use a six-digit hex colour" {}))))
            properties (cond-> properties (contains? edits :color) (assoc :color colour))
            revised (circle-style/change-circle base (:face circle-edit) properties)]
        (if (= revised base) state
          (preview-structure state revised "Delocalisation circle updated")))
      (catch :default error (assoc-in state [:structure-preview :error] (.-message error))))))

(defn begin-ring-fill-edit [state face]
  (let [base (document state)
        colour (some-> (get-in base [:ring-fills face]) str/upper-case)]
    (assoc (cancel state) :hover nil :message nil
           :structure-preview {:base base :selection (:selection state) :floating? true
                               :ring-fill-edit {:face face :colour colour :hex colour}})))

(defn preview-ring-fill [state value]
  (if-let [face (get-in state [:structure-preview :ring-fill-edit :face])]
    (let [base (get-in state [:structure-preview :base])
          colour (some-> value ring-fills/hex-colour)
          state (update-in state [:structure-preview :ring-fill-edit] #(-> % (assoc :hex value) (dissoc :sample)))]
      (if (and value (nil? colour))
        (assoc-in state [:structure-preview :error] "Use a six-digit hex colour.")
        (update state :structure-preview
                (fn [draft]
                  (cond-> (-> draft (dissoc :error :preview :summary)
                              (assoc-in [:ring-fill-edit :colour] colour))
                    (not (ring-fills/fill-matches? base face colour))
                    (assoc :preview (ring-fills/set-fill base face colour)
                           :summary (if colour "Ring fill applied" "Ring fill cleared")))))))
    state))

(defn geometry-preview? [{:keys [insertion removal expansion]}]
  (or (some? insertion) (some? removal) (some? expansion)))

(defn- record-expansion [state document {:keys [items spacing removed-maps?]}]
  (-> (record-document state document spacing)
      (assoc :hover nil :selection (m/expand-selection document items)
             :message (if removed-maps? "Expanded abbreviations · Incompatible atom maps removed"
                          "Abbreviations expanded"))))

(defn finish-structure-preview [state apply?]
  (let [{:keys [base selection preview summary insertion removal expansion obstacles allow-overlap? floating? error]}
        (:structure-preview state)]
    (cond
      (not apply?) (-> state (assoc :view (view-before-frame state :structure-preview)) (dissoc :structure-preview))
      (not= [base selection] [(get-in state [:history :present]) (:selection state)])
      (assoc (finish-structure-preview state false) :message "The drawing or selection changed. Start the edit again.")
      (and floating? error) state
      (and preview (or allow-overlap? (nil? obstacles)))
      (if expansion
        (record-expansion state preview expansion)
        (cond-> (assoc (commit state preview) :message summary)
          insertion (assoc :selection (m/expand-selection preview #{[:nodes (:atom insertion)]})
                           :message (str "Inserted " (name (:element insertion))))
          removal (assoc :selection (m/expand-selection preview #{[:bonds (:bond removal)]})
                         :message "Atom removed and bonds reconnected")))
      floating? (finish-structure-preview state false)
      :else state)))

(defn dismiss-structure-preview [state]
  (let [{:keys [apply-after-on-dismiss? preview before?]} (:structure-preview state)]
    (finish-structure-preview state (and apply-after-on-dismiss? preview (not before?)))))

(defn- blocked-structure-edit [state operation error]
  (let [{:keys [ring-size feature] :as details} (ex-data error)]
    (if (or ring-size (= :mechanism-clearance feature))
      (-> state
          (update-in [:structure-preview operation] merge (select-keys details [:ring-size :fixed :bend]))
          (update :structure-preview #(-> % (dissoc :obstacles :allow-overlap?)
                                          (assoc :before? true :preview nil :pending-label (ex-message error)))))
      (throw error))))

(defn- ring-resize-summary [{:keys [ring-size shared-edge shared-edges shared-atom shared-atoms clear-fit?]} action]
  (when ring-size
    (str ring-size "-membered ring · "
         (cond
           clear-fit? "Fitted around nearby artwork"
           (and shared-edges (or shared-atom shared-atoms)) "Fused and spiro junctions stay fixed"
           shared-edges "Shared edges stay fixed"
           shared-edge "Shared edge stays fixed"
           (= 2 (count shared-atoms)) "Both shared atoms stay fixed"
           (seq shared-atoms) "Shared atoms stay fixed"
           shared-atom "Shared atom stays fixed"
           :else (str "Click " action " or press Enter")))))

(defn- preview-resize [state document summary ring-size]
  (let [state (preview-structure state document summary)
        {:keys [base preview]} (:structure-preview state)
        obstacles (when ring-size (arrange/ring-resize-obstacles base preview))]
    (cond-> (update state :structure-preview dissoc :pending-label :obstacles :allow-overlap?)
      obstacles (update :structure-preview assoc :obstacles obstacles
                        :summary (if (seq (:arrow-obstacles obstacles))
                                   (arrange/branch-obstruction-message "Ring resize" obstacles)
                                   (str "Ring resize would overlap " (arrange/branch-obstruction obstacles)))))))

(defn preview-bond-insertion [state changes]
  (let [{:keys [base insertion]} (:structure-preview state)
        {:keys [bond element] :as options} (merge insertion changes)]
    (try
      (let [{:keys [document fixed bend atom conflicts ring-size] :as result} (arrange/insert-atom-into-bond base bond options)
            summary (if (pos? conflicts) "Preview overlaps nearby artwork"
                        (or (ring-resize-summary result "Insert") "120° link · Click Insert or press Enter"))]
        (-> state
            (update :structure-preview assoc :before? false
                    :insertion (assoc options :fixed fixed :bend bend :atom atom :ring-size ring-size))
            (preview-resize document summary ring-size)))
      (catch cljs.core.ExceptionInfo error (blocked-structure-edit state :insertion error)))))

(defn begin-bond-insertion [state bond]
  (let [state (cancel state)
        base (document state)
        selection #{[:bonds bond]}]
    (-> state
        (assoc :selection selection :hover nil :tool :select
               :structure-preview {:base base :selection selection :title "Insert atom"
                                   :apply-label "Insert" :insertion {:bond bond :element :C}})
        (preview-bond-insertion {}))))

(defn swap-insertion-side [state]
  (let [{:keys [base insertion]} (:structure-preview state)
        {:keys [bond fixed]} insertion
        other (first (remove #{fixed} (m/ends (get-in base [:bonds bond]))))]
    (preview-bond-insertion state {:fixed other :bend nil})))

(defn flip-insertion-bend [state]
  (preview-bond-insertion state {:bend (if (= :left (get-in state [:structure-preview :insertion :bend])) :right :left)}))

(defn- preview-linker-removal [state fixed]
  (let [{:keys [base removal]} (:structure-preview state)]
    (try
      (let [{:keys [document bond fixed conflicts ring-size] :as result} (arrange/remove-linker base (:atom removal) fixed)
            summary (if (pos? conflicts) "Preview overlaps nearby artwork"
                        (or (ring-resize-summary result "Remove") "Connected by one bond · Click Remove or press Enter"))]
        (-> state
            (update :structure-preview assoc :before? false
                    :removal (assoc removal :bond bond :fixed fixed :ring-size ring-size))
            (preview-resize document summary ring-size)))
      (catch cljs.core.ExceptionInfo error (blocked-structure-edit state :removal error)))))

(defn begin-linker-removal [state atom]
  (let [state (cancel state)
        base (document state)
        selection #{[:nodes atom]}]
    (-> state
        (assoc :selection selection :hover nil :tool :select
               :structure-preview {:base base :selection selection :title "Remove atom and reconnect"
                                   :apply-label "Remove" :removal {:atom atom}})
        (preview-linker-removal nil))))

(defn swap-removal-side [state]
  (let [{:keys [base removal]} (:structure-preview state)
        {:keys [atom fixed]} removal
        other (first (disj (m/neighbours base atom) fixed))]
    (preview-linker-removal state other)))

(defn preview-repeat [state settings]
  (let [{:keys [base selection anchor bracket-items] :as draft} (merge (dissoc (:repeat-edit state) :preview :error) settings)]
    (try
      (let [preview (repeat-units/save base selection (select-keys draft [:shape :label :connectivity]))
            items (or bracket-items (into #{} (comp (remove #(contains? (:objects base) %)) (map #(vector :objects %)))
                                           (keys (:objects preview))))]
        (assoc state :repeat-edit (assoc draft :preview preview :bracket-items items :anchor (or anchor preview))))
      (catch :default error (assoc state :repeat-edit (assoc draft :error (.-message error)))))))

(defn begin-repeat [state & [items]]
  (let [state (cancel state)
        base (document state)
        selection (or items (:selection state))]
    (try
      (let [marks (repeat-units/selected-unit base selection)]
        (-> state
            (assoc :repeat-edit (cond-> (assoc (repeat-units/settings marks) :base base :selection selection)
                                  (seq marks) (assoc :editing? true :anchor base
                                                     :bracket-items (into #{} (map #(vector :objects %))
                                                                          (:bracket-peers (first marks)))))
                   :hover nil :message nil)
            (preview-repeat {})))
      (catch :default error (assoc state :message (.-message error))))))

(defn apply-repeat [state]
  (let [{:keys [base preview editing? bracket-items]} (:repeat-edit state)]
    (cond
      (not= base (get-in state [:history :present])) (assoc (cancel state) :message "The drawing changed. Open Repeat unit again.")
      preview (cond-> (assoc (commit state preview) :message (if editing? "Repeat unit updated"
                                                             "Repeat added · Remove clears brackets"))
                (not editing?) (assoc :selection bracket-items :tool :select))
      :else state)))

(defn remove-repeat [state & [items]]
  (let [{:keys [base bracket-items editing?]} (:repeat-edit state)
        current (get-in state [:history :present])]
    (cond
      (and base (not= base current)) (assoc (cancel state) :message "The drawing changed. Open Repeat unit again.")
      (and base (not editing?)) state
      :else (-> (commit state (repeat-units/remove-unit current (or bracket-items items (:selection state))))
                (assoc :message "Repeat unit removed")))))

(defn remove-selected-repeats [state]
  (let [current (get-in state [:history :present])
        selection (m/expand-selection current (:selection state))]
    (if-let [units (repeat-units/removable-units current selection)]
      (assoc (commit state (repeat-units/remove-units current units))
             :message (if (next units) (str (count units) " repeat units removed") "Repeat unit removed"))
      state)))

(defn cancel-nudge [state]
  (cond-> (cancel state)
    (:symbol-selection state) (assoc :symbol-selection (:symbol-selection state))))

(defn finish-nudge [state]
  (let [{:keys [preview mark obstruction]} (:nudge state)]
    (if preview
      (cond-> (assoc (commit state preview preview)
                     :message (or obstruction
                                  (cond (:bracket mark) "Bracket annotation moved"
                                        mark "Atom symbol moved"
                                        :else "Selection moved")))
        mark (assoc :symbol-selection mark))
      (dissoc state :nudge))))

(defn- block-nudge [state key error layout]
  (let [message (.-message error)]
    (-> state
        (update :nudge assoc :key key :obstruction message :obstacles (:obstacles (ex-data error))
                :placement (when (:overlap-error layout)
                             (select-keys layout [:document :molecule-overlap :artwork-overlap])))
        (assoc :message message))))

(defn nudge [state key delta repeat?]
  (let [continuing? (and repeat? (= key (get-in state [:nudge :key])))]
    (if (and (nudge-ready? state) (or (not repeat?) continuing?))
      (let [state (if continuing? state (finish-nudge state))
            base (get-in state [:history :present])
            selection (m/expand-selection base (:selection state))
            mark (when (empty? selection) (annotations/resolve-mark base (:symbol-selection state)))
            offset (v/translate (get-in state [:nudge :offset] [0 0]) delta)]
        (try
          (let [{preview :document :as layout}
                (cond mark {:document (annotations/move-mark base mark offset)}
                      (seq selection) (arrange/translation-placement base (arrange/translation base selection offset) nil))]
            (if-let [error (arrange/layout-error layout)]
              (block-nudge state key error layout)
              (cond-> state preview
                (assoc :nudge {:key key :offset offset :preview preview :mark mark
                               :reaction-spacing-message (reaction-spacing-message layout)
                               :reaction-arrow-obstacles (:arrow-artwork layout)
                               :blocked-arrows (:blocked-arrows layout)}
                       :message (cond (:bracket mark) "Moving bracket annotation · Esc cancels"
                                      mark "Moving atom symbol · Esc cancels"
                                      :else "Moving selection · Esc cancels")))))
          (catch :default error
            (if (#{:mechanism-clearance :annotation-clearance} (:feature (ex-data error)))
              (block-nudge state key error nil)
              (throw error)))))
      state)))

(defn reaction-selection [document selection hover]
  (let [[kind id] hover]
    (if (and (= :objects kind) (reactions/step-arrow? document id)
             (not (some #{id} (reaction-edit/selected-arrows document selection))))
      #{hover}
      selection)))

(defn- show-reaction [state draft]
  (assoc state :reaction-edit (assoc draft :return-tool (:tool state))
         :tool :select :hover nil :message nil))

(defn- open-reaction [state infer? & [selected-step]]
  (let [{[kind id :as hover] :hover :as state} (cancel state)
        document (document state)
        selection (reaction-selection document (:selection state) hover)
        draft (reaction-edit/start document selection)
        nearby? (and (nil? (:scope draft)) (or infer? (not= selection (:selection state))))
        proposed (cond selected-step (assoc draft :steps [selected-step] :active 0)
                       nearby? (reaction-edit/suggest-roles draft)
                       :else draft)
        draft (reaction-edit/attach-inferred proposed)
        active (when (and (= :objects kind) (nil? selected-step))
                 (get (reaction-edit/indexes-by-arrow (:steps draft)) id))]
    (show-reaction state (cond-> draft (some? active) (assoc :active active)))))

(defn begin-linked-reaction [state item]
  (let [base (document state)
        {:keys [scheme route active ambiguous?]} (reactions/artwork-scopes base item)]
    (cond
      route (show-reaction (cancel state)
                           (reaction-edit/start base #{} {:scheme scheme :steps route :active (or active 0)}))
      ambiguous? (assoc state :message "This artwork belongs to several routes. Point at a reaction arrow to open one."))))

(defn begin-reaction [state & [infer?]]
  (let [face (get-in state [:ring-interior-hover :face])
        selection (:selection state)
        [kind id :as item] (or (when-let [atom (first face)] [:nodes atom]) (:hover state)
                               (when (= 1 (count selection)) (first selection)))]
    (or (when (and item (not infer?) (not (and (= :objects kind) (reactions/step-arrow? (document state) id))))
          (begin-linked-reaction state item))
        (open-reaction state infer?))))

(defn begin-reaction-layout [state]
  (let [ready (cancel state)
        base (document ready)
        selection (:selection ready)]
    (if-let [[scheme steps] (reaction-edit/selected-scheme base selection)]
      (let [ready (assoc ready :hover nil :message nil)
            draft {:base base :selection selection :layout-scheme scheme
                   :title "Arrange reaction" :apply-label "Apply layout"}]
        (try
          (let [{:keys [document offset items]} (reaction-layout/preview-reaction base steps scheme)
                bounds (v/points-box (mapcat #(v/box-corners (arrange/bounds % items)) [base document]))]
            (-> (assoc ready :structure-preview (cond-> (assoc draft :preview document :summary "Reaction arranged")
                                                 (not= [0 0] offset) (assoc :hint "Shifted to clear nearby artwork")))
                (frame-layout :structure-preview bounds)))
          (catch :default error (assoc ready :structure-preview (assoc draft :error (.-message error))))))
      state)))

(declare movement reaction-target commit-reaction-arrow)

(defn replacement-source-pending? [{:keys [source-options target]}]
  (and (seq source-options) (nil? (:participant target))))

(defn- choose-replacement-source [placement target]
  (let [participant (:participant target)]
    (-> placement
        (dissoc :preview :last-pick :point :across-route? :scope :modifiers)
        (assoc :target target
               :original-box (get (:source-options placement) participant)
               :shared? (and participant (boolean (next @(:participant-steps target))))))))

(defn reset-replacement-source [state]
  (update state :reaction-extension
          #(choose-replacement-source % (dissoc (:target %) :participant))))

(defn- preview-step-pick [base {:keys [id end context side] :as target} operation molecule scope]
  (case operation
    :connect-participant
    (let [[tail head] (if (= end :from) [molecule nil] [nil molecule])
          {:keys [artwork] :as link} (reaction-edit/preview-existing-link base @context id tail head)]
      (-> link (dissoc :artwork)
          (assoc :molecule-box (drawing/bounds base molecule [])
                 :obstructing-artwork artwork)))
    :replace-participant
    (let [{:keys [artwork unchanged?] :as replacement} (reaction-geometry/retarget-end base target molecule scope)]
      (cond-> (assoc (dissoc replacement :artwork) :obstructing-artwork artwork)
        unchanged? (assoc :error (str "Already connected to this " (name side)))))
    :unlink-participant (reaction-geometry/unlink-participant base target molecule)
    :insert-intermediate (reaction-geometry/insert-intermediate base target molecule)))

(defn preview-extension [state point {:keys [alt align shift] :as modifiers}]
  (let [{:keys [base center target preview operation shared? across-route?] :as plan} (:reaction-extension state)
        scope (when (= :replace-participant operation) (if (and shared? (or across-route? align)) :route :step))
        snap? (not (or alt align))
        preview (if-not target
                  (let [aim (if (and point shift) (v/translate center (movement center point modifiers)) point)]
                    (extension/preview plan aim snap? alt))
                  (when-let [molecule (some->> (when point (reaction-target base point (get-in state [:view :zoom])))
                                               (reaction-geometry/participant base))]
                    (if (= [molecule scope] ((juxt :molecule :scope) preview)) preview
                      (let [pick (if (replacement-source-pending? plan)
                                   (let [source (reaction-geometry/replacement-target base target molecule)]
                                     (if-let [box (get (:source-options plan) (:participant source))]
                                       {:source-target source :molecule-box box}
                                       {:error (str "Choose a " (name (:side target)) " in this step")
                                        :molecule-box (drawing/bounds base molecule [])}))
                                   (preview-step-pick base target operation molecule scope))]
                        (assoc pick :molecule molecule :scope scope)))))
        retain-pick? (and (:molecule preview)
                          (or (= :replace-participant operation) (and (:document preview) (not (:error preview)))))]
    (cond-> (-> state (assoc :cursor point)
                (update :reaction-extension assoc :point point :error nil :preview preview :snap-angle? snap?
                        :scope scope :modifiers modifiers))
      retain-pick?
      (assoc-in [:reaction-extension :last-pick] {:point point :preview preview})
      (and (:molecule preview) (not retain-pick?))
      (update :reaction-extension dissoc :last-pick))))

(defn hold-extension-preview [state]
  (if-let [{:keys [last-pick preview]} (:reaction-extension state)]
    (update state :reaction-extension
            #(cond-> (assoc % :in-toolbar? true)
               (and last-pick (nil? preview)) (merge last-pick)))
    state))

(defn toggle-replacement-scope [state]
  (let [state (-> state hold-extension-preview (update-in [:reaction-extension :across-route?] not))
        {:keys [point modifiers]} (:reaction-extension state)]
    (preview-extension state point modifiers)))

(defn- frame-extension [{:keys [size reaction-extension] :as state}]
  (if-let [artwork (get-in reaction-extension [:preview :artwork])]
    (let [previous (view-before-frame state :reaction-extension)
          bounds (v/points-box (into (v/box-corners (:box reaction-extension))
                                    (v/box-corners (drawing/bounds artwork))))
          framed (reveal-bounds previous size bounds)]
      (-> state (assoc :view framed)
          (update :reaction-extension assoc :previous-view previous :framed-view framed)))
    state))

(defn- prepare-extension [state selection side]
  (try
    (let [plan (update (extension/prepare (document state) selection side) :appearance (partial with-drawing-colour state))]
      (-> state (dissoc :reaction-edit :template :template-point)
          (assoc :reaction-extension plan :view (view-before-frame state :reaction-extension) :tool :select :hover nil :message nil)
          (preview-extension nil {})
          frame-extension))
    (catch :default error
      (if (:reaction-extension state)
        (assoc-in state [:reaction-extension :error] (.-message error))
        (assoc state :message (.-message error))))))

(defn begin-extension [state]
  (let [state (cancel state)
        selection (or (seq (:selection state)) (when-let [item (:hover state)] [item]))]
    (prepare-extension state (set selection) nil)))

(defn begin-step-placement [state id operation & [end]]
  (let [state (cancel state)
        base (document state)]
    (try
      (let [target (case operation
                     :connect-participant
                     (if-let [opening (reaction-edit/open-participant-end base id)]
                       (assoc opening :id id :context (delay (reaction-edit/direct-link-context base)))
                       (throw (ex-info "Choose a reaction arrow with an open end" {})))
                     :replace-participant
                     (or (reaction-geometry/reaction-end base id end)
                         (throw (ex-info "Choose a reaction arrow with a linked molecule at that end" {})))
                     (reaction-geometry/prepare-step-edit base id operation))
            candidates (when (= :unlink-participant operation)
                         (select-keys (:boxes @(:layout target))
                                      (keys (reaction-geometry/removable-participants (:step target)))))
            replacement? (= :replace-participant operation)
            sources (when replacement? (reaction-geometry/replacement-sources target))
            choose-source? (< 1 (count sources))
            original-box (when (and replacement? (not choose-source?))
                           (let [{:keys [ends boxes]} @(:layout target)]
                             (boxes (get ends (:index target)))))
            shared? (and replacement? (not choose-source?) (boolean (next @(:participant-steps target))))]
        (assoc state :reaction-extension {:base base :target target :operation operation :candidates candidates
                                         :source-options (when choose-source? sources)
                                         :original-box original-box :shared? shared?}
               :tool :select :hover nil :message nil))
      (catch :default error
        (assoc state :message (.-message error))))))

(defn choose-extension-side [state side]
  (prepare-extension state (get-in state [:reaction-extension :selection]) side))

(defn extension-ready? [{:keys [target preview error] :as placement}]
  (and (not (or error (:error preview)))
       (cond
         (replacement-source-pending? placement) (:source-target preview)
         target (:document preview)
         :else (extension/placeable? preview))))

(defn extension-status [{:keys [target side preview error operation snap-angle? shared? scope] :as placement}]
  (or error (:error preview)
      (cond
        (= :unlink-participant operation)
        (cond
          (:manual? preview) "Arrow will stay in place · Enter unlinks · Esc cancels"
          (:open-end? preview) "Arrow end will be freed · Enter unlinks · Esc cancels"
          preview "Click or press Enter to unlink · Esc cancels"
          :else "Point at a reactant or product · Esc cancels")
        (= :connect-participant operation)
        (str (if preview "Click or press Enter to connect the " "Point at a molecule to connect as the ")
             (name (:side target)) " · Esc cancels")
        (replacement-source-pending? placement)
        (let [role (name (:side target))]
          (str (if preview (str "Click or press Enter to choose this " role)
                   (str "Point at the " role " to replace"))
               " · Esc cancels"))
        (= :replace-participant operation)
        (str (cond
               (:route-count preview) (str "Click or press Enter to replace the molecule in " (:route-count preview) " steps")
               (:rejoining? preview) "Click or press Enter to refit the linked arrow"
               preview (str "Click or press Enter to replace the " (name (:side target)))
               :else (str "Point at a molecule to replace the " (name (:side target))))
             (when-let [notice (reaction-geometry/replacement-map-notice (:cleared-pairs preview))] (str " · " notice))
             (if (and shared? (not= scope :route)) " · ⌘/Ctrl spans the route" "")
             " · Esc cancels")
        target (if preview (str (when-let [note (:mapping-notice preview)] (str note " · "))
                                "Click or press Enter to insert this intermediate · Esc cancels")
                 "Point at a molecule to preview the two steps · Esc cancels")
        (seq (:obstructing-artwork preview)) "Foreground artwork blocks the new molecule or arrow · Alt places freely"
        (:blocked? preview) "Leave room for the molecule and arrow · Alt places freely"
        preview (str "Click or press Enter to place the " (name side)
                     (if snap-angle? " · 15° stops · ⌘/Ctrl frees the angle" " · Free angle") " · Esc cancels")
        :else (str "Move the pointer to choose a position for the " (name side) " · Esc cancels"))))

(defn- replacement-message [{:keys [participant side]} {:keys [route-count]}]
  (cond
    route-count (str "Molecule replaced in " route-count " reaction steps")
    participant (str (str/capitalize (name side)) " replaced")
    :else "Reaction endpoint reconnected"))

(defn place-extension [state]
  (let [{:keys [base target preview operation] :as plan} (:reaction-extension state)]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc (cancel state) :message "The drawing changed. Start the reaction step again.")
      (and (replacement-source-pending? plan) (extension-ready? plan))
      (update state :reaction-extension choose-replacement-source (:source-target preview))
      (and (= :connect-participant operation) (extension-ready? plan))
      (commit-reaction-arrow state (:document preview) (:id target) preview)
      (and (= :replace-participant operation) (extension-ready? plan))
      (assoc (commit state (:document preview)) :message (replacement-message target preview))
      (extension-ready? plan)
      (let [{:keys [document selection]} (if target preview (extension/place plan preview))]
        (-> state (commit document)
            (assoc :selection selection :hover nil
                   :message (case operation
                              :insert-intermediate (str "Reaction intermediate inserted"
                                                        (when-let [note (:mapping-notice preview)] (str " · " note)))
                              :unlink-participant (str (if (= :reactants (:role preview)) "Reactant" "Product") " unlinked"
                                                       (cond (:manual? preview) " · Arrow stays in place"
                                                             (:open-end? preview) " · Arrow end open"))
                              "Reaction step placed"))))
      :else state)))

(declare finish-reaction)

(defn- scheme-choices [document schemes]
  (mapv (fn [scheme] [scheme (into [] (distinct) (mapcat :arrows (get-in document [:schemes scheme])))]) schemes))

(defn finish-reaction-destination [state destination]
  (let [{:keys [base return-tool destination-choice]} (:reaction-edit state)
        {:keys [arrow proposal link separate before-selection keep-existing? draft? mark-changes?]} destination-choice
        finished (-> state (dissoc :reaction-edit) (assoc :tool return-tool :hover nil))]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc finished :message "The drawing changed. Link the arrow again.")
      draft?
      (let [review (update state :reaction-edit dissoc :destination-choice :error)]
        (if destination (finish-reaction review true mark-changes? destination) review))
      (nil? destination)
      (assoc finished :selection before-selection :message "Reaction link cancelled")
      :else
      (let [{:keys [document error]} (if (= destination :separate) {:document separate}
                                      (reaction-edit/apply-direct-link proposal arrow link destination))]
        (if error (assoc-in state [:reaction-edit :error] error)
          (-> finished (commit document)
              (assoc :selection #{[:objects arrow]}
                     :message (case destination
                                :merge "Reaction schemes joined"
                                :separate (if keep-existing? "Reaction step linked · Schemes kept separate"
                                            "Reaction step linked in a separate scheme")
                                "Reaction step added to scheme"))))))))

(defn cycle-reaction-destination [state direction]
  (let [{:keys [choices merge-schemes keep-existing?] :as choice} (get-in state [:reaction-edit :destination-choice])
        candidate (reaction-edit/destination-candidate choice)
        schemes (cond-> (if keep-existing? [] (mapv first choices))
                  (seq merge-schemes) (conj :merge))
        index (first (keep-indexed #(when (= %2 candidate) %1) schemes))
        next (mod (+ (or index (if (pos? direction) -1 0)) direction) (count schemes))]
    (-> state
        (update :reaction-edit dissoc :error)
        (update-in [:reaction-edit :destination-choice] #(assoc % :candidate (schemes next) :hovered nil)))))

(declare change-reaction)

(defn- commit-reaction-draft [state {:keys [base layout-preview] :as draft} mark-changes? destination merge-schemes]
  (let [marks (if mark-changes? (reaction-edit/reviewed-centres draft) {})
        {:keys [scheme steps]} (if (number? destination) (reaction-edit/attach-draft-to draft destination) draft)
        artwork (or layout-preview (reaction-edit/preview-artwork draft))
        document (if merge-schemes
                   (reaction-edit/merge-draft-schemes artwork draft merge-schemes)
                   (m/split-disconnected-schemes (reactions/apply-draft artwork scheme steps) base))
        selected-steps (if merge-schemes (get-in document [:schemes (first merge-schemes)]) steps)
        document (reduce-kv (fn [doc id centre] (m/edit-bond doc id {:reaction-center centre})) document marks)
        mark-count (count marks)
        resume-arrow? (= :arrow (:return-tool draft))
        current-arrows (when resume-arrow? (seq (:arrows (reaction-edit/current-step draft))))
        selection (if current-arrows (into #{} (map #(vector :objects %)) current-arrows)
                      (reactions/scoped-items document selected-steps))]
    (-> state (commit document)
        (cond-> resume-arrow? (assoc :tool :arrow))
        (assoc :selection selection :hover nil
               :message (str (when (pos? mark-count)
                               (str "Marked " mark-count (if (= 1 mark-count) " bond · " " bonds · ")))
                             (cond
                               merge-schemes "Reaction schemes joined"
                               (number? destination) "Reaction step added to scheme"
                               (and scheme (> (count (:schemes document)) (count (:schemes base))))
                               "Reaction scheme saved · Route split"
                               (seq steps) "Reaction scheme saved"
                               :else "Reaction scheme removed"))))))

(defn finish-reaction [state apply? & [mark-changes? destination]]
  (let [grouping? (= :group (get-in state [:reaction-edit :fragment-edit :mode]))
        state (if (and apply? grouping?) (change-reaction state reaction-edit/finish-fragment-group) state)
        {:keys [base layout-error return-tool destination-choice] :as draft} (:reaction-edit state)]
    (cond
      (not draft) state
      destination-choice
      (if apply?
        (if-let [candidate (or (reaction-edit/destination-candidate destination-choice)
                               (when-not (:draft? destination-choice) :separate))]
          (finish-reaction-destination state candidate)
          state)
        (finish-reaction-destination state nil))
      (not apply?) (-> state (dissoc :reaction-edit)
                       (assoc :view (view-before-frame state :reaction-edit)
                              :tool (or return-tool :select) :hover nil :message "Scheme edit cancelled"))
      (not= base (get-in state [:history :present]))
      (-> state (dissoc :reaction-edit) (assoc :message "The drawing changed. Open the scheme again."))
      (= :group (get-in draft [:fragment-edit :mode])) state
      layout-error state
      :else
      (if-let [error (reaction-edit/validation-error draft)]
        (assoc-in state [:reaction-edit :error] error)
        (let [merge-schemes (when-not destination (reaction-edit/draft-merge-schemes draft))
              destinations (when-not (or destination merge-schemes) (reaction-edit/draft-destinations draft))]
          (if (seq destinations)
            (assoc-in state [:reaction-edit :destination-choice]
                      {:draft? true :mark-changes? mark-changes?
                       :arrow (first (:arrows (reaction-edit/current-step draft)))
                       :choices (scheme-choices base destinations)})
            (commit-reaction-draft state draft mark-changes? destination merge-schemes)))))))

(defn- link-selected-step [state base selection arrow]
  (let [step (reaction-geometry/selected-reaction-step base selection)
        review (when-not (reactions/linked-step base arrow)
                 (open-reaction state false step))
        {:keys [scheme attachment-warning]} (:reaction-edit review)]
    (cond
      attachment-warning review
      scheme (finish-reaction review true)
      :else (-> state (commit (reactions/link-step base step)) (assoc :message "Linked reaction step")))))

(defn link-reaction [state]
  (let [base (document state)
        selection (reaction-selection base (:selection state) (:hover state))
        arrows (reaction-edit/selected-arrows base selection)]
    (try
      (cond
        (empty? arrows) (assoc state :message "Point at an arrow or select a reaction route")
        (and (= 1 (count arrows)) (seq (m/selection-nodes base (m/expand-selection base selection))))
        (link-selected-step state base selection (first arrows))
        :else
        (let [review (open-reaction state true)
              {:keys [steps attachment-warning] :as draft} (:reaction-edit review)]
          (cond
            (every? :id steps) (assoc state :message "The selected arrows are already linked · R opens the scheme")
            attachment-warning review
            (some reaction-edit/unassigned? steps)
            (assoc-in review [:reaction-edit :suggestion] "Review unresolved roles before applying the scheme.")
            :else
            (-> review (assoc :reaction-edit (reaction-edit/map-steps draft (comp nil? :id)))
                (finish-reaction true)))))
      (catch :default error (assoc state :message (.-message error))))))

(defn import-placement? [state]
  (and (= :template (:tool state)) (some? (get-in state [:template :import-source]))))

(defn disarm-template [state]
  (-> state cancel (dissoc :template :template-point :template-modifiers)
      (cond-> (import-placement? state) (dissoc :cursor :pointer-offset :pointer-modifiers))
      (assoc :view (view-before-frame state :template) :tool :select :hover nil
             :message (cond (get-in state [:template :relocate]) "Branch move cancelled"
                            (get-in state [:template :branch]) "Branch copying finished"
                            :else "Placement cancelled"))))

(defn activate-tool [state tool]
  (cond-> (assoc (cond-> state (import-placement? state) disarm-template) :tool tool :message nil)
    (not= (:tool state) tool) (dissoc :ring-interior-hover)))

(defn template-join-hint [kind]
  (case kind
    :share "Click a matching terminal atom to share it · Drag to aim · Alt places freely"
    :nodes "Click an atom to attach · Drag to aim · Alt places freely"
    :bonds "Click a destination bond · [ / ] switch side · X reverses fusion · Alt places freely"
    "Click to place · Point at an atom to attach or a bond to fuse · Alt places freely"))

(defn- template-join-mode [{:keys [share-atom? join-kind]}]
  (if share-atom? :share join-kind))

(defn- repeatable-template? [template]
  (and template (not (some template [:import-source :branch :relocate]))))

(defn- missing-template-target [{:keys [branch relocate] :as template} {:keys [alt]}]
  (cond
    relocate "Choose an atom for the moved branch"
    branch "Choose an atom for the copied branch"
    (not alt) (some-> (template-join-mode template) template-join-hint)))

(defn template-free-placement? [{:keys [template template-modifiers]}]
  (nil? (missing-template-target template template-modifiers)))

(defn arm-template [state {:keys [fragment anchor branch] :as template}]
  (let [can-fuse? (and (not branch) (not= false (:snap? template))
                       (boolean (some #(templates/fusion-site? fragment %) (keys (:bonds fragment)))))
        template (cond-> (assoc template :angle 0 :default-anchor (:default-anchor template anchor) :can-fuse? can-fuse?)
                   (not (contains? template :snap?)) (assoc :snap? (boolean (templates/join-sites? fragment))))]
    (-> state cancel (activate-tool :template) (dissoc :template-point :template-modifiers :reaction-edit)
        (assoc :template template :hover nil
               :message (str (template-join-hint (template-join-mode template))
                             (when (repeatable-template? template) " · Shift repeats"))))))

(defn arm-library-template [state {:keys [anchor] :as template}]
  (let [preset (assoc template :default-anchor anchor)]
    (arm-template (assoc state :template-preset preset) (assoc preset :library-preset? true))))

(defn reuse-template [state]
  (if-let [{:keys [catalog-id] :as preset} (:template-preset state)]
    (let [template (if catalog-id
                     (assoc preset :fragment (:fragment (templates/find-template catalog-id (:style (document state)))))
                     preset)]
      (arm-template state (assoc template :library-preset? true)))
    state))

(defn arm-branch-placement [state bond side move?]
  (let [template (templates/branch-template (document state) bond side)]
    (-> state
        (arm-template (cond-> template move? (assoc :relocate {:bond bond :root (:moving side)})))
        (assoc :message (if move? "Point at a new attachment atom · Esc cancels"
                           "Point at an atom to preview a copy · Esc finishes")))))

(defn forget-library-template [{:keys [tool template] :as state}]
  (cond-> (dissoc state :template-preset)
    (and (= :template tool) (:library-preset? template)) disarm-template))

(defn- import-details [heading message fragment]
  (let [warnings (into [] (distinct) (concat (m/import-notices fragment) (keep :message (:warnings fragment))))]
    (when (seq warnings)
      {:heading heading :warnings warnings :status (str/join " · " (cons message warnings))
       :hint "Import notices in File"})))

(defn report-import [state message fragment]
  (let [details (import-details message message fragment)]
    (cond-> (-> state
                (dissoc :transfer-request :transfer-details)
                (assoc :message (or (:status details) message)))
      details (assoc :transfer-details details))))

(defn- commit-import [state document]
  (let [before (get-in state [:history :present])
        state (commit state document)
        after (get-in state [:history :present])]
    (cond-> state
      (seq (:pending-imports state))
      ;; Keep later requests eligible for Undo when an earlier import commits.
      (update :pending-imports (fn [requests]
                                 (mapv (fn [request]
                                         (cond-> request
                                           (identical? before (:before request)) (assoc :before after)))
                                       requests))))))

(defn insert-document [state fragment position & [find-space?]]
  (let [state (cancel state)
        base (document state)
        {:keys [position reveal]} (if find-space? (arrange/nearby-insertion base fragment position (placement-viewport state))
                                    {:position position})
        [document selection] (templates/place-import base fragment position 0)]
    (cond-> (-> state (commit-import document) (dissoc :template :template-point :template-preview :template-modifiers)
                (assoc :selection selection :hover nil :tool :select :last-insert {:pos position :cursor (:cursor state)})
                (report-import (cond (seq (:schemes fragment)) "Reaction inserted"
                                     (and (empty? (:nodes fragment)) (seq (drawing/embedded-artwork-items fragment)))
                                     "Artwork inserted"
                                     :else "Structure inserted") fragment))
      reveal (assoc :view (reveal-bounds (:view state) (:size state) reveal)))))

(defn- construction-error [error]
  (let [message (.-message error)
        {:keys [bond-collision chain-collision ring-collision side feature coincident? obstacles unpainted-bonds]} (ex-data error)]
    (cond-> {:error message}
      (seq unpainted-bonds) (assoc :unpainted-bonds unpainted-bonds)
      (= :mechanism-clearance feature) (assoc :curve-obstacles obstacles)
      bond-collision (assoc :bond-collision bond-collision
                            :error (if (seq (:unpainted-ends bond-collision)) message
                                     (str message " · Hold Alt to allow overlap")))
      chain-collision (assoc :chain-collision chain-collision
                             :error (if (seq (:unpainted-ends chain-collision)) message
                                      (str message " · Shift flips · Alt allows overlap")))
      ring-collision (assoc :ring-collision ring-collision
                            :error (str message
                                        (case feature
                                          :template-placement " · Hold ⌘/Ctrl to allow overlap"
                                          :template-fusion (when-not coincident? " · Hold ⌘/Ctrl to allow overlap")
                                          :template-attachment " · Drag to aim or hold ⌘/Ctrl to allow overlap"
                                          :branch-placement " · Drag to aim"
                                          " · Aim for clear space or hold Alt to allow overlap")))
      side (assoc :side side))))

(defn template-placement [document {:keys [fragment anchor angle edge side import-source branch share-atom? relocate] :as template}
                          position [kind id] direction & [{:keys [align alt] :as modifiers}]]
  (let [turn (if (some? direction) 0 angle)]
    (case kind
      :nodes (if relocate
               (let [{:keys [bond root]} relocate
                     result (templates/move-branch document bond root id {:angle direction :turn turn})
                     moved (reaction-geometry/follow-edited-participants
                            document (mechanism-arrows/reflow-edited-ink document (:document result))
                            (:transferred-atoms result))]
                 (mechanism-arrows/check-arrow-clearance document moved)
                 (assoc result :document moved))
               (let [place (if share-atom? templates/share-atom templates/attach)]
                 (place document fragment id {:anchor anchor :angle direction :turn turn
                                              :branch branch :allow-overlap? align})))
      :bonds (templates/fuse document fragment id {:edge edge :side (or direction side)
                                                  :reverse? (:reverse-fusion? template) :allow-overlap? align})
      :reagent (let [[placed selection] (templates/place-import document fragment position angle)
                     atoms (m/selection-nodes placed selection)]
                 {:document (reaction-geometry/place-imported-reagent placed id atoms)
                  :selection selection :position position :condition-drop (select-keys id [:arrow :role :contact])})
      (let [place (cond import-source templates/place-import
                        (or align alt) templates/place
                        :else templates/place-clear)
            _ (when-let [message (missing-template-target template modifiers)] (throw (ex-info message {})))
            [document selection] (place document fragment position (or direction angle))]
        {:document document :selection selection :position position}))))

(defn- place-armed-template [state base position target direction modifiers]
  (let [template (:template state)]
    (cond-> (template-placement base template position target direction modifiers)
      (:drawn-ring? template) (update :document #(colour-new-items state base %)))))

(def ^:private template-join-settings [:anchor :edge :join-kind :share-atom? :reverse-fusion?])

(defn commit-template [state {:keys [document selection attachment fusion shared-atom position condition-drop removed-maps?]} {:keys [shift]}]
  (let [{:keys [name import-source branch relocate library-preset? drawn-ring?] :as template} (:template state)
        repeat? (and shift (repeatable-template? template))
        imported-bond (and import-source (get-in document [:bonds (or attachment fusion)]))
        selection (cond
                    imported-bond (m/expand-selection document (m/molecular-items document
                                                                  (m/component document (first (m/ends imported-bond)))))
                    (and drawn-ring? (or attachment fusion shared-atom)) #{}
                    :else selection)
        state (cond-> (-> ((if import-source commit-import commit) state document)
                          (dissoc :template-point :template-preview :template-modifiers)
                          (assoc :selection selection :hover nil))
                library-preset? (update :template-preset
                                        #(merge (apply dissoc % template-join-settings)
                                                (select-keys template template-join-settings))))]
    (cond
      relocate (assoc (dissoc state :template) :tool :select
                      :message (str "Branch moved" (when removed-maps? " · Removed incompatible atom maps")))
      branch (assoc state :message "Branch copied · click another atom or press Esc")
      :else
      (let [message (if condition-drop "Reaction reagent linked"
                      (str (cond fusion "Fused " shared-atom "Joined " attachment "Attached " :else "Placed ")
                           name (when repeat? " · Shift repeats · Esc finishes")))]
        (cond-> (if import-source (report-import state message import-source) (assoc state :message message))
          (not repeat?) (-> (dissoc :template) (assoc :tool :select))
          (and import-source position) (assoc :last-insert {:pos position :cursor (:cursor state)}))))))

(defn arrow-item? [document [kind id]]
  (and (= :objects kind) (= :arrow (get-in document [:objects id :kind]))))

(defn selected-arrow-ids [state]
  (let [doc (document state)]
    (->> (m/expand-selection doc (:selection state))
         (keep (fn [item] (when (arrow-item? doc item) (second item))))
         sort vec)))

(defn selected-arrow [state]
  (let [[item & others] (or (seq (:selection state)) (when-let [hover (:hover state)] [hover]))
        doc (document state)]
    (when (and (empty? others) (arrow-item? doc item))
      (second item))))

(defn arm-arrow
  ([state type shape] (arm-arrow state type shape nil))
  ([state type shape head]
   (-> (activate-tool state :arrow)
       (dissoc :blocked-arrow-message :arrow-preview-paused? :pending-arrow)
       (assoc :arrow-style type :curve-shape shape :arrow-head head))))

(defn selected-fishhook [state]
  (let [id (selected-arrow state)]
    (when (= :fishhook (get-in (document state) [:objects id :arrow-type])) id)))

(defn flip-fishhook [state]
  (if-let [id (selected-fishhook state)]
    (let [base (document state)
          arrow (get-in base [:objects id])
          head (if (= :half-right (arrows/head-shape arrow)) :half-left :half-right)]
      (try
        (let [updated (mechanism-arrows/refit-appearance base id (assoc arrow :head head))]
          (commit state (reaction-geometry/update-arrow base id updated true)))
        (catch :default error (assoc state :message (.-message error)))))
    state))

(defn curved-arrow-tool? [state]
  (and (= :arrow (:tool state)) (some? (:curve-shape state))))

(defn- mechanism-arrow-tool? [state]
  (and (curved-arrow-tool? state) (#{:normal :fishhook :both} (:arrow-style state :normal))))

(defn pending-arrow [state]
  (when (= :arrow (:tool state)) (:pending-arrow state)))

(defn cancel-pending-arrow [state]
  (if-let [{:keys [before-selection]} (pending-arrow state)]
    (assoc (dissoc state :pending-arrow :gesture) :selection before-selection :message "Arrow placement cancelled")
    state))

(defn- curve-mark-item [state document point zoom]
  (when (mechanism-arrow-tool? state)
    (get-in (mechanism-arrows/mark-at document point zoom (= :fishhook (:arrow-style state))) [:anchor :item])))

(defn reversible-arrow [state]
  (when (and (seq (:selection state)) (not (editing? state)))
    (when-let [id (selected-arrow state)]
      (when-not (some #(and (next (:arrows %)) (some #{id} (:arrows %)))
                      (mapcat val (:schemes (document state))))
        id))))

(defn selected-following-step [state]
  (when (seq (:selection state))
    (let [document (document state)
          {:keys [scheme active] :as linked} (some->> (selected-arrow state) (reactions/linked-step document))
          step (reaction-edit/current-step linked)]
      (when-let [id (reactions/participant-arrow document step)]
        {:id id :path [:schemes scheme active] :following? (boolean (:follow-participants? step))
         :roles (into #{} (filter #(seq (get step %))) m/reaction-molecule-roles)}))))

(defn toggle-following-step [state]
  (if-let [{:keys [id path following?]} (selected-following-step state)]
    (let [before (document state)]
      (if following?
        (-> state (commit (update-in before path dissoc :follow-participants?)) (dissoc :message))
        (let [{:keys [document error]} (reaction-geometry/refit-reaction-arrow before id)]
          (if error
            (assoc state :message error)
            (-> state (commit document) (assoc :message "Arrow fitted to its molecules"))))))
    state))

(defn reverse-arrow [state]
  (if-let [id (reversible-arrow state)]
    (let [base (document state)]
      (try
        (commit state (-> (reaction-geometry/reverse-arrow base id)
                          (m/map-scheme-steps #(if (some #{id} (:arrows %)) (reactions/reverse-step %) %))))
        (catch :default error (assoc state :message (.-message error)))))
    state))

(defn- arrow-path-kind [object]
  (if (or (:control object) (seq (:beziers object))) :bezier :bend))

(defn- edit-arrow-path [object kind]
  (cond
    (= kind (arrow-path-kind object)) object
    (= kind :bezier) (arrows/editable-bezier object false)
    :else (arrows/set-handle object :bend (curves/point (arrows/path object) 0.5))))

(defn- arrow-fields [document id]
  (let [object (get-in document [:objects id])
        style (drawing/style document object)
        equilibrium? (= :equilibrium (:arrow-type object))
        retro? (= :retrosynthetic (:arrow-type object))
        dimensions (cond retro? [:line-width :head-length]
                         (and (:outer-controls object) (not equilibrium?)) [:line-width]
                         :else (conj arrows/head-dimensions :line-width))]
    (merge {:head (arrows/head-shape object) :tail (arrows/tail-shape object)
            :head-type (:head-type object :solid) :line-type (:line-type object :solid)
            :no-go (:no-go object :none)}
           (update-vals (select-keys (arrows/head-style style) dimensions) str)
           (when equilibrium? {:path-kind (arrow-path-kind object)
                               :equilibrium-ratio (str (:equilibrium-ratio object 1))})
           (when (or retro? equilibrium?)
             {:shaft-spacing (str (arrows/shaft-spacing object style))}))))

(defn begin-arrow-edit [state & [id]]
  (if-let [id (or id (selected-arrow state))]
    (let [state (cancel state)
          base (document state)
          fields (arrow-fields base id)]
      (assoc state :arrow-edit
             {:id id :base base :fields fields :initial fields
              :type-options (reaction-geometry/arrow-type-options base id)}))
    state))

(defn- batch-arrow-fields [document ids]
  (let [choices (map (fn [id]
                       (cond-> (dissoc (arrow-fields document id) :path-kind)
                         (= :retrosynthetic (get-in document [:objects id :arrow-type]))
                         (dissoc :head :tail :head-type))) ids)
        common-keys (apply set/intersection (map (comp set keys) choices))]
    (into {} (for [key common-keys
                   :let [[first-value & other] (distinct (map key choices))]]
               [key (if (seq other) :mixed first-value)]))))

(defn begin-selected-arrow-edit [state]
  (let [ids (selected-arrow-ids state)]
    (if (next ids)
      (let [state (cancel state)
            base (document state)
            fields (batch-arrow-fields base ids)]
        (assoc state :hover nil :message nil
               :arrow-edit {:ids ids :base base :fields fields :initial fields}))
      state)))

(defn- update-arrow-fields [document clearance-base id fields initial allow-overlap?]
  (let [object (get-in document [:objects id])
        settings (into {} (keep (fn [[key value]]
                                  (when (and (not= key :path-kind) (not= value (initial key)))
                                    [key (if (arrows/appearance-options key) value (js/Number value))])))
                       fields)
        shape (if-let [kind (:path-kind fields)] (edit-arrow-path object kind) object)]
    (if (or (seq settings) (not= shape object))
      (let [updated (arrows/edit-appearance shape (drawing/style document shape) settings)]
        (reaction-geometry/update-arrow-appearance
         document id updated {:clearance-base clearance-base :allow-overlap? allow-overlap?}))
      document)))

(defn- preview-arrow-fields [state fields]
  (let [{:keys [id ids base styled initial allow-overlap?]} (:arrow-edit state)
        source (or styled base)
        state (update state :arrow-edit #(-> % (dissoc :pending-type :error :obstacles) (assoc :fields fields)))]
    (try
      (let [changes (when ids (into {} (remove (fn [[key value]]
                                                  (or (= value (initial key)) (= :mixed value) (= "" value))))
                                      fields))
            preview (if ids
                      ;; Each arrow sees the new ink and conditions of the arrows already updated.
                      (reduce (fn [placed id]
                                (update-arrow-fields placed placed id changes (arrow-fields base id) allow-overlap?))
                              base ids)
                      (update-arrow-fields source base id fields initial allow-overlap?))]
        (assoc-in state [:arrow-edit :preview] preview))
      (catch :default error
        (update state :arrow-edit #(-> % (dissoc :preview)
                                       (assoc :error (.-message error) :obstacles (:obstacles (ex-data error)))))))))

(defn preview-arrow [state field value]
  (preview-arrow-fields state (assoc (get-in state [:arrow-edit :fields]) field value)))

(defn preview-arrow-type [state type]
  (let [{:keys [base id fields initial styled allow-overlap?] :as draft} (:arrow-edit state)]
    (try
      (if (= type (get-in (or styled base) [:objects id :arrow-type] :normal))
        (preview-arrow-fields state fields)
        (let [styled (reaction-geometry/set-arrow-type base id type allow-overlap?)
              defaults (arrow-fields styled id)
              ;; The new type supplies its heads and arms. Keep the user's shaft finish.
              shaft-fields (cond-> [:line-width] (not= :wavy type) (conj :line-type))
              kept (into {} (keep #(when (not= (fields %) (initial %)) [% (fields %)])) shaft-fields)
              next (assoc state :arrow-edit
                          (-> draft (dissoc :error :obstacles :pending-type)
                              (assoc :styled styled :preview styled :fields defaults :initial defaults)))]
          (if (seq kept) (preview-arrow-fields next (merge defaults kept)) next)))
      (catch :default error
        (update state :arrow-edit assoc :error (.-message error) :pending-type type
                :obstacles (:obstacles (ex-data error)))))))

(defn toggle-arrow-overlap [state]
  (let [{:keys [fields pending-type]} (:arrow-edit state)
        state (update-in state [:arrow-edit :allow-overlap?] not)]
    (if pending-type (preview-arrow-type state pending-type) (preview-arrow-fields state fields))))

(defn apply-arrow [state]
  (let [{:keys [preview error base ids]} (:arrow-edit state)]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc (cancel state) :message (if ids "The drawing changed. Select the arrows again."
                                            "The drawing changed. Select the arrow again."))
      error state
      preview (assoc (commit state preview) :message (if ids "Arrows updated" "Arrow updated"))
      :else (cancel state))))

(defn- atom-pick-radius [document id position radius]
  ;; Leave the centre of each visible stroke available, even when the label
  ;; at its far end brings that centre closer to this junction.
  (reduce (fn [limit bond]
            (let [[a b] (m/ends bond)
                  neighbour (if (= id a) b a)
                  visible-end (when (seq (drawing/atom-runs document neighbour))
                                (let [width (drawing/bond-clearance-width bond (drawing/style document bond))]
                                  (peek (drawing/visible-bond-axis document id neighbour width (get-in bond [:style :margin])))))
                  length (v/distance position (or visible-end (get-in document [:nodes neighbour :pos])))]
              (if (> length 1e-8) (min limit (/ length 3)) limit)))
          radius (m/incident-bonds document id)))

(defonce ^:private label-pick-cache (js/WeakMap.))

(defn- label-pick-bounds [document]
  (or (.get label-pick-cache document)
      (let [labels (for [[id {:keys [elem label mol-alias label-runs label-visibility charge isotope radical pos]}] (:nodes document)
                         :when (or (and elem (not= :C elem)) label mol-alias (seq label-runs)
                                   (= :show label-visibility) charge isotope radical)
                         :let [[a b] (:box (drawing/label-layout document id))]
                         :when a]
                     [id pos (into a b)])
            boxes (pick-bounds/index #(nth % 2) labels)]
        (.set label-pick-cache document boxes)
        boxes)))

(defn- atom-centre-hits [document point radius pick?]
  (for [[id {pos :pos}] (pick-bounds/nearby (pick-bounds/atom-index (:nodes document)) point radius)
        :let [distance (v/distance point pos)]
        :when (and (< distance radius)
                   (or (not pick?) (< distance (atom-pick-radius document id pos radius))))]
    [distance id]))

(defn- atom-label-hits [document point]
  (for [[id pos] (pick-bounds/nearby (label-pick-bounds document) point 0)]
    [(v/distance point pos) id]))

(defn- glyph-distance [point {[a b] :box :keys [scale pos]}]
  (let [local (v/scale (v/displacement pos point) (/ 1 scale))]
    (* scale (selection/box-distance (into a b) local))))

(defn- atom-glyph-hit [document point labels]
  (some (fn [[_ id]]
          (when (some #(zero? (glyph-distance point %)) (drawing/label-glyphs document id nil))
            id))
        labels))

(defn atom-at [document point radius & [mode accept?]]
  (let [accepted (if accept? (partial filter (comp accept? second)) identity)
        centre (second (first (sort (accepted (atom-centre-hits document point radius (= :pick mode))))))]
    (if (= :centre mode)
      centre
      (let [labels (sort (accepted (atom-label-hits document point)))
            nearest (second (first labels))]
        ;; Resolve competing targets by the measured glyph bounds. Clear
        ;; space still reaches a bond endpoint or the label's larger target.
        (or (when (and nearest (or (next labels) (and centre (not= centre nearest))))
              (atom-glyph-hit document point labels))
            centre nearest)))))

(defn- visible-atom-at [document point radius mode]
  (let [cover (delay (let [[distance id] (selection/object-ink-hit document point 1e-8)]
                       (when (zero? distance) id)))]
    (atom-at document point radius mode
      (fn [id]
        (let [item [:nodes id]
              centre (get-in document [:nodes id :pos])]
          (and (or (nil? @cover) (not (drawing/object-above? document @cover item)))
               (or (= point centre) (not (covering-object document centre item))
                   (when-not (= :centre mode)
                     (let [{[a b] :box :keys [runs]} (drawing/label-layout document id)]
                       (and (seq runs) (selection/inside-box? (into a b) point)))))))))))

(defn- exposed-bond-contact? [document point id ink]
  (let [item [:bonds id]]
    (not (or (covering-object document point item)
             (and (not= point ink) (covering-object document ink item))))))

(defn- visible-bond-hit [document point radius]
  (selection/bond-hit document point radius (partial exposed-bond-contact? document point)))

(defn- visible-bond-at [document point radius]
  (second (visible-bond-hit document point radius)))

(defn hit [document point radius & [include-unpainted?]]
  (let [atom (atom-at document point radius :pick)
        [bond-distance bond] (when-not atom (selection/bond-hit document point radius))
        chemistry (cond atom [:nodes atom] bond [:bonds bond])
        ink (selection/object-ink-hit document point (if atom 1e-8 radius))
        [distance object] (if (or chemistry (second ink)) ink
                            (selection/object-hit document point radius include-unpainted?))]
    (cond
      (nil? chemistry) (when object [:objects object])
      (and object (if atom (zero? distance) (<= distance bond-distance))
           (drawing/object-above? document object chemistry))
      ;; An exposed item can share the pointer with chemistry covered by this object.
      (or (when atom (when-let [id (visible-atom-at document point radius :pick)] [:nodes id]))
          (let [[nearest id] (visible-bond-hit document point radius)]
            (when (and id (or (< nearest distance) (not (drawing/object-above? document object [:bonds id]))))
              [:bonds id]))
          [:objects object])
      :else chemistry)))

(defn- closer-than-label? [document point atom distance]
  (every? #(< distance (glyph-distance point %)) (drawing/label-glyphs document atom nil)))

(defn- arrow-near-atom [document point atom zoom]
  (let [[distance arrow] (selection/object-ink-hit document point (/ 1 zoom))]
    ;; Fit-scale clicks can land just outside a thin shaft. Compete against the
    ;; actual label, junction and bond ink before falling back to the atom's reach.
    (when (and arrow (= :arrow (get-in document [:objects arrow :kind]))
               (< distance (v/distance point (get-in document [:nodes atom :pos])))
               (closer-than-label? document point atom distance))
      (if-let [bond (visible-bond-at document point (+ distance 1e-8))]
        [:bonds bond]
        [:objects arrow]))))

(defn- off-axis-contact? [document bond atom ink]
  (or (not (contains? (:nodes bond) atom))
      (let [[from to] (map #(get-in document [:nodes % :pos]) (m/ends bond))
            half-width (/ (:line-width (drawing/style document bond)) 2)]
        (> (v/distance-line-section from to ink) (+ half-width 1e-8)))))

(def ^:private selection-grab-pixels 2)

(def opposite-bond-brush
  (assoc m/opposite-wedge-end :dative :dative-end :dative-end :dative))

(defn- directional-brush? [display]
  (contains? opposite-bond-brush display))

(defn- bond-near-atom [document point atom zoom reach & [prefer-stroke?]]
  (let [centre (get-in document [:nodes atom :pos])
        core (/ (atom-pick-radius document atom centre (/ 4 zoom)) 2)]
    ;; Keep the junction available for atom drags and sprouting. Selection
    ;; can reach a flank here, and directional brushes can aim on the axis.
    (when (> (v/distance point centre) core)
      (let [flank? #(off-axis-contact? document (get-in document [:bonds %1]) atom %2)
            [distance id ink] (selection/bond-hit document point (/ reach zoom)
                                (fn [id ink]
                                  ;; Rounded pixels between strokes can still reach
                                  ;; the flank. Actual ink on the axis keeps priority.
                                  (and (if prefer-stroke?
                                         (> (v/distance ink centre) core)
                                         (or (= point ink) (flank? id ink)))
                                       (exposed-bond-contact? document point id ink))))]
        (when (and id (or prefer-stroke? (flank? id ink))
                   (closer-than-label? document point atom distance))
          {:item [:bonds id] :ink-point ink})))))

(defn- directional-bond-at [document point atom zoom]
  ;; Some pointer events round both coordinates to whole pixels.
  (:item (bond-near-atom document point atom zoom 1.25 true)))

(defn directional-stroke-target [state point [kind id] display]
  (when (and point (= :nodes kind) (directional-brush? display))
    (directional-bond-at (document state) point id (get-in state [:view :zoom]))))

(defn pointer-radius [view] (/ 10 (:zoom view)))

(defn- curve-pick [document point zoom]
  (if-let [id (visible-atom-at document point (/ 7 zoom) :pick)]
    (or (bond-near-atom document point id zoom 0.75) {:item [:nodes id]})
    (let [[_ id ink] (visible-bond-hit document point (/ 5 zoom))]
      (when id {:item [:bonds id] :ink-point ink}))))

(defn- curve-target [document point zoom]
  (:item (curve-pick document point zoom)))

(defn- reaction-ring-target [document point]
  (when-let [id (first (ring-fills/at document point))]
    (let [item [:nodes id]]
      (when-not (covering-object document point item) item))))

(defn- reaction-target [document point zoom]
  (or (curve-target document point zoom) (reaction-ring-target document point)))

(defn- picked-participant [document point zoom]
  (reaction-geometry/participant document (reaction-target document point zoom)))

(defn- visible-participant? [document atoms point contact]
  (let [item [:nodes (first atoms)]]
    ;; Keep the arrow being drawn or edited out of the artwork hit test.
    (not-any? #(covering-object document % item m/layerable-artwork?) [point contact])))

(defn- inferred-participant [document {:keys [boxes unit]} point opposite]
  (reaction-geometry/participant-beyond boxes unit point opposite
    (fn [atoms contact] (visible-participant? document atoms point contact))))

(defn- inferred-gap-pair [document {:keys [boxes unit] :as context} start end]
  (or (when-let [source (inferred-participant document context start end)]
        (when-let [product (inferred-participant document context end start)]
          [source product]))
      (reaction-geometry/participants-across-gap boxes unit start end
        (fn [atoms point contact]
          (and (visible-participant? document atoms point contact)
               (let [axis [point contact]]
                 (empty? (drawing/foreground-artwork-contact document
                           [{:axis axis :radius 0 :box (v/segment-box axis 0)}]))))))))

(defn stereo-label-at [document [x y]]
  (some (fn [[id {:keys [box]}]]
          (let [[[left top] [right bottom]] box]
            (when (and (<= left x right) (<= top y bottom)) id)))
        (drawing/stereo-label-layouts document)))

(defn target
  ([state point] (target state point (= :lasso (:tool state))))
  ([state point painted-artwork-only?]
   (target state point painted-artwork-only? (pointer-radius (:view state))))
  ([state point painted-artwork-only? radius]
   (let [doc (document state) view (:view state)
         picking? (#{:select :lasso} (:tool state))
         directional? (and (= :bond (:tool state)) (directional-brush? (get-in state [:bond-properties :display])))
         label (when picking?
                 (or (when-let [id (stereo-label-at doc point)] [:nodes id])
                     (some (fn [[item {:keys [box]}]]
                             (when (selection/inside-box? (apply into box) point) item))
                           (drawing/cip-label-layouts doc))
                     (some (fn [[id {:keys [box]}]]
                             (when (selection/inside-box? (apply into box) point) [:bonds id]))
                           (drawing/bond-query-layouts doc))
                     (some (fn [[id {:keys [box]}]]
                             (when (selection/inside-box? (apply into box) point) [:nodes id]))
                           (concat (drawing/atom-number-layouts doc)
                                   (drawing/atom-query-layouts doc)))))]
     (or (when label (or (covering-object doc point label) label))
         (let [zoom (:zoom view)
               [kind id :as item] (or (when (curved-arrow-tool? state) (curve-target doc point zoom))
                                     (hit doc point radius (when painted-artwork-only? (complement selection/painted-artwork-outline))))
               target (or (when (and (= :nodes kind) (or picking? (= :arrow (:tool state))))
                            (arrow-near-atom doc point id zoom))
                          (when (= :nodes kind)
                            (cond directional? (directional-bond-at doc point id zoom)
                                  picking? (:item (bond-near-atom doc point id zoom selection-grab-pixels))))
                          item)]
           (or (when (and (mechanism-arrow-tool? state) (arrow-item? doc target)
                          (not= [0 (second target)] (selection/object-ink-hit doc point 1e-8)))
                 (curve-mark-item state doc point zoom))
               target))
         (when picking? (selection/alternative-at doc point (/ radius 2)))))))

(defn- bracket-hit [doc point radius]
  (let [hits (selection/object-hits doc point radius #(= :bracket (:kind %)))]
    (first (remove (fn [[_ id]] (covering-object doc point [:objects id] m/layerable-artwork?)) hits))))

(defn hover-target [state point]
  (let [[distance id] (bracket-hit (document state) point (pointer-radius (:view state)))
        bracket (when id [:objects id])]
    ;; The bracket's ink takes priority for editing at a crossing. Dragging
    ;; still uses target so a repeat bracket stays on its crossing bonds.
    (or (when (and bracket (zero? distance))
          (or (covering-object (document state) point bracket) bracket))
        (target state point) bracket)))

(defn- visible-arrow-by-ring? [document point [_ id :as item] fill-layer radius]
  ;; An unpainted face has no surface to hide a shaft inside its rim.
  (when (and (arrow-item? document item)
             (or (nil? fill-layer) (drawing/object-above? document id fill-layer)))
    (let [arrow (get-in document item)]
      (second (selection/object-ink-hit document point radius #(identical? arrow %))))))

(defn ring-interior-at [{:keys [view] :as state} point [kind :as item]]
  (when (and point (not= :nodes kind))
    (let [doc (document state)]
      (when-let [{:keys [face colour] :as shape} (ring-fills/interior-shape-at doc point)]
        (let [fill-layer (when colour (drawing/ring-fill-item doc face))
              layer (or fill-layer [:nodes (first face)])
              zoom (:zoom view)
              limit (/ (get-in doc [:style :bond-length]) 6)]
          (when (or (nil? item)
                    (and (= :objects kind)
                         (not (covering-object doc point layer))
                         (not (visible-arrow-by-ring? doc point item fill-layer
                                                      (min (/ selection-grab-pixels zoom) limit))))
                    ;; Keep small faces grabbable at fit scale while giving
                    ;; visible bond ink and its immediate edge priority.
                    (and (= :bonds kind) (not (selection/bond-at doc point (min (/ 3 zoom) limit)))))
            shape))))))

(defn ring-face-selected? [document selection face]
  (and (seq selection) (every? (m/selection-nodes document selection) face)))

(defn- grabbable-ring-interior [state point item]
  (when (#{:select :lasso} (:tool state))
    (when-let [{:keys [colour face] :as ring} (ring-interior-at state point item)]
      (when (or (= :select (:tool state))
                (and colour (ring-face-selected? (document state) (:selection state) face)))
        ring))))

(defn circle-face-at [state point [kind] ring-face]
  (let [doc (document state)]
    (when (seq (:aromatic doc))
      (let [face (or ring-face (when (and point (#{:nodes :bonds} kind)) (ring-fills/at doc point)))]
        (when (and face (circle-style/site doc face)) face)))))

(defn- artwork-with-ring-interior [state point item]
  (if-let [[atom] (:face (ring-interior-at state point item))]
    [:nodes atom]
    item))

(defn targets-at
  ([state point] (targets-at state point (hover-target state point)))
  ([state point [kind id :as primary]]
   (let [doc (document state)
         ;; Bound the narrower context radius at fit scale so adjacent atoms
         ;; on an ordinary bond do not crowd out the crossing itself.
         radius (min (/ 5 (get-in state [:view :zoom])) (/ (get-in doc [:style :bond-length]) 3))
         junction (when (and (= :nodes kind) (< (v/distance point (get-in doc [:nodes id :pos])) (/ radius 2))) id)
         bonds (remove (fn [[_ bond]] (contains? (get-in doc [:bonds bond :nodes]) junction))
                       (selection/bond-hits doc point radius))
         by-kind [[:nodes (concat (atom-centre-hits doc point radius true) (atom-label-hits doc point))]
                  [:bonds bonds]
                  [:objects (selection/object-hits doc point radius)]]]
     (into [] (comp (remove nil?) (distinct))
           (cons primary
                 (map second (sort-by first (for [[kind hits] by-kind [distance id] hits]
                                              [distance [kind id]]))))))))

(defn- similar-reference? [document [kind :as item]]
  (when item (selection/chemical-type kind (get-in document item))))

(defn set-similar-reference [state reference scope]
  (let [{:keys [base selection] :as draft} (:similar-selection state)]
    (assoc state :similar-selection
           (assoc draft :reference reference :scope scope
                  :matches (selection/chemical-matches base reference (when (= scope :selection) selection))))))

(defn begin-similar-selection [state]
  (let [base (document state)
        selected (:selection state)
        single (when (= (count selected) 1) (first selected))
        reference (when (similar-reference? base single) single)
        scope (if (and (seq selected) (nil? reference)) :selection :drawing)
        ready (assoc (dissoc state :hover :item-menu :symbol-hover :ring-interior-hover :pending-arrow)
                     :tool (if (= :lasso (:tool state)) :lasso :select) :message nil
                     :similar-selection {:base base :selection selected :tool (:tool state)})]
    (set-similar-reference ready reference scope)))

(defn- pick-similar-reference [state point]
  (let [base (document state)
        choices (into [] (filter #(similar-reference? base %)) (targets-at state point))
        scope (get-in state [:similar-selection :scope])]
    (if-let [reference (first choices)]
      (-> state (assoc :hover nil)
          (assoc-in [:similar-selection :choices] choices)
          (set-similar-reference reference scope))
      state)))

(defn- begin-alignment [state]
  (let [state (cancel state)]
    (assoc state :alignment {:base (document state) :selection (:selection state) :mode :center}
           :tool :select :hover nil :message nil)))

(def bond-match-modes #{:length :stroke-style})

(defn size-match-caption? [caption]
  (and (= :text (:kind caption)) (not (:overall-charge? caption))
       (not (reactions/plus-sign? caption))
       (not (str/blank? (captions/text (captions/runs caption))))))

(defn- caption-ids [document items]
  (into (sorted-set)
        (keep (fn [[kind id :as item]]
                (when (and (= :objects kind) (size-match-caption? (get-in document item))) id)))
        items))

(defn caption-size-targets [document items]
  (caption-ids document (m/expand-selection document items)))

(defn text-size-targets [document items]
  (let [items (m/expand-selection document items)]
    (into (into #{} (map #(vector :objects %)) (caption-ids document items))
          (comp (filter #(seq (drawing/atom-runs document %))) (map #(vector :nodes %)))
          (m/selection-nodes document items))))

(defn text-sample-size [document [kind id :as item]]
  (case kind
    :objects (let [caption (get-in document item)]
               (when (size-match-caption? caption)
                 (captions/body-size (drawing/style document caption) (captions/runs caption))))
    :nodes (let [{:keys [runs style]} (drawing/label-layout document id)]
             (captions/body-size style runs))
    nil))

(defn format-captions [document ids changes]
  (reduce (fn [document id]
            (let [caption (get-in document [:objects id])
                  formatted (captions/format-appearance caption (drawing/style document caption) changes)]
              (if (= formatted caption) document
                (if-let [definition (m/alternative-definition document [:objects id])]
                  (alternatives/update-title document definition formatted)
                  (let [condition (reaction-geometry/editable-condition document id)]
                    (reactions/replace-caption document id
                      (if condition (reaction-geometry/refit-caption document id formatted condition) formatted)))))))
          document ids))

(defn match-caption-size [document ids size]
  (format-captions document ids {:size size}))

(defn caption-format-values [document ids]
  (let [items (map #(get-in document [:objects %]) ids)
        runs (mapcat (fn [caption]
                       (map #(assoc % :font (or (:font %) (get-in caption [:style :font])))
                            (remove #(str/blank? (:text %)) (captions/runs caption)))) items)
        shared (fn [values] (let [[value & others] (distinct values)] (if (seq others) :mixed value)))
        faces (into {} (map (fn [[key bit]]
                             [key (shared (map #(not (zero? (bit-and bit (:face % 0)))) runs))]))
                    captions/emphasis)]
    (merge faces {:font (shared (map :font runs))
                  :size (shared (map #(captions/body-size (drawing/style document %) (captions/runs %)) items))
                  :text-anchor (shared (map #(:text-anchor % "start") items))})))

(defn begin-caption-format [state]
  (let [base (document state)
        ids (caption-size-targets base (:selection state))]
    (if (next ids)
      (assoc (cancel state) :hover nil :message nil
             :caption-format {:base base :ids ids :changes {}})
      state)))

(defn preview-caption-format [state field value]
  (let [{:keys [base ids changes size-input] :as draft} (:caption-format state)
        size-input (if (= field :size) value (if (contains? draft :size-input) size-input ""))
        size (if (some? size-input) (js/Number size-input) js/NaN)
        sizing? (not= size-input "")
        error (when (and sizing? (not (captions/point-size? size)))
                "Enter a text size from 1 to 3276.75 pt")
        changes (cond-> (dissoc changes :size)
                  (not= field :size) (assoc field value)
                  (and sizing? (not error)) (assoc :size size))
        preview (when-not error (format-captions base ids changes))]
    (assoc state :caption-format
           (cond-> (assoc draft :changes changes :preview preview :error error)
             (= field :size) (assoc :size-input value)))))

(defn apply-caption-format [state]
  (let [{:keys [base preview error]} (:caption-format state)]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc (cancel state) :message "The drawing changed. Select the captions again.")
      error state
      (or (nil? preview) (= preview base)) (cancel state)
      :else (assoc (commit state preview) :message "Captions formatted"))))

(defn- match-label-size [document id size]
  (let [node (get-in document [:nodes id])
        {:keys [style runs]} (drawing/label-layout document id)
        before (captions/body-size style runs)]
    (if (and before (> (abs (- size before)) 1e-8))
      (let [scaled (captions/scale-type {:style (:style node) :runs (:label-runs node)}
                                        (:font-size style) (/ size before))]
        (assoc-in document [:nodes id]
                  (cond-> (assoc (dissoc node :label-pos :label-box) :style (:style scaled))
                    (seq (:label-runs node)) (assoc :label-runs (:runs scaled)))))
      document)))

(defn- newly-unpainted-bond? [before after id]
  (let [bond (get-in after [:bonds id])]
    (and (= (get-in before [:bonds id :nodes]) (:nodes bond))
         (not (:hidden? bond))
         (nil? (drawing/bond-ink-box (drawing/bond after id)))
         (some? (drawing/bond-ink-box (drawing/bond before id))))))

(defn- check-styled-bonds [before after ids & [message]]
  (when-not (identical? before after)
    (let [blocked (filterv #(newly-unpainted-bond? before after %) ids)]
      (when (seq blocked)
        (throw (ex-info (or message (str "These settings would hide "
                                         (if (next blocked) (str (count blocked) " bonds.") "a bond.")))
                        {:unpainted-bonds blocked})))))
  after)

(defn- incident-bond-ids [document atoms]
  (when (seq atoms)
    (keep (fn [[id bond]] (when (some atoms (:nodes bond)) id)) (:bonds document))))

(defn- check-bond-edits [before after ids & [message]]
  (if (identical? before after)
    after
    ;; Changing valence can grow a label into another bond at that atom.
    (let [ends (into #{} (mapcat #(m/ends (get-in before [:bonds %]))) ids)]
      (check-styled-bonds before after (incident-bond-ids before ends) message))))

(defn set-drawing-style [document style]
  (let [styled (assoc document :style style)]
    (if (= (dissoc (:style document) :color) (dissoc style :color))
      styled
      (check-styled-bonds document styled (keys (:bonds document))))))

(defn style-items [document items properties]
  (let [styled (m/style-items document items properties)]
    (if (seq (dissoc properties :color))
      (let [{nodes :nodes bonds :bonds} (group-by first items)
            affected (into (into #{} (map second) bonds)
                           (incident-bond-ids document (into #{} (map second) nodes)))]
        (check-styled-bonds document styled affected))
      styled)))

(def ^:private bond-edit-clearance-message
  "Would hide a bond. Move the atoms apart.")

(defn edit-bonds [document ids properties]
  (check-bond-edits document (construction/change-bonds document ids properties) ids bond-edit-clearance-message))

(defn- newly-hidden-label-bond [before after atoms]
  (when (and (seq atoms) (not (identical? before after)))
    (some (fn [[id bond]]
            (when (and (some atoms (:nodes bond)) (newly-unpainted-bond? before after id))
              id))
          (:bonds after))))

(defn match-text-size [document items size]
  (let [{nodes :nodes objects :objects} (group-by first items)
        labels (mapv second (sort nodes))
        scaled (reduce #(match-label-size %1 %2 size) document labels)
        changed (into #{} (filter #(not= (get-in document [:nodes %]) (get-in scaled [:nodes %]))) labels)]
    (when-let [bond (newly-hidden-label-bond document scaled changed)]
      (throw (ex-info "The sampled size leaves no room for an attachment bond" {:bond bond})))
    (match-caption-size
     (reaction-geometry/follow-edited-participants document
       (reflow-annotations document scaled {:require-bond-clearance? true}))
     (map second (sort objects)) size)))

(defn- text-sample-at [document point]
  (let [[distance object] (selection/object-ink-hit document point 1e-8)
        object (when (zero? distance) object)
        label (first (for [[_ id] (sort (atom-label-hits document point))
                           :let [item [:nodes id]]
                           :when (and (or (nil? object) (not (drawing/object-above? document object item)))
                                      (text-sample-size document item))]
                       item))
        caption [:objects object]]
    (or label (when (and object (text-sample-size document caption)) caption))))

(defn- preview-text-size [document selection items [kind id :as sample]]
  (let [size (text-sample-size document sample)]
    {:document (match-text-size document items size)
     :selection selection :text-size size
     :reference-box (case kind
                      :nodes (let [[a b] (:box (drawing/label-layout document id))] (into a b))
                      :objects (drawing/bounds document [] [id]))}))

(defn match-bond-style [document bond reference]
  (check-styled-bonds document (m/match-bond-style document bond reference) [bond] "Would hide the target bond."))

(defn- preview-stroke-match [document bond reference]
  (let [preview {:selection (m/expand-selection document #{[:bonds bond]})
                 :reference-box (drawing/bond-ink-box (get (drawing/bond-artwork document) reference))
                 :stroke-style? true}]
    (try
      (let [styled (match-bond-style document bond reference)
            edited (reflow-annotations document styled)]
        (assoc preview :document (reaction-geometry/follow-edited-participants document edited)))
      (catch cljs.core.ExceptionInfo error
        (if (:unpainted-bonds (ex-data error))
          (assoc preview :document document :hidden-bond-error error)
          (throw error))))))

(defn- preview-arrow-stroke-match [document selection arrow-ids reference options]
  (let [result {:selection selection :reference-box (drawing/bounds document [] [reference])
                :arrow-stroke? true}]
    (try
      (assoc result :document (reaction-geometry/match-arrow-stroke document arrow-ids reference options))
      (catch cljs.core.ExceptionInfo error
        (if (#{:mechanism-clearance :reaction-arrow-clearance} (:feature (ex-data error)))
          (assoc result :document document :mechanism-error error)
          (throw error))))))

(declare transform-number)

(defn- alignment-target [state point]
  (let [{:keys [base mode bond atom text-items arrow-ids align-selection?]} (:alignment state)
        radius (pointer-radius (:view state))]
    (cond
      align-selection? :selection
      (and bond (arrange/bond-axis-modes mode)) :axis
      (and bond point) (when-let [id (visible-bond-at base point radius)]
                         (when-not (and (= mode :stroke-style) (= bond id)) [:bonds id]))
      (and atom point) (when-let [id (visible-atom-at base point radius :pick)] [:nodes id])
      (and arrow-ids point) (let [[_ id :as item] (target state point true)]
                              (when (and (arrow-item? base item) (not= arrow-ids [id])) item))
      (and text-items point) (text-sample-at base point)
      point (artwork-with-ring-interior
             state point (hit base point radius (complement selection/painted-artwork-outline))))))

(defn- preview-alignment-target [state pointed]
  (let [{:keys [base selection mode target bond angle-input atom text-items arrow-ids allow-overlap?] :as draft} (:alignment state)]
    (if (= pointed target)
      state
      (let [draft (assoc (dissoc draft :preview :error) :target pointed)]
        (assoc state :alignment
               (if-not pointed
                 draft
                 (try
                   (let [options {:allow-overlap? allow-overlap?}
                         preview (cond
                                   (= mode :stroke-style) (preview-stroke-match base bond (second pointed))
                                   arrow-ids (preview-arrow-stroke-match base selection arrow-ids (second pointed) options)
                                   text-items (preview-text-size base selection text-items pointed)
                                   bond (arrange/bond-alignment base bond mode
                                                               (if (= :angle mode)
                                                                 (transform-number :angle angle-input)
                                                                 (when (vector? pointed) (second pointed)))
                                                               options)
                                   atom (arrange/atom-alignment base atom mode (second pointed) options)
                                   :else (arrange/alignment base selection mode (when (vector? pointed) #{pointed}) options))]
                     (cond-> (assoc draft :preview preview)
                       (vector? pointed) (assoc :last-reference pointed)))
                   (catch :default error (assoc (dissoc draft :last-reference) :error (.-message error))))))))))

(defn- preview-alignment [state point]
  (preview-alignment-target state (alignment-target state point)))

(defn resume-alignment-reference [state]
  (let [{:keys [target last-reference]} (:alignment state)]
    (cond-> (assoc-in state [:alignment :in-toolbar?] true)
      (and (nil? target) last-reference) (preview-alignment-target last-reference))))

(defn begin-bond-alignment [state bond & [mode]]
  (-> (cancel state)
      (assoc :alignment {:base (document state) :bond bond :mode (or mode :horizontal)}
             :tool :select :hover nil :message nil)
      (preview-alignment nil)))

(defn begin-atom-alignment [state atom]
  (-> (cancel state)
      (assoc :alignment {:base (document state) :atom atom :mode :y}
             :tool :select :hover nil :message nil)))

(defn begin-text-size-match [state]
  (let [targets (text-size-targets (document state) (:selection state))]
    (if (seq targets)
      (-> state begin-alignment
          (update :alignment assoc :mode :text-size :text-items targets
                  :includes-labels? (boolean (some #(= :nodes (first %)) targets))))
      state)))

(defn begin-arrow-stroke-match [state]
  (if-let [{:keys [id ids]} (:arrow-edit state)]
    (let [targets (or ids [id])
          selection (if (= targets (selected-arrow-ids state))
                      (:selection state)
                      (into #{} (map #(vector :objects %)) targets))]
      (-> (assoc state :selection selection)
          begin-alignment
          (update :alignment assoc :mode :arrow-stroke :arrow-ids targets)))
    state))

(defn set-alignment-mode [state mode]
  (let [target (get-in state [:alignment :target])
        changed (update state :alignment #(assoc (dissoc % :target :preview :error) :mode mode))]
    (if (and (vector? target) (not (arrange/bond-axis-modes mode)))
      (preview-alignment-target changed target)
      (preview-alignment changed (pointer-position state)))))

(defn set-alignment-angle [state input]
  (set-alignment-mode (assoc-in state [:alignment :angle-input] input) :angle))

(defn allow-alignment-overlap [state allow?]
  (let [target (get-in state [:alignment :target])
        changed (update state :alignment #(assoc (dissoc % :target) :allow-overlap? allow?))]
    (preview-alignment-target changed target)))

(defn place-alignment [state]
  (let [{:keys [base preview bond atom mode includes-labels?]} (:alignment state)]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc (cancel state) :message "The drawing changed. Start the edit again.")
      (arrange/layout-error preview) state
      preview (assoc (commit state (:document preview)) :selection (:selection preview)
                     :message (cond (= :stroke-style mode) "Bond stroke settings matched"
                                    (= :arrow-stroke mode) "Arrow stroke settings matched"
                                    (= :text-size mode) (if includes-labels? "Text size matched" "Caption size matched")
                                    (= :length mode) "Molecule scaled to match bond length"
                                    bond "Molecule oriented"
                                    atom "Molecule aligned by atom"
                                    :else "Selection aligned"))
      :else state)))

(defn- align-selection [state mode]
  (let [prepared (update (begin-alignment state) :alignment assoc :align-selection? true :mode mode)
        previewed (preview-alignment prepared nil)
        {:keys [preview error]} (:alignment previewed)]
    (cond
      (arrange/layout-error preview) previewed
      preview (place-alignment previewed)
      :else (assoc (cancel previewed) :message error))))

(defn begin-branch-edit [state id]
  (let [state (cancel state)
        base (document state)]
    (if-let [sides (seq (arrange/branch-sides base id))]
      (assoc state :branch-edit {:base base :operation :rotate :sides (vec sides) :side (first sides) :angle 0}
             :tool :select :hover nil :message nil)
      (assoc state :message "Choose a single bond that can pivot"))))

(defn begin-branch-preview [state operation]
  (let [state (cancel state)]
    (assoc state :branch-edit {:base (document state) :operation operation :request (js-obj)}
           :tool :select :hover nil :message nil)))

(defn- mirror-branch? [operation] (#{:flip-alkene :reflect} operation))

(defn- show-branch-preview [{:keys [side allow-overlap? overlap-key?] :as draft}]
  (let [obstacles (when-not (or allow-overlap? overlap-key?) (:obstacles side))]
    (assoc draft :obstacles obstacles :preview (when-not obstacles (:preview side)))))

(defn toggle-branch-overlap [state]
  (update state :branch-edit #(show-branch-preview (update % :allow-overlap? not))))

(defn- set-branch-overlap-key [state align]
  (if (= (boolean align) (boolean (get-in state [:branch-edit :overlap-key?]))) state
    (update state :branch-edit #(show-branch-preview (assoc % :overlap-key? align)))))

(defn finish-branch-preview [state request sides error]
  (let [draft (:branch-edit state)]
    (cond
      (not (identical? request (:request draft))) state
      (not= (:base draft) (get-in state [:history :present]))
      (assoc (cancel state) :message "The drawing changed. Start the geometry edit again.")
      error (assoc (cancel state) :message error)
      :else (let [side (arrange/preferred-branch-preview sides)]
              (update state :branch-edit #(show-branch-preview (assoc % :sides sides :side side)))))))

(defn switch-branch-end [state]
  (let [{:keys [sides side]} (:branch-edit state)]
    (if (= 2 (count sides))
      (let [next-side (first (remove #(= (:moving side) (:moving %)) sides))]
        (update state :branch-edit #(-> % (assoc :side next-side :angle 0)
                                        (dissoc :pointing? :on-pivot? :limited? :reaction-spacing-message
                                                :clearance :allow-overlap? :blocked-preview)
                                        show-branch-preview)))
      state)))

(defn branch-clearance-note [subject obstacles]
  (when-let [message (arrange/branch-obstruction-message subject obstacles)]
    (str message " · ⌘/Ctrl allows overlap")))

(defn- branch-motion [base {:keys [side angle clearance] :as draft} requested allow-overlap?]
  (let [adjusted (arrange/branch-rotation-angle requested (:limits side))
        limited? (> (abs (v/signed-angle (- adjusted requested))) 1e-6)]
    (if (and (= angle adjusted) (= (boolean (:allow-overlap? draft)) (boolean allow-overlap?)))
      (assoc draft :limited? limited?)
      (let [clearance (or clearance (arrange/branch-clearance base side))
            {:keys [document obstacles blocked-preview] :as reflow}
            (arrange/branch-rotation base side adjusted {:clearance clearance :allow-overlap? allow-overlap?})]
        (assoc draft :angle adjusted :preview document :limited? limited? :allow-overlap? allow-overlap?
               :clearance clearance :obstacles obstacles :blocked-preview blocked-preview
               :reaction-spacing-message (when document (reaction-spacing-message reflow)))))))

(defn- set-branch-angle [state requested allow-overlap?]
  (update state :branch-edit #(branch-motion (:base %) % requested allow-overlap?)))

(defn- preview-branch [state point {:keys [alt align]}]
  (let [{:keys [base side operation pointing?]} (:branch-edit state)
        {:keys [fixed moving]} side
        pivot (get-in base [:nodes fixed :pos])
        aiming? (and point pivot (= operation :rotate))
        angle (when aiming? (arrange/pointer-rotation pivot (get-in base [:nodes moving :pos]) point
                                                     (/ 4 (get-in state [:view :zoom]))))]
    (cond
      (mirror-branch? operation) (set-branch-overlap-key state align)
      (some? angle) (set-branch-angle (update state :branch-edit assoc :pointing? true :on-pivot? false)
                                     (if alt angle (* 30 (js/Math.round (/ angle 30)))) align)
      (and aiming? pointing?) (update state :branch-edit #(-> % (assoc :on-pivot? true :angle 0)
                                                               (dissoc :preview :limited? :obstacles :blocked-preview :reaction-spacing-message)))
      :else state)))

(defn step-branch-angle [state delta]
  (let [angle (get-in state [:branch-edit :angle])]
    (set-branch-angle (update state :branch-edit dissoc :pointing? :on-pivot?) (+ angle delta) false)))

(defn place-branch [state]
  (let [{:keys [base preview angle operation]} (:branch-edit state)]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc (cancel state) :message "The drawing changed. Start the geometry edit again.")
      (and (= operation :rotate) (zero? angle)) (dissoc state :branch-edit)
      preview (assoc (commit state preview) :message
                     (case operation :flip-alkene "Alkene geometry flipped"
                                     :reflect "Branch reflected"
                                     :clean "Branch geometry cleaned up"
                                     "Branch rotated"))
      :else state)))

(defn ring-target
  ([state point] (ring-target (document state) (:view state) point))
  ([doc view point]
   (let [radius (pointer-radius view)
         atom-radius (min (* 0.6 radius) (* 0.22 (get-in doc [:style :bond-length])))]
     (or (when-let [id (visible-atom-at doc point atom-radius :pick)] [:nodes id])
         (when-let [id (visible-bond-at doc point radius)] [:bonds id])))))

(defn template-target [{:keys [import-source join-kind snap? snap-after-drop? branch share-atom?]} hit modifiers]
  (let [kind (first hit)]
    (when (and snap? (#{:nodes :bonds} kind) (or branch (not (:alt modifiers)))
               (if share-atom? (= :nodes kind)
                   (if join-kind (= kind join-kind) (or (not import-source) snap-after-drop? (:shift modifiers)))))
      hit)))

(defn- template-point-target [drawing template hit point modifiers]
  (or (template-target template hit modifiers)
      (when (and (:reagent-drop? template) (not (:alt modifiers))
                 (nil? (template-join-mode template)))
        (when-let [target (reaction-geometry/imported-reagent-target drawing point)]
          [:reagent target]))))

(defn hover-import-drop [state content point {:keys [shift alt] :as modifiers}]
  (if (and content point (not (or (editing? state) (import-placement? state))))
    (let [target (when (and shift (not alt) (= :drawing content))
                   (template-point-target (document state) {:snap? true :reagent-drop? true}
                                          (target (assoc state :tool :template) point) point modifiers))]
      (assoc state :import-drop {:point point :target target :preview? shift}))
    (dissoc state :import-drop)))

(defn- template-target-key [[kind info :as target]]
  (if (= :reagent kind) [kind (dissoc info :contact)] target))

(defn hover-template [state point modifiers]
  (let [drawing (document state)
        template (:template state)
        target (template-point-target drawing template (target state point) point modifiers)
        preview (:template-preview state)
        check-free? (and (nil? target) (repeatable-template? template) (not-any? modifiers [:align :alt])
                         (nil? (missing-template-target template modifiers)))
        colour (when (:drawn-ring? template) (:drawing-colour state))
        same-clearance? (= (:align modifiers) (get-in state [:template-modifiers :align]))
        state (assoc state :template-point point :template-modifiers modifiers :cursor point :hover nil)]
    (cond
      (and (nil? target) (not check-free?)) (dissoc state :template-preview)
      (and same-clearance? (= colour (:drawing-colour preview))
           (= (template-target-key target) (template-target-key (:target preview)))
           (or target (= point (:point preview)))
           (identical? drawing (:base preview)) (identical? template (:template preview)))
      (cond-> state (= :reagent (first target))
        (assoc-in [:template-preview :condition-drop :contact] (get-in target [1 :contact])))
      :else
      (let [result (try (if check-free?
                           {:free-template (templates/clear-positioned drawing (:fragment template) point (:angle template))}
                           (place-armed-template state drawing point target nil modifiers))
                        (catch :default error (construction-error error)))]
        (assoc state :template-preview (assoc result :target target :point point :base drawing
                                              :template template :drawing-colour colour))))))

(defn place-template [state position & [modifiers]]
  (if (:gesture state) state
      (let [point (:template-point state)
            modifiers (or modifiers (:template-modifiers state))
            template (:template state)
            drawing (document state)
            target (when point (template-point-target drawing template (target state point) point modifiers))]
        (try
          (commit-template state (place-armed-template state drawing (or point position) target nil modifiers) modifiers)
          (catch :default error (assoc state :message (:error (construction-error error))))))))

(defn import-placement-hint [{:keys [snap? snap-after-drop? reagent-drop?]}]
  (str "Click or press Enter to place · [ / ] rotate · Esc cancels"
       (cond reagent-drop? " · Point beside a reaction arrow to link a reagent · Alt places freely"
             snap-after-drop? " · Alt places freely"
             snap? " · Shift snaps to atoms or bonds")))

(defn template-share-available? [{:keys [fragment anchor join-kind branch]}]
  (and (not branch) (not= :bonds join-kind)
       (if anchor (templates/sharing-site? fragment anchor)
           (some #(templates/sharing-site? fragment %) (keys (:nodes fragment))))))

(defn placement-controls-size [{:keys [size template] :as state}]
  (let [[canvas-width canvas-height] size
        {:keys [branch snap?]} template
        importing? (import-placement? state)
        compact? (and (not branch) (< canvas-width 400) (< canvas-height 132))
        width (cond (and compact? importing? snap?) 110
                    (and compact? importing?) 60
                    compact? 86
                    snap? (if importing? 350 330)
                    :else (if importing? 224 192))]
    {:width width :height (if (or compact? (> width (- canvas-width 12))) 66 36)
     :compact? compact?}))

(defn- import-preview-bounds [{:keys [template template-point template-preview] :as state}]
  (when (and (import-placement? state) template-point)
    (if-let [preview (:document template-preview)]
      (arrange/selection-bounds preview (:selection template-preview))
      (let [{:keys [fragment angle]} template]
        (drawing/bounds (templates/positioned-import fragment template-point angle))))))

(defn- import-frame-bounds [state preview]
  (let [document (document state)
        [l t r b :as visible] (placement-viewport state)
        [left top right bottom :as drawing] (when (seq (m/all-items document)) (drawing/bounds document))]
    (if (and drawing (v/boxes-intersect? visible drawing))
      (v/points-box (into (v/box-corners preview)
                          (v/box-corners [(max l left) (max t top) (min r right) (min b bottom)])))
      preview)))

(defn fit-import [state]
  (if-let [preview (import-preview-bounds state)]
    (let [{:keys [width height]} (placement-controls-size state)
          previous (view-before-frame state :template)
          bounds (import-frame-bounds (assoc state :view previous) preview)
          initial (reveal-bounds previous (:size state) bounds)
          view (or (first (fitted-views-beside-control bounds (:size state) initial [width height])) initial)]
      (-> state
          (assoc :view view)
          (dissoc :pointer-offset :pointer-modifiers)
          (update :template assoc :placement-bounds preview :frame-bounds bounds :framed-view view :previous-view previous)))
    state))

(defn toggle-template-sharing [state]
  (let [template (update (:template state) :share-atom? not)
        state (assoc state :template template :message (template-join-hint (template-join-mode template)))]
    (if-let [point (:template-point state)]
      (hover-template state point (:template-modifiers state))
      state)))

(defn choose-template-site [state [kind id]]
  (let [state (update state :template
                      (fn [{:keys [default-anchor] :as template}]
                        (cond-> (dissoc template :anchor :edge :side :site-picker? :join-kind)
                          (and (nil? kind) default-anchor) (assoc :anchor default-anchor)
                          (= :nodes kind) (assoc :anchor id :join-kind kind)
                          (= :bonds kind) (assoc :edge id :join-kind kind))))
        state (cond-> state
                (not (template-share-available? (:template state))) (update :template dissoc :share-atom?))
        mode (template-join-mode (:template state))
        state (assoc state :message (if (and (nil? mode) (import-placement? state))
                                      (import-placement-hint (:template state))
                                      (template-join-hint mode)))]
    (if-let [point (:template-point state)]
      (hover-template state point (:template-modifiers state))
      state)))

(defn arm-import [state fragment position & [drop-modifiers preview-modifiers]]
  (let [molecular? (and (seq (:nodes fragment)) (empty? (:objects fragment)) (empty? (:schemes fragment)))
        snap? (and molecular? (= 1 (count (m/components fragment))) (templates/join-sites? fragment))
        reagent-drop? (and drop-modifiers molecular? (seq (:schemes (document state))))
        bounds (when-let [box (drawing/bounds fragment)]
                 (v/offset-box box (v/displacement (arrange/center box) position)))
        state (arm-template state {:name "imported drawing" :fragment fragment :import-source fragment
                                   :placement-bounds bounds :snap? snap? :reagent-drop? reagent-drop?})
        snap-after-drop? (and drop-modifiers snap?
                              (template-target (:template state) (target state position) {:shift true}))
        state (cond-> state snap-after-drop? (assoc-in [:template :snap-after-drop?] true))
        message (import-placement-hint (:template state))
        details (import-details "Import preview" message fragment)
        state (hover-template state position (or drop-modifiers preview-modifiers {}))
        bounds (import-preview-bounds state)
        oversized? (and bounds (< (:zoom (reveal-bounds (:view state) (:size state) bounds)) (get-in state [:view :zoom])))
        state (if (and oversized? (nil? drop-modifiers) (nil? (get-in state [:template-preview :target])))
                (let [{clear :position} (arrange/nearby-insertion (document state) fragment position (placement-viewport state))]
                  (hover-template state clear (or preview-modifiers {})))
                state)]
    (cond-> (-> state
                (dissoc :transfer-request :transfer-details)
                (cond-> (:client drop-modifiers) (track-pointer position drop-modifiers))
                (assoc :message (or (:status details) message)))
      oversized? fit-import
      details (assoc-in [:template :import-details] details))))

(defn enqueue-import [state request]
  (-> state (dissoc :pending-open :paste-placement?)
      (update :pending-imports (fnil conj []) (assoc request :before (get-in state [:history :present])))
      (assoc :message (if (:formula-draft request) "Typesetting formula…" "Reading drawing…"))))

(defn receive-import [state token result]
  (if (some #(identical? token (:token %)) (:pending-imports state))
    (update state :pending-imports
            #(mapv (fn [request]
                     (if (identical? token (:token request)) (merge request result) request)) %))
    state))

(defn cancel-imports [state]
  (let [formula? (some :formula-draft (:pending-imports state))]
    (-> state (dissoc :pending-imports)
        (assoc :message (if formula? "Pending placement cancelled" "Import cancelled")))))

(defn import-ready? [state]
  (let [{:keys [fragment formula error needs-paste?]} (first (:pending-imports state))]
    (and (or fragment formula error needs-paste?) (not (:touch state))
         (not (editing? state)) (not (import-placement? state))
         (not-any? state [:agent-edit :cut-request]))))

(defn import-status [state]
  (let [{:keys [fragment formula]} (first (:pending-imports state))]
    (cond
      (and formula (not (import-ready? state))) "Formula ready · finish the current edit to place it"
      (and fragment (not (import-placement? state)) (not (import-ready? state)))
      "Import ready · finish the current edit to place it")))

(defn- fit-raster-import [state fragment]
  (let [images (vals (:objects fragment))]
    (if (and (seq images) (empty? (:nodes fragment)) (every? #(= :raster-artwork (:kind %)) images))
      (let [[l t r b] (drawing/bounds fragment)
            [w h] (:size state)
            zoom (get-in state [:view :zoom])
            factor (min 1 (/ (* 0.8 w) (* zoom (- r l))) (/ (* 0.8 h) (* zoom (- b t))))]
        (if (< 0 factor 1) (m/transform-selection fragment #{} #(v/scale % factor)) fragment))
      fragment)))

(defn- math-artwork [formula {:keys [center previous colour]}]
  (cond-> (math-formula/placed formula center previous)
    (and (nil? previous) colour) (assoc :style {:color colour})))

(defn- place-ready-formula [state formula {:keys [id previous] :as draft}]
  (let [document (document state)
        next (if (and previous (not= previous (get-in document [:objects id])))
               (assoc state :message "The formula changed while it was typesetting. Open it again.")
               (let [item [:objects (if previous id (m/next-id document))]]
                 (-> (commit-import state (assoc-in document item (math-artwork formula draft)))
                     (assoc :message "Formula applied"))))]
    ;; The renderer can finish while the pointer is still over the last arrow target.
    (cond-> next
      (= :arrow (:tool state)) (assoc :arrow-preview-paused? true :blocked-arrow-message nil))))

(defn place-ready-import [state]
  (if (import-ready? state)
    (let [[{:keys [fragment formula formula-draft error pos cursor preview? drop-modifiers needs-paste? from-clipboard? paste? find-space?]}
           & remaining] (:pending-imports state)
          state (if (seq remaining) (assoc state :pending-imports (vec remaining)) (dissoc state :pending-imports))]
      (try
        (cond
          error (assoc state :message error)
          formula (place-ready-formula state formula formula-draft)
          needs-paste? (assoc state :paste-placement? true :message "Press ⌘/Ctrl-V to preview placement · Esc cancels")
          preview? (let [point (when from-clipboard? (pointer-position state))]
                     (arm-import state (fit-raster-import state fragment) (or point pos) drop-modifiers
                                 (when point (:pointer-modifiers state))))
          :else (let [previous (:last-insert state)
                      repeat? (and paste? (:pos previous) (= cursor (:cursor previous)))
                      position (if repeat? (:pos previous) pos)]
                  (-> (insert-document state (fit-raster-import state fragment) position (or find-space? repeat?))
                      (assoc-in [:last-insert :cursor] cursor))))
        (catch :default error (assoc state :message (str "Could not place drawing. " (.-message error))))))
    state))

(defn toggle-import-style [state]
  (let [{:keys [import-source matched?]} (:template state)]
    (if-not import-source state
      (let [fragment (if matched? import-source (templates/match-import-style (document state) import-source))
            state (update state :template assoc :fragment fragment :matched? (not matched?))]
        (hover-template state (:template-point state) (:template-modifiers state))))))

(defn bridge-atom [[kind id]]
  (when (= kind :nodes) id))

(defn bridge-elements [{:keys [bridge-length bridge-element bridge-overrides]
                        :or {bridge-length 1 bridge-element :C}}]
  (mapv #(get bridge-overrides % bridge-element) (range bridge-length)))

(defn build-bridge [base options & [colour]]
  ;; Compare each path against the artwork in its fitted layout. A linked condition
  ;; can clear a candidate as the bridge becomes part of its reaction participant.
  (bridges/bridge base options
    (fn [{:keys [document] :as result}]
      (merge result (prepare-edit base (colour-new-items {:drawing-colour colour} base document))))))

(defn bridge-result [state base from to modifiers previous]
  (when (and from to (not= from to))
    (let [length (:bridge-length state 1)
          options {:ends [from to] :length length
                   :elements (bridge-elements state)
                   :allow-overlap? (boolean (:alt modifiers))
                   :flip? (not= (boolean (:bridge-flip? state)) (boolean (:shift modifiers)))}]
      (if (and (identical? base (:base previous)) (= options (:options previous))
               (= (:drawing-colour state) (:drawing-colour previous))) previous
        (assoc (try (build-bridge base options (:drawing-colour state))
                    (catch :default error
                      (if-let [collision (:bridge-collision (ex-data error))]
                        {:error (str (.-message error) " · Hold Alt to allow overlap") :bridge-collision collision}
                        {:error (.-message error)})))
               :base base :options options :drawing-colour (:drawing-colour state))))))

(defn preview-bridge [state point modifiers]
  (let [{:keys [start end result] :as draft} (:bridge state)
        base (document state)
        hover (when point (target state point))
        end (or end (bridge-atom hover))]
    (assoc state :cursor (or point (:cursor state)) :hover hover
           :bridge (assoc draft :point point :modifiers modifiers
                          :result (bridge-result state base start end modifiers result)))))

(defn arm-chain [state]
  (assoc (activate-tool (cancel state) :chain) :chain-mode :chain))

(defn arm-bridge [state]
  (let [state (cancel state)
        atoms (sort (keep bridge-atom (:selection state)))
        [start end] (when (and (= 2 (count atoms)) (= 2 (count (:selection state)))) atoms)]
    (-> (activate-tool state :bridge)
        (assoc :chain-mode :bridge :bridge {:start start :end end} :hover nil :bridge-flip? false)
        (preview-bridge (:cursor state) {}))))

(defn drag-bridge [state {:keys [base bridge-start start dragged? preview-bounds] previous :bridge-result} point modifiers]
  (let [zoom (get-in state [:view :zoom])
        end (bridge-atom (hit base point (/ 10 zoom)))
        away? (> (* zoom (v/distance start point)) 3)
        result (bridge-result state base bridge-start end modifiers previous)
        bounds (if (identical? result previous) preview-bounds
                   (when (:document result)
                     (delay (drawing/bounds base (m/component base end) []))))]
    (update state :gesture assoc :bridge-result result :preview (:document result)
            :preview-bounds bounds :dragged? (or dragged? away?))))

(defn refresh-bridge [state modifiers]
  (let [{:keys [mode last edge-aim] :as gesture} (:gesture state)]
    (if (= :bridge mode)
      (drag-bridge state gesture (or (:point edge-aim) last) modifiers)
      (preview-bridge state (get-in state [:bridge :point]) modifiers))))

(defn set-drawing-colour [state colour]
  (let [foreground (str/upper-case (:color (drawing/style (document state) {})))
        state (if (= colour foreground) (dissoc state :drawing-colour) (assoc state :drawing-colour colour))]
    (cond-> (assoc state :message "Colour set for new artwork")
      (= :bridge (:tool state)) (refresh-bridge (get-in state [:bridge :modifiers]))
      (and (= :template (:tool state)) (get-in state [:template :drawn-ring?]) (:template-point state))
      (hover-template (:template-point state) (:template-modifiers state)))))

(defn bridge-option [state key value]
  (let [next (case key
               :bridge-length
               (cond-> (assoc state key value :bridge-overrides (select-keys (:bridge-overrides state) (range value)))
                 (or (= value 1) (some-> (:bridge-index state) (>= value))) (dissoc :bridge-index))
               :bridge-element
               (if-some [index (:bridge-index state)]
                 (assoc-in state [:bridge-overrides index] value)
                 (-> state (assoc key value) (dissoc :bridge-overrides)))
               (assoc state key value))]
    (refresh-bridge next (or (:pointer-modifiers state) (get-in state [:bridge :modifiers])))))

(defn bridge-preview [state]
  (or (get-in state [:gesture :bridge-result]) (get-in state [:bridge :result])))

(defn- bridge-preview-index [state point]
  (when (and (= :bridge (:tool state)) (get-in state [:bridge :end]))
    (let [{:keys [document atoms]} (bridge-preview state)]
      (when document
        (let [id (bridge-atom (hit document point (/ 10 (get-in state [:view :zoom]))))]
          (first (keep-indexed #(when (= %2 id) %1) atoms)))))))

(defn commit-bridge [state {:keys [document atoms link? spacing removed-maps?]}]
  (let [state (record-document state document spacing)
        document (get-in state [:history :present])
        items (m/molecular-items document (m/component document (first atoms)))]
    (assoc state :selection (m/expand-selection document items) :hover nil
           :message (str (if link? "Structures linked" "Bridge added")
                         (when removed-maps? " · Removed incompatible atom maps")))))

(defn place-bridge [state]
  (let [{:keys [document error] :as result} (get-in state [:bridge :result])]
    (cond
      (and document (not (:gesture state))) (commit-bridge state result)
      error state
      :else (assoc state :message "Choose two atoms to connect"))))

(defn cancel-bridge [state]
  (-> state cancel (dissoc :bridge) (assoc :tool :select :hover nil :message "Bridge cancelled")))

(defn bridge-guide [state]
  (let [{:keys [mode bridge-start last base bridge-result]} (:gesture state)
        {:keys [start point result]} (:bridge state)]
    (case mode
      :bridge (when (and bridge-start last (nil? (:document bridge-result)))
                [(get-in base [:nodes bridge-start :pos]) last])
      (when (and (= :bridge (:tool state)) start point (nil? (:document result)))
        [(get-in (document state) [:nodes start :pos]) point]))))

(defonce ^:private resting-frame-cache (js/WeakMap.))

(defn- resting-selection-frame [document selection zoom]
  (let [[old-selection old-zoom frame] (.get resting-frame-cache document)]
    (if (and (identical? selection old-selection) (= zoom old-zoom))
      frame
      (let [frame (arrange/selection-frame document selection zoom)]
        (.set resting-frame-cache document [selection zoom frame])
        frame))))

(defn selection-frame [state]
  (let [{:keys [mode frame transformation selection grip preview]} (:gesture state)]
    (cond
      (= :transform mode)
      (cond-> (cond
                (or (:pair frame) (:caption? frame) (:shape frame))
                (arrange/selection-frame (document state) selection (:zoom frame))
                (and transformation preview) (arrange/moved-frame frame transformation (document state) selection)
                :else frame)
        (= :rotate (:operation grip)) (assoc :rotation-pivot (:center frame)))
      (and (#{:select :lasso} (:tool state)) (not (#{:box :lasso} mode)))
      (let [document (document state) zoom (get-in state [:view :zoom])]
        (if mode
          (arrange/selection-frame document (or (get-in state [:gesture :selection-preview]) (:selection state)) zoom)
          (when (seq (:selection state))
            (resting-selection-frame document (:selection state) zoom)))))))

(declare visible-symbol-at)

(def transform-grip-half-size 4)
(def transform-outline-width 1.25)

(defn- frame-border? [{:keys [corners zoom]} point]
  (when (seq corners)
    (some (fn [[from to]] (<= (v/distance-line-section from to point) (/ 2.5 zoom)))
          (v/polygon-edges corners))))

(defn- grip-face? [{origin :point :keys [operation rotation]} point zoom]
  (let [half (/ transform-grip-half-size zoom)
        border (/ transform-outline-width (* 2 zoom))
        offset (v/displacement origin point)]
    (case operation
      (:rotate :round-shape) (<= (v/len offset) (+ half border))
      :wrap (let [[x y] (v/rotate-degrees offset rotation)]
              (<= (v/len [x (max 0 (- (abs y) half))]) (+ (/ half 2) border)))
      (every? #(<= (abs %) (+ half border)) offset))))

(defn- transform-handle [state {:keys [zoom handles outline-only?]} point]
  (when (and (seq handles) (not outline-only?))
    (let [nearby (sort-by second (keep (fn [handle]
                                       (let [distance (v/distance point (:point handle))]
                                         (when (<= distance (/ 7 zoom)) [handle distance])))
                                     handles))]
      (or (some (fn [[grip]] (when (grip-face? grip point zoom) grip)) nearby)
          (when (seq nearby)
            ;; The extra click area is useful in clear space and should leave nearby ink pickable.
            (let [doc (document state)]
              (when-not (or (hit doc point (/ 0.75 zoom) (complement selection/painted-artwork-outline))
                            (visible-symbol-at doc point zoom))
                (ffirst nearby))))))))

(defn transform-field-at [state point]
  (when point
    (case (:operation (transform-handle state (selection-frame state) point))
      :rotate :angle
      :scale :percent
      nil)))

(defn arrow-handles [document object zoom]
  (into (arrows/handles object)
        (arrows/equilibrium-handles object (drawing/style document object) zoom)))

(def arrow-touch-handle-radius 15)

(defn handle-at [state point & [touch?]]
  (when (and point (#{:select :lasso :arrow} (:tool state)))
    (let [zoom (get-in state [:view :zoom])
          radius (/ (if touch? arrow-touch-handle-radius 7) zoom)
          doc (document state)
          candidates (sort-by first
                       (for [[kind id] (:selection state) :when (= kind :objects)
                             :let [object (get-in doc [:objects id])] :when (= :arrow (:kind object))
                             {:keys [key] p :point} (arrow-handles doc object zoom)
                             :let [distance (v/distance p point)]
                             :when (< distance radius)]
                         [distance [id key p]]))
          painted (first (filter (fn [[distance [_ key]]]
                                   (<= distance (/ (arrows/handle-radius key) zoom))) candidates))
          ;; Let the exposed shaft and nearby artwork take the pointer
          ;; outside the visible circles. Keep the extra reach in clear space.
          padded (when (and (not painted) (seq candidates)
                            (not (or (hit doc point (/ 0.75 zoom) (complement selection/painted-artwork-outline))
                                     (curve-mark-item state doc point zoom))))
                   (first candidates))]
      (when-let [[distance handle] (or painted padded)]
        (let [{:keys [dots pos dot-radius]}
              (when (#{:select :lasso} (:tool state)) (visible-symbol-at doc point zoom))]
          ;; A grip's larger target should leave the adjacent dot itself selectable.
          (when-not (and dot-radius (some #(let [d (v/distance point %)]
                                             (and (<= d dot-radius) (< d distance))) (or dots [pos])))
            handle))))))

(defn active-arrow-handle [state]
  (if-let [{:keys [mode handle]} (:gesture state)]
    (when (= :arrow-handle mode) handle)
    (handle-at state (pointer-position state))))

(defn arm-shape [state shape]
  (assoc (activate-tool (cancel state) :shape) :shape-brush shape :selection #{} :hover nil))

(declare pointer-move set-element begin-text-at begin-math-at curve-contact curve-reaction-participant)

(defn template-fusion-available? [{:keys [can-fuse?] :as template}]
  (and can-fuse? (not (#{:nodes :share} (template-join-mode template)))))

(defn reverse-template-fusion [state]
  (if (template-fusion-available? (:template state))
    (let [state (update-in state [:template :reverse-fusion?] not)
          gesture (:gesture state)]
      (cond
        (= :template (:mode gesture)) (pointer-move state (:last gesture) (:pointer-modifiers state))
        (:template-point state) (hover-template state (:template-point state) (:template-modifiers state))
        :else state))
    state))

(defn- joinable-attachments? [document selection atoms]
  (let [objects (filter #(= :objects (first %)) selection)]
    (or (empty? objects) (every? (m/attached-object-items document atoms) objects))))

(defn movable-join-anchor [document selection [kind id :as target]]
  (when (and (= :nodes kind)
             (or (= #{target} selection)
                 (let [atoms (m/component document id)]
                   (and (= atoms (m/selection-nodes document selection))
                        (joinable-attachments? document selection atoms)))))
    id))

(defn in-selection? [document selection [kind id :as item]]
  (or (contains? selection item)
      (and (= kind :bonds)
           (every? #(contains? selection [:nodes %]) (get-in document [:bonds id :nodes])))))

(defn- selected-item-scope [state item]
  (if (in-selection? (document state) (groups/selected-members (:selection state)) item)
    (groups/select-member item)
    #{item}))

(defn selection-padding? [state point item]
  (and point item (#{:select :lasso} (:tool state))
       (not (in-selection? (document state) (:selection state) item))
       ;; Clicks can reach further than a grab. Keep a small margin for thin or rounded ink.
       (nil? (target state point (= :lasso (:tool state)) (/ selection-grab-pixels (get-in state [:view :zoom]))))))

(defn- molecule-nodes [document atom]
  (let [atoms (or (reactions/linked-participant document atom) (m/component document atom))]
    (into #{} (map #(vector :nodes %)) atoms)))

(defn molecule-selection [document target]
  (when-let [atom (first (m/selection-nodes document #{target}))]
    (groups/member-selection (:groups document) (molecule-nodes document atom))))

(defn- picked-selection [document selected target items modifiers]
  (cond
    (:shift modifiers) (into selected items)
    (in-selection? document selected target) selected
    :else items))

(defn- single-atom-drag? [selection [kind :as item]]
  (and (= :nodes kind) (= #{item} selection)))

(defn- atom-movement [document id]
  (let [[fixed & others] (seq (m/neighbours document id))
        position (get-in document [:nodes id :pos])
        participant (when (or others (nil? fixed)) (reactions/linked-participant document id))
        pivot (when fixed (get-in document [:nodes fixed :pos]))
        length (when pivot (v/distance position pivot))]
    (cond
      (or others (next participant)) {:scope :molecule :participant participant}
      (and length (> length 1e-8)) {:scope :pivot :position position :fixed fixed :pivot pivot :length length}
      :else {:scope :atom :position position})))

(defn- atom-drag [document selection [_ id :as target]]
  (when (single-atom-drag? selection target)
    (let [{:keys [scope position fixed pivot length participant]} (atom-movement document id)]
      (case scope
        :atom {:position position}
        :pivot {:position position :pivot pivot :length length
                :limits (arrange/rotation-limits document fixed id 30)
                :clearance (delay (arrange/branch-clearance document {:fixed fixed :atoms #{id}}))}
        :molecule (let [atoms (or participant (m/component document id))
                        items (m/expand-selection document (m/molecular-items document atoms))]
                    {:molecule items :alignment (delay (arrange/alignment-geometry document items))})))))

(defonce ^:private separator-contexts (js/WeakMap.))

(defn- separator-context [document]
  (or (.get separator-contexts document)
      (let [context (reaction-suggestions/separator-context document (reaction-geometry/participant-boxes document))]
        (.set separator-contexts document context)
        context)))

(defn- separator-drag [document id]
  (when (and (seq (:schemes document)) (reactions/plus-sign? (get-in document [:objects id])))
    (let [claims (filter #{id} (mapcat m/step-objects (mapcat val (:schemes document))))
          linked? (boolean (seq claims))]
      (when (or (not linked?) (and (nil? (next claims)) (seq (reactions/plus-links document id))))
        (let [unlinked (if linked? (reactions/unlink-plus document id) document)]
          {:id id :box (drawing/bounds document [] [id]) :linked? linked?
           :unlinked unlinked :context (delay (separator-context unlinked))})))))

(defn- selected-overlap [state document pressed point modifiers]
  (let [items (:selection state)]
    (when (and (= :objects (first pressed)) (#{:select :lasso} (:tool state))
               (seq items) (not (or (:shift modifiers) (:pan modifiers) (contains? items pressed))))
      (let [radius (pointer-radius (:view state))]
        (or (when (some #(= :objects (first %)) items)
              (selection/selected-object-ink-at document point items))
            (when-let [id (atom-at document point radius :pick)]
              (when (and (items [:nodes id])
                         ;; A selected label's extra reach must not pull a shaft drag away.
                         (or (not (arrow-item? document pressed))
                             (not= pressed (arrow-near-atom document point id (get-in state [:view :zoom])))))
                [:nodes id]))
            (when-let [id (selection/bond-at document point (/ radius 5))]
              (when (in-selection? document items [:bonds id]) [:bonds id])))))))

(defn- gesture-origin [state doc point modifiers pending]
  (let [tool (:tool state)
        frame (when-not (or pending (:pan modifiers)) (selection-frame state))
        grip (transform-handle state frame point)
        handle (when-not (or frame pending) (handle-at state point (:touch? modifiers)))
        pressed (cond (or grip pending (= :shape tool)) nil
                      handle [:objects (first handle)]
                      (= :ring tool) (ring-target state point)
                      :else (target state point))
        ring (when-not (or grip handle (:pan modifiers))
               (grabbable-ring-interior state point pressed))
        covered (when-not (or pending handle ring) (selected-overlap state doc pressed point modifiers))
        pointed (when-not ring (or covered pressed))
        near-selection-start? (and (not (or grip handle covered (:pan modifiers)))
                                   (selection-padding? state point pointed))
        frame-grab? (and (not (or grip handle ring))
                         (or (nil? pointed) near-selection-start?)
                         (frame-border? frame point))]
    {:frame frame :grip grip :handle handle :pressed pressed :ring ring :covered covered
     :near-selection-start? near-selection-start? :frame-grab? frame-grab?
     :target (when-not frame-grab? pointed)}))

(defn chemistry-drag-scope [{:keys [hover tool gesture pointer-modifiers] :as state}]
  (when (and (#{:select :lasso} tool) (#{:nodes :bonds} (first hover))
             (not (or gesture (:space state) (:pan pointer-modifiers) (:item-menu state) (editing? state))))
    (when-let [point (pointer-position state)]
      (let [doc (document state)
            {:keys [target grip handle near-selection-start?]} (gesture-origin state doc point pointer-modifiers (pending-arrow state))
            [kind] target]
        (when (and (#{:nodes :bonds} kind) (not (or grip handle near-selection-start?)))
          (let [items (m/expand-selection doc (selected-item-scope state target))
                selected (picked-selection doc (:selection state) target items pointer-modifiers)]
            (cond
              (single-atom-drag? selected target)
              (:scope (atom-movement doc (second target)))
              (and (= :bonds kind) (= #{target} selected)) :bond
              :else :selection)))))))

(defn begin-gesture [state point modifiers]
  (let [state (cond-> state (not (:pan modifiers)) (dissoc :symbol-selection))
        doc (document state)
        pending (pending-arrow state)
        {:keys [frame grip handle pressed ring covered near-selection-start? frame-grab? target]}
        (gesture-origin state doc point modifiers pending)
        ring-selected? (and ring (ring-face-selected? doc (:selection state) (:face ring)))
        arrow-body? (arrow-item? doc target)
        target-items (cond
                       ring (m/expand-selection doc (molecule-nodes doc (first (:face ring))))
                       target (m/expand-selection doc (selected-item-scope state target))
                       :else #{})
        already-selected? (if ring (set/subset? target-items (:selection state))
                            (contains? (:selection state) target))
        mode (cond (:pan modifiers) :pan
                   frame-grab? :move
                   grip :transform
                   handle :arrow-handle
                   (and (= :arrow (:tool state)) arrow-body?) :move
                   (= (:tool state) :bond) :bond
                   (= (:tool state) :chain) :chain
                   (= (:tool state) :arrow) :arrow
                   (= (:tool state) :ring) :ring
                   (= (:tool state) :shape) :shape
                   (= (:tool state) :bridge) :bridge
                   (= (:tool state) :template) :template
                   (or ring (and target (not near-selection-start?))) :move
                   (= :lasso (:tool state)) :lasso
                   :else :box)
        subtracting? (and (#{:box :lasso} mode) (:alt modifiers))
        selection (cond (or (:pan modifiers) grip frame-grab? subtracting? near-selection-start? (= :bridge (:tool state))) (:selection state)
                        (and (= :bond mode) (not= :bonds (first target))) #{}
                        (and (= :arrow (:tool state)) (not= :objects (first target))) #{}
                        (= :shape (:tool state)) #{}
                        ring-selected? (:selection state)
                        :else (picked-selection doc (:selection state) target target-items modifiers))
        moving (if (= mode :move) (reaction-geometry/with-conditions doc selection) selection)
        atom (when (= mode :move) (atom-drag doc moving target))
        join-anchor (when (= mode :move) (movable-join-anchor doc selection target))
        label-grab? (boolean (when join-anchor (atom-glyph-hit doc point [[0 join-anchor]])))
        bond-atom (when (and (= mode :bond) (= :nodes (first target))) (second target))
        bond-grip-offset (when (and bond-atom (some #(= bond-atom (second %)) (atom-label-hits doc point)))
                           (v/displacement point (get-in doc [:nodes bond-atom :pos])))
        bond-only? (and (= :bonds (first target)) (= #{target} moving))
        single-object (when (and (= mode :move) (= :objects (first target)) (= #{target} moving)) (second target))
        plus-drag (when single-object (separator-drag doc single-object))
        condition (when (and (= mode :move) (nil? plus-drag))
                    (let [items (or (:molecule atom) moving)
                          objects (into [] (keep (fn [[kind id]] (when (= kind :objects) id))) items)
                          entry (cond single-object {:object single-object}
                                      (or (seq objects) ring (#{:nodes :bonds} (first target)))
                                      {:objects objects :atoms (m/selection-nodes doc items)})]
                      (when entry (reaction-geometry/condition-drag doc entry))))
        condition-copy-items (when (get-in condition [:source :path]) (or (:molecule atom) selection))
        branch (when (and (= mode :move) (not atom) (not bond-only?))
                 (arrange/selected-branch doc moving))
        arrow-type (:arrow-style state :normal)
        curved? (curved-arrow-tool? state)
        participant-arrow? (and (= :arrow mode) (not pending) (reactions/participant-arrow-types arrow-type))
        reaction-source (when participant-arrow?
                          (let [zoom (get-in state [:view :zoom])]
                            (if curved?
                              (curve-reaction-participant doc point zoom arrow-type)
                              (picked-participant doc point zoom))))
        reaction-drag? (and participant-arrow?
                            (or (not curved?) reaction-source
                                (not (and (= :normal arrow-type)
                                          (curve-contact doc point (get-in state [:view :zoom]) arrow-type)))))
        [arrow-id handle-key handle-point] handle
        balance? (and (= mode :arrow-handle) (arrows/balance-handle? handle-key))
        reaction-end (when (= mode :arrow-handle)
                       (reaction-geometry/reaction-end doc (first handle) (second handle)))
        link-existing? (and (= mode :arrow-handle)
                            (reaction-edit/linkable-end? doc (first handle) (second handle)))
        carries-conditions? (and (= mode :arrow-handle)
                                 (not= #{target} (reaction-geometry/with-conditions doc #{target})))]
    (let [state (cond-> (assoc state :selection selection
                       :gesture (cond-> {:mode mode :start point :last point :base doc :target target :points [point]
                                         :selection moving :target-items target-items :before-selection (:selection state)
                                         :view (:view state) :modifiers modifiers :handle handle}
                                  already-selected? (assoc :toggle-selection? true)
                                  (and near-selection-start? (not frame-grab?))
                                  (assoc :click-selection (into (if (:shift modifiers) (:selection state) #{}) target-items))
                                  frame-grab? (assoc :frame-grab? true)
                                  ring (assoc :ring-interior? (if ring-selected? :selection :molecule))
                                  (and ring-selected? (:shift modifiers) (not already-selected?))
                                  (assoc :click-selection (into selection target-items))
                                  covered (assoc :click-selection (m/expand-selection doc #{pressed}))
                                  (and (not covered) (not= selection target-items)
                                       (= :move mode) (= :bonds (first target))
                                       (#{:select :lasso} (:tool state))
                                       (not-any? modifiers [:shift :alt :align]))
                                  (assoc :click-selection target-items)
                                  (= mode :move) (assoc :alignment (delay (arrange/alignment-geometry doc moving))
                                                        :join-anchor join-anchor :label-grab? label-grab?
                                                        :atom-drag atom :bond-only? bond-only?)
                                  (and (= mode :move) (= :bonds (first target)) (> (count selection) 1))
                                  (assoc :moving-ring (delay (templates/moving-ring doc (second target) moving)))
                                  branch (assoc :branch-side branch)
                                  condition (assoc :condition-drag condition)
                                  plus-drag (assoc :plus-drag plus-drag)
                                  (and (= mode :move) (or (not atom) condition-copy-items))
                                  (assoc :duplicate (delay (let [[drawing items ids] (arrange/duplicate doc (or condition-copy-items selection) [0 0])]
                                                             {:document drawing :selection items
                                                              :condition-drag (reaction-geometry/condition-copy-drag drawing condition ids)
                                                              :alignment (delay (arrange/alignment-geometry drawing items))})))
                                  (= mode :bridge) (assoc :bridge-start (or (get-in state [:bridge :start]) (bridge-atom target)))
                                  (= mode :bond) (assoc :bond-properties (:bond-properties state {:order 1 :display :solid}))
                                  bond-grip-offset (assoc :bond-grip-offset bond-grip-offset)
                                  (and (= mode :bond) (= :bonds (first target))) (assoc :painted-bonds {(second target) point})
                                  reaction-drag? (assoc :reaction-source reaction-source)
                                  (or reaction-drag? link-existing?)
                                  (assoc :reaction-context (delay (reaction-edit/direct-link-context doc)))
                                  (and link-existing? (reaction-edit/partial-reaction? doc (first handle)))
                                  (assoc :open-reaction-end? true)
                                  balance?
                                  (assoc :balance-drag (delay (let [arrow (get-in doc [:objects arrow-id])]
                                                               (arrows/balance-drag arrow (drawing/style doc arrow)
                                                                                    (get-in state [:view :zoom])
                                                                                    handle-key handle-point))))
                                  (and (= mode :arrow-handle) (not (or balance? (#{:from :to} handle-key))))
                                  (assoc :bend-clearance (delay (reaction-geometry/bend-clearance doc arrow-id)))
                                  reaction-end (assoc :reaction-end reaction-end)
                                  carries-conditions? (assoc :carries-conditions? true)
                                  grip (assoc :frame frame :grip grip)))
                  (#{:arrow :shape} (:tool state)) (assoc :hover nil :message nil)
                  (and (= mode :pan) (:space state)) (assoc :space-panned? true))]
      (if (or subtracting? (and pending (= mode :arrow))
              (#{:ring :template :bridge} mode) (get-in state [:gesture :painted-bonds]))
        (pointer-move (dissoc state :template-preview) point modifiers)
        state))))

(defn ring-fill-colour [state]
  (get state :ring-fill-colour (second (first ring-fills/palette))))

(defn- ring-fill-visibility [document from to]
  (let [exposed? (selection/sweep-visibility document from to)]
    (fn [face interval] (exposed? (drawing/ring-fill-item document face) interval))))

(defn ring-fill-sampling? [state]
  (and (= :ring-fill (:tool state))
       (contains? #{nil :ring-fill} (get-in state [:gesture :mode]))
       (get-in state [:pointer-modifiers :alt])))

(defn ring-fill-target [state]
  (let [sampling? (ring-fill-sampling? state)]
    (when (and (= :ring-fill (:tool state)) (or sampling? (not-any? state [:gesture :ring-preview-paused?])))
      (when-let [point (pointer-position state)]
        (let [doc (document state)
              {:keys [face] :as shape} (if sampling? (ring-fills/painted-shape-at doc point)
                                         (ring-fills/shape-at doc point))]
          (when (and face ((ring-fill-visibility doc point point) face [0 1]))
            shape))))))

(defn arm-ring-fill [state colour]
  (-> (activate-tool (cancel state) :ring-fill)
      (dissoc :ring-preview-paused?)
      (assoc :ring-fill-colour colour :hover nil)))

(defn- paint-rings [state segments]
  (if (ring-fill-sampling? state)
    (update state :gesture dissoc :preview)
    (let [{:keys [base painted preview]} (:gesture state)
          touched (into #{} (mapcat (fn [[from to]]
                                     (ring-fills/swept-faces base from to (ring-fill-visibility base from to))))
                        segments)
          colour (ring-fill-colour state)
          changes (remove #(or (painted %) (ring-fills/fill-matches? base % colour)) touched)
          painted (into painted changes)]
      (cond-> state
        (seq touched) (assoc-in [:gesture :reached?] true)
        (seq painted) (update :gesture assoc :painted painted
                              :preview (reduce #(ring-fills/set-fill %1 %2 colour) (or preview base)
                                               (if preview changes painted)))))))

(defn- begin-ring-fill [state point modifiers]
  (-> state (track-pointer point modifiers)
      (assoc :gesture {:mode :ring-fill :base (document state) :start point :last point :painted #{}}
             :message nil)
      (paint-rings [[point point]])))

(defn- finish-ring-fill [state preview]
  (let [{:keys [painted reached?]} (:gesture state)
        colour (ring-fill-colour state)]
    (if (ring-fill-sampling? state)
      (if-let [picked (get-in preview [:ring-fills (:face (ring-fill-target state))])]
        (let [swatch (str/upper-case picked)]
          (assoc (cancel state) :ring-fill-colour swatch :custom-fill-colour swatch :message "Ring fill colour picked"))
        (assoc (cancel state) :message "Point at a filled ring to pick its colour"))
      (cond
        (seq painted) (assoc (commit state preview) :message (if colour "Ring colours applied" "Ring fills cleared"))
        reached? (assoc (cancel state) :message (if colour "Reached rings already use this colour" "Reached rings are already clear"))
        :else (assoc (cancel state) :message "Click or drag through a bounded ring")))))

(defn arm-eraser [state]
  (assoc (activate-tool (cancel state) :erase) :hover nil :selection #{}))

(def ^:private eraser-reach 4) ;; Screen pixels for both picking and sweep sampling.

(defn- visible-symbol-at [document point zoom]
  (when-let [{:keys [atom bracket pos] [a b] :box :as mark} (annotations/at document point zoom)]
    ;; An attached mechanism arrow and its electron mark can share a point.
    (let [owner (if bracket [:objects bracket] [:nodes atom])
          covered? #(covering-object document % owner m/layerable-artwork?)]
      (when (and (not (covered? point))
                 (or (selection/inside-box? (into a b) point) (not (covered? pos))))
        mark))))

(defn- text-target [state point]
  (let [document (document state)
        {:keys [atom] [a b] :box} (annotations/at document point (get-in state [:view :zoom]))]
    (or (when (and atom (selection/inside-box? (into a b) point))
          (let [item [:nodes atom]]
            (or (covering-object document point item) item)))
        (target state point true))))

(defn- erase-target [document point {:keys [zoom]}]
  (or (visible-symbol-at document point zoom)
      (let [radius (/ eraser-reach zoom)
            item (hit document point radius)
            [distance id] (bracket-hit document point radius)]
        ;; Follow the visible bracket at a crossing, without taking a nearby bond.
        (if (and (seq (get-in document [:objects id :bracket-peers]))
                 (or (zero? distance) (nil? item)))
          [:objects id]
          item))))

(defn- erase-at [state points]
  (let [{:keys [base erased]} (:gesture state)
        view (:view state)
        targets (into erased (keep #(erase-target base % view)) points)]
    (if (= targets erased) state
      (let [{items true marks false} (group-by vector? targets)
            by-repeat (group-by #(not-empty (get-in base (conj % :bracket-peers))) items)
            units (disj (set (keys by-repeat)) nil)
            other-items (by-repeat nil)
            preview (cond-> base
                      (seq units) (repeat-units/remove-units units)
                      (seq other-items) (construction/delete-items (set other-items) {:prune-carbons? true})
                      (seq marks) (annotations/remove-marks marks))
            {:keys [document] :as reflow} (reaction-geometry/reflow-edited-participants base (reflow-annotations base preview))]
        (update state :gesture assoc :erased targets :preview document :reaction-arrow-obstacles (:arrow-artwork reflow)
                :reaction-spacing-message (reaction-spacing-message reflow))))))

(defn- begin-erase [state point modifiers]
  (-> state (track-pointer point modifiers)
      (assoc :gesture {:mode :erase :base (document state) :start point :last point :erased #{}}
             :hover nil :selection #{} :message nil)
      (erase-at [point])))

(defn- paint-elements [state hits]
  (let [{:keys [visited element] :as gesture} (:gesture state)
        fresh (sort (remove visited hits))]
    (if (empty? fresh) state
      (let [paint (fn [{:keys [edited] :as stroke} id]
                    (let [node (get-in edited [:nodes id])
                          replacement (atoms/choose-element node element)
                          stroke (update stroke :visited conj id)]
                      (cond
                        (= node replacement) stroke
                        (get-in node [:abbreviation :ports]) (update stroke :blocked conj id)
                        :else (-> stroke (update :edited m/edit-atom id replacement)
                                  (update :changed conj id)))))
            stroke (reduce paint gesture fresh)]
        (assoc state :gesture
               (if (identical? (:edited gesture) (:edited stroke)) stroke
                 ;; Preview the same map, label and geometry updates that release commits.
                 (let [preview (commit state (m/retain-warnings (:edited stroke)))]
                   (assoc stroke :preview (get-in preview [:history :present])
                          :reaction-spacing-message (:reaction-spacing-message preview)))))))))

(defn- begin-element [state point modifiers]
  (let [[kind id :as item] (target state point)
        base (document state)]
    (cond-> (-> state (track-pointer point modifiers)
                (assoc :gesture {:mode :element :base base :edited base :start point :last point
                                 :target item :element (:element-tool state) :visited #{} :changed #{} :blocked #{}}
                       :hover nil :message nil))
      (= kind :nodes) (paint-elements [id]))))

(defn- swept-atoms [document from to radius]
  (let [span [from to]
        broad (v/segment-box span radius)
        exposed? (selection/sweep-visibility document from to)]
    (into (into #{}
                (keep (fn [[id {:keys [pos]}]]
                        (when (exposed? [:nodes id]
                                        (v/segment-circle-interval from to pos
                                                                   (atom-pick-radius document id pos radius)))
                          id)))
                (pick-bounds/overlapping (pick-bounds/atom-index (:nodes document)) broad))
          (keep (fn [[id _ box]]
                  (when (exposed? [:nodes id] (v/segment-box-interval from to box)) id)))
          (pick-bounds/overlapping (label-pick-bounds document) (v/segment-box span 0)))))

(def formal-charge-tools
  {:formal-plus [1 false] :formal-minus [-1 false] :circle-plus [1 true] :circle-minus [-1 true]})

(defn arm-annotation [state brush]
  (assoc (activate-tool (cancel state) :annotation) :annotation-brush brush :selection #{} :hover nil
         :message (when (= brush :lone-pair) "Click an atom to add a lone pair · Drag to choose a side")))

(defn- annotation-target [state point]
  (visible-atom-at (document state) point (pointer-radius (:view state)) nil))

(defn begin-numbering [state]
  (let [state (activate-tool (cancel state) :select)]
    (assoc state :hover nil
           :number-edit {:base (document state) :start "1" :order []})))

(defn- preview-numbering [state start order]
  (let [draft (assoc (:number-edit state) :start start :order order)]
    (try
      (let [preview (atoms/number-atoms (:base draft) order (js/Number start))]
        (assoc state :number-edit (assoc (dissoc draft :error) :preview preview)))
      (catch :default error
        (assoc state :number-edit (assoc (dissoc draft :preview) :error (.-message error)))))))

(defn change-number-start [state start]
  (preview-numbering state start (get-in state [:number-edit :order])))

(defn- numbering-target [{:keys [view number-edit]} point]
  (when-let [id (visible-atom-at (:base number-edit) point (pointer-radius view) nil)]
    [:nodes id]))

(defn- pick-atom-number [state point]
  (if-let [[_ id] (numbering-target state point)]
    (let [{:keys [start order]} (:number-edit state)
          updated (if (some #{id} order) (filterv #(not= id %) order) (conj order id))]
      (preview-numbering state start updated))
    state))

(defn apply-numbering [state]
  (let [{:keys [base order preview]} (:number-edit state)]
    (cond
      (not= base (get-in state [:history :present])) (cancel state)
      (and (seq order) preview) (-> state (dissoc :number-edit) (commit preview)
                                   (assoc :hover nil :message (str "Numbered " (count order) " atoms")))
      :else state)))

(defn- pointed-symbol [state point]
  (when (#{:select :lasso :annotation} (:tool state))
    (when-let [{:keys [bracket box] :as mark} (visible-symbol-at (document state) point (get-in state [:view :zoom]))]
      (when (and (not (and bracket (= :annotation (:tool state))))
                 (or (and bracket (selection/inside-box? (apply into box) point))
                     (not (or (handle-at state point) (transform-handle state (selection-frame state) point)))))
        mark))))

(defn selected-symbol [state]
  (when (and (#{:select :lasso} (:tool state)) (empty? (:selection state)))
    (annotations/resolve-mark (document state) (:symbol-selection state))))

(defn atom-mark-at [state point]
  (let [{:keys [atom] [a b] :box :as mark} (visible-symbol-at (document state) point (get-in state [:view :zoom]))]
    (when (and atom (selection/inside-box? (into a b) point)) mark)))

(defn select-symbol [state mark]
  (assoc state :tool (if (= :lasso (:tool state)) :lasso :select)
               :selection #{} :hover nil :symbol-selection mark))

(defn reset-lone-pair-position [state]
  (if-let [{:keys [atom index] :as mark} (selected-symbol state)]
    (try
      (let [base (document state)
            updated (annotations/reset-lone-pair-position base atom index)]
        (assoc (commit state updated)
               :symbol-selection (annotations/resolve-mark updated mark)
               :message (if (= updated base) "Lone pair already at its automatic position" "Lone pair repositioned")))
      (catch cljs.core.ExceptionInfo error (assoc state :message (ex-message error))))
    state))

(defn hover-symbol [state]
  (when (#{:select :lasso :annotation :erase} (:tool state)) (:symbol-hover state)))

(defn delete-symbol
  ([state]
   (when (and (#{:select :lasso} (:tool state)) (nil? (:gesture state)))
     (when-let [mark (or (selected-symbol state) (when (empty? (:selection state)) (hover-symbol state)))]
       (delete-symbol state mark))))
  ([state mark]
   (assoc (commit state (annotations/remove-mark (document state) mark))
          :message (str "Removed " (annotations/mark-name (:symbol mark))))))

(defn- begin-lone-pair [state point modifiers target]
  (if-let [id (or (:atom target) (annotation-target state point))]
    (let [base (document state)
          mark (get-in base [:nodes id :chemical-symbols (:index target)])]
      (if (or mark (annotations/can-add-pair? base id))
        (assoc (track-pointer state point modifiers) :gesture
               {:mode :lone-pair :base base :start point :last point :atom id :mark mark :view (:view state)})
        (assoc state :message annotations/lone-pair-limit-message)))
    (assoc state :message "Start on an atom or a lone pair")))

(defn- begin-symbol-move [state point modifiers target]
  (if (and (= :annotation (:tool state)) (= :lone-pair (:annotation-brush state)) (= :lone-pair (:symbol target)))
    (begin-lone-pair state point modifiers target)
    (assoc (track-pointer state point modifiers) :hover nil :symbol-hover nil :message nil
           :gesture {:mode :symbol-move :base (document state) :start point :last point :symbol-target target
                     :before-symbol (:symbol-selection state)})))

(defn- bracket-target [state point]
  (when-let [[_ id] (bracket-hit (document state) point (pointer-radius (:view state)))]
    [:objects id]))

(defn- bracket-at [state point]
  (when-let [item (bracket-target state point)]
    (first (brackets/annotation-targets (document state) #{item}))))

(defn- annotate-brackets [state ids brush]
  (let [doc (document state)
        unmarked (when (= brush :double-dagger)
                   (remove #(get-in doc [:objects % :transition-state?]) ids))
        edit (case brush
               :overall-plus #(brackets/adjust-charge %1 %2 1)
               :overall-minus #(brackets/adjust-charge %1 %2 -1)
               :double-dagger brackets/toggle-transition-state)]
    (commit state (reduce edit doc (or (seq unmarked) ids)))))

(defn annotate-selected-brackets [state brush]
  (let [doc (document state)
        items (mapcat #(groups/leaves (:groups doc) %) (:selection state))]
    (if-let [ids (seq (brackets/annotation-targets doc items))]
      (annotate-brackets state ids brush)
      state)))

(defn arm-bracket-annotation [state brush]
  (assoc (activate-tool (cancel state) :bracket-annotation) :bracket-annotation-brush brush
         :selection #{} :hover nil))

(defn- place-bracket-annotation [state point]
  (if-let [id (bracket-at state point)]
    (annotate-brackets state [id] (:bracket-annotation-brush state))
    state))

(defn- place-annotation [state point modifiers]
  (let [brush (:annotation-brush state)
        doc (document state)]
    (case brush
      :lone-pair (begin-lone-pair state point modifiers nil)
      (:overall-plus :overall-minus)
      (let [charge (if (= brush :overall-plus) 1 -1)]
        (commit state (if-let [id (bracket-at state point)]
                        (brackets/adjust-charge doc id charge)
                        (assoc-in doc [:objects (m/next-id doc)]
                                  (with-drawing-colour state (annotations/overall-charge doc point charge))))))
      (if-let [id (annotation-target state point)]
        (try
          (let [updated (if (= brush :radical)
                          (annotations/toggle-doublet doc id)
                          (apply annotations/adjust-charge doc id (formal-charge-tools brush)))]
            (commit state updated))
          (catch :default error (assoc state :message (.-message error))))
        (assoc state :message "Click an atom to place this symbol")))))

(defn- separator-message [{:keys [role molecule transferred?] :as link}]
  (cond
    transferred? (str "Plus sign transferred" (when molecule (if (= role :reactants) " · Reactant linked" " · Product linked")))
    molecule (if (= role :reactants) "Reactant and plus sign linked" "Product and plus sign linked")
    link "Plus sign linked"))

(defn- plus-placement [state point modifiers]
  (let [doc (document state)
        id (m/next-id doc)
        mark (with-drawing-colour state (m/plus-mark doc point))
        context (when (and (seq (:schemes doc)) (not (:shift modifiers))) (separator-context doc))]
    (assoc (reaction-suggestions/plus-placement doc id mark context) :id id)))

(defn plus-preview [state]
  (when (and (= :plus (:tool state)) (nil? (:gesture state)))
    (when-let [point (pointer-position state)]
      (plus-placement state point (:pointer-modifiers state)))))

(defn place-plus [state point modifiers]
  (let [{:keys [id mark link error]} (plus-placement state point modifiers)]
    (if error
      (track-pointer (dissoc state :message) point modifiers)
      (let [doc (reaction-suggestions/attach-separator (document state) id mark link)]
        (-> state (commit doc) (assoc :tool :arrow :selection #{} :hover nil
                                    :arrow-preview-paused? true :message (separator-message link)))))))

(defn- separator-drop [document {:keys [id box linked? unlinked context]} offset point]
  (let [box (arrange/translated-box box offset)]
    (when-let [{:keys [path] :as link} (reaction-suggestions/separator-link @context id box)]
      (when-not (some #{id} (get-in document (conj path :pluses)))
        (let [mark (update (get-in document [:objects id]) :pos v/translate offset)
              fitted (reaction-suggestions/fit-separator document id point mark box (assoc link :transferred? linked?))]
          (cond-> fitted
            (:link fitted) (assoc :document (reaction-suggestions/attach-separator unlinked id (:mark fitted) link))))))))

(defn begin-alternative-group [state query]
  (let [state (cancel state)
        base (document state)
        sites (alternatives/alternative-sites base query)
        bonds (alternatives/query-bonds base query)
        valence (count bonds)
        order (if (= 1 valence) (vec bonds) [])
        name (alternatives/next-name base)
        eligible (into #{} (keep (fn [[component n]] (when (<= valence n) component))) (frequencies (vals sites)))
        sites (into {} (filter (comp eligible val)) sites)]
    (if (< (count eligible) 2)
      (assoc state :message (str "Draw at least two separate alternatives with " valence
                                 (if (= 1 valence) " free single bond end each" " free single bond ends each")))
      (assoc state :alternative-edit {:base base :query query :bonds bonds :valence valence :order order
                                     :sites sites :ports [] :counts {} :name name
                                     :preview (alternatives/preview base query [] name (vec bonds) {})}
                   :selection #{} :hover nil :tool :select :message nil))))

(defn ranking-query? [{:keys [valence order]}]
  (< (count order) valence))

(defn- alternative-pick-at [state point]
  (let [{:keys [bonds sites] :as edit} (:alternative-edit state)
        [kind id] (target (dissoc state :alternative-edit) point)]
    (if (ranking-query? edit)
      (when (and (= :bonds kind) (bonds id)) id)
      (when (and (= :nodes kind) (sites id)) id))))

(defn- pick-alternative-port [state point]
  (let [{:keys [base query sites ports name order counts valence] :as edit} (:alternative-edit state)]
    (if-let [id (alternative-pick-at state point)]
      (if (ranking-query? edit)
        (update-in state [:alternative-edit :order]
                   (fn [order] (if (some #{id} order) (filterv #(not= id %) order) (conj order id))))
        (let [component (sites id)
              ports (cond
                      (some #{id} ports) (filterv #(not= id %) ports)
                      (= 1 valence) (conj (filterv #(not= component (sites %)) ports) id)
                      (= valence (counts component)) ports
                      :else (conj ports id))
              {:keys [counts ranks]} (alternatives/port-ranks sites ports)]
          (update state :alternative-edit assoc :ports ports :counts counts :hover id
                  :preview (alternatives/preview base query ports name order ranks))))
      state)))

(defn place-alternative-group [state]
  (let [{:keys [base query ports name counts valence order]} (:alternative-edit state)]
    (cond
      (not= base (get-in state [:history :present])) (assoc (cancel state) :message "The drawing changed. Define the R-group again.")
      (not (alternatives/ready? valence counts)) state
      :else
      (let [{:keys [document title]} (alternatives/define-group base query ports name order)]
        (assoc (commit state document) :selection (m/expand-selection document #{title})
               :message (str "Defined " name " with " (count counts) " alternatives"))))))

(defn- map-atom-at [state point]
  (let [[kind id] (target state point)]
    (when (= :nodes kind) id)))

(defn- active-map-gesture? [draft gesture]
  (and (= :atom-map (:role draft)) (= (:active draft) (:map-index gesture))
       (identical? (reaction-edit/current-step draft) (:map-step gesture))))

(defn map-gesture [{:keys [reaction-edit gesture]}]
  (when (and (= :reaction-map (:mode gesture)) (active-map-gesture? reaction-edit gesture))
    gesture))

(defn- active-role-box? [draft gesture]
  (and (= :reaction-box (:mode gesture))
       (= (:role draft) (:role gesture)) (= (:active draft) (:step-index gesture))
       (identical? (reaction-edit/current-step draft) (:step gesture))
       (not (:fragment-edit draft))))

(defn- update-reaction-draft [state {:keys [layout-items layout-preview] :as draft}]
  (let [old (:reaction-edit state)
        next (assoc state :reaction-edit draft)
        next (cond
               (identical? layout-preview (:layout-preview old)) next
               (nil? layout-preview) (unframe-layout next :reaction-edit)
               (or (nil? (:framed-view old)) (= (:view state) (:framed-view old)))
               (frame-layout next :reaction-edit (arrange/bounds layout-preview layout-items))
               :else next)]
    (if (or (and (map-gesture state) (not (map-gesture next)))
            (and (active-role-box? old (:gesture state)) (not (active-role-box? draft (:gesture next)))))
      (dissoc next :gesture)
      next)))

(defn change-reaction [state edit & args]
  (let [draft (:reaction-edit state)]
    (update-reaction-draft state (reaction-edit/record-change draft (apply reaction-edit/change draft edit args)))))

(defn- reaction-history [state edit]
  (update-reaction-draft state (reaction-edit/change (:reaction-edit state) edit)))

(defn- reaction-role-target [state role point]
  (if (reaction-edit/member-roles role)
    (artwork-with-ring-interior state point (target state point true))
    (target state point)))

(defn- reaction-condition-id [draft [kind id]]
  (when (and (= :objects kind) (reaction-edit/condition-caption? draft id)) id))

(defn- direct-condition-edit [draft item]
  (when-not (or (:fragment-edit draft) (#{:above :below :new-step} (:role draft)))
    (reaction-condition-id draft item)))

(defn reaction-pick-preview [{:keys [gesture text-edit reaction-edit] :as state}]
  (let [role (:role reaction-edit)]
    (cond
      (active-role-box? reaction-edit gesture)
      (when (:area-dragged? gesture)
        {:box-picks (mapv #(reaction-edit/role-preview reaction-edit %) (:role-picks gesture))})

      (not (or gesture text-edit (:destination-choice reaction-edit)))
      (when-let [point (pointer-position state)]
        (let [[kind id :as item] (reaction-role-target state role point)
              caption (direct-condition-edit reaction-edit item)]
          (cond
            caption {:caption-hover caption}
            (and (= role :atom-map) (= kind :nodes))
            {:map-hover (reaction-edit/map-pick-preview reaction-edit id)}
            :else (when-let [preview (reaction-edit/role-preview reaction-edit item)]
                    {:role-preview preview})))))))

(declare edit-reaction-caption)

(defn- reaction-destinations-at [state point]
  (let [[kind arrow] (target state point true)
        {:keys [choices keep-existing?]} (get-in state [:reaction-edit :destination-choice])]
    (when (= kind :objects)
      (let [matches (keep (fn [[id arrows]] (when (some #{arrow} arrows) id)) choices)]
        (if keep-existing?
          (when (seq matches) [:merge])
          matches)))))

(defn- pick-reaction [state point modifiers]
  (let [{:keys [reaction-edit view]} state]
    (if (:destination-choice reaction-edit)
      (let [[destination & others] (reaction-destinations-at state point)]
        (if (seq others)
          (assoc-in state [:reaction-edit :error] "This arrow belongs to several schemes · Browse with ← / →")
          (finish-reaction-destination state destination)))
      (let [[kind id :as item] (reaction-role-target state (:role reaction-edit) point)
            step (reaction-edit/current-step reaction-edit)
            caption (direct-condition-edit reaction-edit item)]
        (cond
          caption (edit-reaction-caption (track-pointer state point modifiers) caption point)
          (and (nil? item) step (reaction-edit/member-roles (:role reaction-edit))
               (not (:fragment-edit reaction-edit)))
          (-> state (track-pointer point modifiers)
              (assoc :gesture {:mode :reaction-box :start point :last point :view view :modifiers modifiers
                               :role (:role reaction-edit) :step step :step-index (:active reaction-edit)}))
          (and (= :atom-map (:role reaction-edit)) (= :nodes kind) (reaction-edit/atom-side step id))
          (-> state (track-pointer point modifiers)
              (assoc :gesture {:mode :reaction-map :start point :last point :view view
                               :map-atom id :map-step step :map-index (:active reaction-edit)}))
          :else (change-reaction state reaction-edit/pick item))))))

(defn- preview-role-box [{:keys [reaction-edit] :as state} start point]
  (if (active-role-box? reaction-edit (:gesture state))
    (assoc-in state [:gesture :role-picks]
              (when (get-in state [:gesture :area-dragged?])
                (reaction-edit/enclosed-role-picks reaction-edit (selection/rectangle (document state) start point))))
    state))

(defn finish-role-box [{:keys [gesture reaction-edit] :as state}]
  (let [next (dissoc state :gesture)]
    (if (active-role-box? reaction-edit gesture)
      (if (:area-dragged? gesture)
        (change-reaction next #(reduce reaction-edit/pick % (:role-picks gesture)))
        (change-reaction next reaction-edit/pick nil))
      next)))

(defn- preview-map-drag [state {:keys [map-atom map-dragged? start] :as gesture} point]
  (let [draft (:reaction-edit state)]
    (if (active-map-gesture? draft gesture)
      (if (or map-dragged? (> (* (get-in state [:view :zoom]) (v/distance start point)) 4))
        (let [to (map-atom-at state point)]
          (update state :gesture assoc :map-dragged? true :map-target to
                  :map-preview (reaction-edit/preview-map draft map-atom to)))
        state)
      (update state :gesture dissoc :map-preview :map-target))))

(defn pointer-down [state point modifiers]
  (let [state (dismiss-open-result state)
        bridge-index (when-not (:pan modifiers) (bridge-preview-index state point))]
    (cond
      (:pan modifiers) (begin-gesture state point modifiers)
      (pending-arrow state) (begin-gesture state point modifiers)
      (:structure-preview state)
      (let [comparison? (get-in state [:structure-preview :apply-after-on-dismiss?])
            dismissed (dismiss-structure-preview state)]
        (if (and comparison? (#{:select :lasso} (:tool state)))
          (begin-gesture dismissed point modifiers)
          dismissed))
      (:number-edit state) (pick-atom-number (track-pointer state point modifiers) point)
      (:similar-selection state) (pick-similar-reference (track-pointer state point modifiers) point)
      (:alternative-edit state) (pick-alternative-port (track-pointer state point modifiers) point)
      (:transform-edit state) (cancel (track-pointer state point modifiers))
      (:alignment state)
      (let [state (preview-alignment (track-pointer state point modifiers) point)
            target (get-in state [:alignment :target])]
        (cond
          (and (:touch? modifiers) (not (#{:axis :selection} target)))
          (update state :alignment #(cond-> (assoc % :touch-reference? true)
                                     (nil? target) (dissoc :last-reference)))
          (and target (not (#{:axis :selection} target)))
          (place-alignment state)
          :else (cancel state)))
      (:branch-edit state) (place-branch (preview-branch (track-pointer state point modifiers) point modifiers))
      (:reaction-extension state) (place-extension (preview-extension state point modifiers))
      (:reaction-edit state) (pick-reaction state point modifiers)
      (= :plus (:tool state)) (place-plus state point modifiers)
      (= :bracket-annotation (:tool state)) (place-bracket-annotation state point)
      (= :ring-fill (:tool state)) (begin-ring-fill state point modifiers)
      (= :erase (:tool state)) (begin-erase state point modifiers)
      (= :element (:tool state)) (begin-element state point modifiers)
      (= :text (:tool state)) (begin-text-at state point modifiers)
      (= :math (:tool state)) (begin-math-at state point)
      (some? bridge-index) (bridge-option (track-pointer state point modifiers) :bridge-index bridge-index)
      :else (if-let [symbol (pointed-symbol state point)]
              (begin-symbol-move state point modifiers symbol)
              (if (= :annotation (:tool state))
                (place-annotation (assoc state :message nil) point modifiers)
                (begin-gesture state point modifiers))))))

(defn movement [start end modifiers]
  (let [[dx dy :as delta] (v/displacement start end)]
    (if (:shift modifiers) (if (> (abs dx) (abs dy)) [dx 0] [0 dy]) delta)))

(defn- pivot-motion [{:keys [pivot length position limits]} delta]
  (let [direction (v/displacement pivot (v/translate position delta))]
    (if (< (v/len-squared direction) 1e-16) {:delta [0 0]}
      (let [axis (v/displacement pivot position)
            requested (v/signed-angle (- (v/angle direction) (v/angle axis)))
            angle (arrange/branch-rotation-angle requested limits)
            limited? (> (abs (v/signed-angle (- requested angle))) 1e-6)
            offset (if limited? (v/rotate-degrees axis angle) (v/normalize direction length))
            end (v/translate pivot offset)]
        {:delta (if (< (v/distance-squared position end) 1e-16) [0 0] (v/displacement position end))
         :limited? limited?}))))

(defn- prepare-join [base joined]
  (let [{:keys [document spacing arrow-artwork]} (prepare-edit base (:document joined))]
    (mechanism-arrows/check-arrow-clearance base document)
    (assoc joined :document document :reaction-spacing-message spacing :arrow-artwork arrow-artwork)))

(defn- join-failure [target error]
  (let [{:keys [feature ring-collision]} (ex-data error)]
    (cond-> (assoc target :error (.-message error))
      ring-collision (assoc :ring-collision ring-collision)
      (= :mechanism-clearance feature) (assoc :mechanism-error error))))

(defn- join-dragged-fragment [document source target]
  (try
    (when-let [{joined :document :keys [vertex]} (templates/fit-atom-join document source target)]
      (prepare-join document {:target target :vertex vertex :document joined
                              :selection (m/molecular-items joined (m/component joined vertex))}))
    (catch :default error (join-failure {:target target} error))))

(defn- terminal-join-reachable? [{:keys [pivot length position] :as terminal} destination]
  (or (nil? terminal)
      (and (<= (abs (- (v/distance pivot destination) length)) 0.01)
           (not (:limited? (pivot-motion terminal (v/displacement position destination)))))))

(defn- join-hits [document moving point radius]
  (let [labels (sort (remove (comp moving second) (atom-label-hits document point)))
        glyph (atom-glyph-hit document point labels)
        centres (map second (sort (atom-centre-hits document point radius true)))]
    (if glyph (cons glyph (remove #{glyph} centres)) centres)))

(defn preview-join [document selection anchor delta zoom fixed-axis previous terminal & [pointer]]
  (when (and anchor (> (* zoom (v/len delta)) 3))
    (let [moving (m/selection-nodes document selection)
          proposed (v/translate (get-in document [:nodes anchor :pos]) delta)
          component (delay (m/component document anchor))
          fit? (delay (and (templates/fitted-join-anchor? document anchor)
                           (or terminal (= @component moving))
                           (joinable-attachments? document selection @component)))
          candidate-at (fn [point]
                         (first (for [id (join-hits document moving point (/ 8 zoom))
                                      :when (not (moving id))
                                      :let [pos (get-in document [:nodes id :pos])]
                                      :when (and (or (nil? fixed-axis)
                                                     (<= (abs (- (nth proposed fixed-axis) (nth pos fixed-axis))) 1e-8))
                                                 (not (covering-object document point [:nodes id]))
                                                 (not (covering-object document pos [:nodes id])))
                                      :let [reachable? (terminal-join-reachable? terminal pos)
                                            fit-kind (when (and @fit? (not (@component id)))
                                                       (let [kind (templates/fitted-join-kind document anchor id)]
                                                         ;; A loose label in reach needs only a local pivot.
                                                         (when-not (and (= kind :isolated)
                                                                        (or reachable? (:limits terminal)))
                                                           kind)))]
                                      :when (or reachable? fit-kind)]
                                  [id reachable? fit-kind])))
          ;; The printed part being held leads when it reaches another atom.
          [target reachable? fit-kind] (some candidate-at (distinct (if pointer [pointer proposed] [proposed])))]
      (when target
        (if (= target (:target previous)) previous
          (or (when fit-kind (join-dragged-fragment document anchor target))
              (when reachable?
                (try
                  (let [{joined :document :keys [vertex]} (construction/drop-atom document anchor target selection)]
                    (prepare-join document {:target target :vertex vertex :document joined
                                            :selection (m/molecular-items joined (m/component joined vertex))}))
                  (catch :default error
                    (join-failure {:target target} error))))))))))

(defn- preview-ring-join [base {:keys [stationary midpoint] :as ring} start delta zoom previous]
  (when (> (* zoom (v/len delta)) 3)
    (let [point (v/translate start delta)
          edge-centre (v/translate midpoint delta)
          eligible? (fn [id ink]
                      (and (exposed-bond-contact? base point id ink)
                           (apply m/ring-path stationary (m/ends (get-in stationary [:bonds id])))))
          edge-at (fn [at] (second (selection/bond-hit stationary at (/ 7 zoom) eligible?)))]
      ;; Let the point held by the pointer lead, while keeping centre-to-centre snapping.
      (when-let [target (some edge-at (distinct [point edge-centre]))]
        (if (= [:bonds target] [(:kind previous) (:target previous)]) previous
          (try
            (prepare-join base (templates/fuse-moving-ring base ring target {:fit? true}))
            (catch :default error (join-failure {:kind :bonds :target target} error))))))))

(defn- free-atom-placement [base proposal {:keys [molecule-overlap artwork-overlap] :as contacts} atom zoom]
  (let [at (get-in proposal [:nodes atom :pos])
        target (when (and molecule-overlap (not artwork-overlap))
                 (visible-atom-at base at (/ 8 zoom) :centre))
        separate? (when target
                    (some #(and (not (contains? % atom)) (contains? % target))
                          (:molecules molecule-overlap)))]
    ;; Alt lets an atom stay separate at a join target. Other overlaps still
    ;; require the same override as an ordinary drag.
    (cond-> (assoc contacts :atom-id atom)
      separate? (dissoc :overlap-error))))

(defn preview-translation [state {:keys [base start target selection alignment join-anchor label-grab? join-preview atom-drag bond-only?
                                        duplicate moving-ring condition-drag plus-drag ring-interior?]} delta modifiers]
  (let [free? (:alt modifiers)
        copy (when (and free? duplicate (not= [0 0] delta)) @duplicate)
        working (:document copy base)
        whole (when (and (not free?) (:molecule atom-drag)) atom-drag)
        terminal (when (and (:pivot atom-drag) (not free?)) atom-drag)
        moving (or (:selection copy) (:molecule whole) selection)
        alignment (or (:alignment copy) (:alignment whole) alignment)
        fixed-axis (when (:shift modifiers) (if (zero? (first delta)) 0 1))
        axes (if (some? fixed-axis) [(- 1 fixed-axis)] [0 1])
        zoom (get-in state [:view :zoom])
        translation-options {:snap-reaction-angle? (not (or free? (:align modifiers)))
                             :allow-overlap? (:align modifiers)}
        guided (when (and (:align modifiers) (not terminal) (not= [0 0] delta))
                 (arrange/guided-translation working moving @alignment delta axes (/ 7 zoom) translation-options))
        pivot (when terminal (pivot-motion terminal delta))
        ring (when (and moving-ring (not (or (:align modifiers) free? (:shift modifiers)))) @moving-ring)
        join (when-not (or (:align modifiers) free?)
               (if ring (preview-ring-join base ring start delta zoom join-preview)
                 (preview-join working moving join-anchor delta zoom fixed-axis join-preview terminal
                               (when label-grab? (v/translate start delta)))))
        condition-drag (if free? (:condition-drag copy) condition-drag)
        drop? (and (or condition-drag (and plus-drag (not free?)))
                   (not (or (:align modifiers) (:shift modifiers))) (> (* zoom (v/len delta)) 3))
        drop (when (and drop? condition-drag (not (:target join)))
               (reaction-geometry/condition-drop working condition-drag delta
                                                 (v/translate start delta) (pointer-radius (:view state))))
        separator (when (and drop? plus-drag (not free?))
                    (separator-drop base plus-drag delta (v/translate start delta)))
        motion (when-not (:error join)
                 (or drop separator join guided
                     (arrange/translation working moving (or (:delta pivot) delta) translation-options)))
        hidden-bond-error (:hidden-bond-error motion)
        covered-labels (:nodes (ex-data hidden-bond-error))
        placement (when (and (not (or drop separator join terminal hidden-bond-error))
                             (> (* zoom (v/len delta)) 3))
                    (let [options (cond-> translation-options copy (assoc :copied-items (:selection copy)))
                          layout (arrange/translation-placement working motion options)]
                      (when-let [contacts (not-empty (select-keys layout [:molecule-overlap :artwork-overlap :overlap-error]))]
                        (if (and free? atom-drag)
                          (free-atom-placement working (:document layout) contacts (second target) zoom)
                          contacts))))
        spacing (or (:reaction-spacing-message join) (reaction-spacing-message motion))
        mechanism-issue (or (:mechanism-error join) (:mechanism-error motion))
        mechanism-error (some-> mechanism-issue .-message)
        arrow-obstacles (:obstacles (ex-data mechanism-issue))
        obstacles (when (and terminal (not (or (:align modifiers) (:target join) mechanism-error hidden-bond-error))
                             (not= [0 0] (:delta pivot)))
                    (let [clearance @(:clearance terminal)]
                      (clearance (:document motion))))
        clearance-error (or mechanism-error (:error separator)
                            (when hidden-bond-error (str (.-message hidden-bond-error) " · ⌘/Ctrl allows overlap"))
                            (branch-clearance-note "Bond" obstacles))
        obstacles (cond-> obstacles (seq covered-labels) (update :nodes (fnil into #{}) covered-labels))]
    (update state :gesture assoc :branch-preview nil :on-pivot? false :guides (:guides guided) :spacing (:spacing guided)
            :join-preview join :placement placement
            :condition-drop (when drop (dissoc drop :document))
            :plus-drop (:link separator) :plus-obstacles (or (:obstacles separator) (:separator-artwork motion))
            :reaction-arrow-obstacles (:arrow-artwork motion)
            :blocked-arrows (:blocked-arrows motion)
            :selection-preview (when-not clearance-error (or (:selection join) (:selection copy) (:molecule whole)))
            :reaction-spacing-message spacing :clearance-error clearance-error :atom-pivot-obstacles obstacles
            :curve-obstacles arrow-obstacles
            :drag-hint (or (when-let [error (:error separator)] (str error " · Shift moves just the sign"))
                           (when arrow-obstacles (str mechanism-error " · ⌘/Ctrl allows overlap"))
                           clearance-error
                           (when-let [error (:overlap-error placement)]
                             (str (.-message error) " · ⌘/Ctrl allows overlap"))
                           (when spacing
                             (if (:angle-snap? motion) (str spacing " · ⌘/Ctrl frees the arrow angle") spacing))
                           (cond (and copy drop) (str "Release to copy "
                                                       (cond (:multiple? drop) "conditions " (:reagent? drop) "reagent "
                                                             :else "condition ")
                                                       (name (:role drop)) " the highlighted arrow · Shift bypasses")
                                 copy "Duplicating artwork · Release Alt to move the original"
                                 (:spacing guided) "Equal gaps · Release ⌘/Ctrl for free placement"
                                 (and free? atom-drag) "Moving atom freely"
                                 (:limited? pivot) "Rotation limited by stereochemistry · Alt to reshape"
                                 terminal "Bond length locked · Alt to resize"
                                 drop (str "Release to " (cond (:multiple? drop) "place conditions "
                                                              (:reagent? drop) "place reagent "
                                                              (:link? drop) "link caption " :else "move condition ")
                                           (name (:role drop)) " the highlighted arrow")
                                 (:angle-snap? motion) "Reaction arrows snap to 15° · ⌘/Ctrl frees the angle"
                                 bond-only? "Moving both bond ends · Alt to duplicate"
                                 whole "Moving the molecule · Alt to reshape one atom"
                                 ring-interior? (if (= ring-interior? :selection)
                                                  "Moving selection · Alt to duplicate"
                                                  "Moving the molecule · Alt to duplicate")
                                 ring "Drag this edge onto another ring to fuse · Alt duplicates"
                                 separator (if (get-in separator [:link :transferred?])
                                             "Release to transfer the plus sign · Shift keeps its current step"
                                             "Release to link the plus sign · Shift bypasses linking")
                                 plus-drag (if (:linked? plus-drag)
                                             "Drag into another reaction gap to transfer the plus sign"
                                             "Drag between molecules to link the plus sign · Alt duplicates")
                                 condition-drag
                                 (cond (< 1 (count (get-in condition-drag [:source :entries])))
                                       "Drag near a reaction arrow to place the conditions · Alt copies · Shift bypasses"
                                       (get-in condition-drag [:source :entry :atoms])
                                       "Drag near a reaction arrow to place the reagent · Shift bypasses"
                                       (get-in condition-drag [:source :path])
                                       "Drag near a reaction arrow to move the condition · Alt duplicates"
                                       :else "Drag near a reaction arrow to link the caption · Shift bypasses")
                                 duplicate "Moving artwork · Alt to duplicate"))
            :preview (when-not (or clearance-error (:ring-collision join)) (:document motion)))))

(defn- preview-branch-drag [state {:keys [base start view branch-side branch-preview]} point {:keys [shift align]}]
  (let [pivot (get-in base [:nodes (:fixed branch-side) :pos])
        angle (arrange/pointer-rotation pivot start point (/ 4 (:zoom view)))
        draft (or branch-preview {:side branch-side :angle 0 :preview base})
        {:keys [preview limited? reaction-spacing-message obstacles] :as motion}
        (when (some? angle)
          (branch-motion base draft (if shift (* 30 (js/Math.round (/ angle 30))) angle) align))
        clearance-note (branch-clearance-note "Branch" obstacles)]
    (update state :gesture assoc :on-pivot? (nil? angle) :placement nil
            :guides nil :spacing nil :join-preview nil :selection-preview nil :plus-obstacles nil
            :blocked-arrows nil :reaction-arrow-obstacles nil
            :preview preview :clearance-error clearance-note
            :branch-preview (or motion {:side branch-side :angle 0 :preview base})
            :reaction-spacing-message reaction-spacing-message
            :drag-hint (or (when (nil? angle) "Move away from the pivot to rotate") clearance-note reaction-spacing-message
                           (if limited? "Rotation limited by stereochemistry"
                             "Rotating branch · Shift snaps · Alt duplicates")))))

(defn join-status [state]
  (when-let [{:keys [error kind rephased? fit-scale vertex]} (get-in state [:gesture :join-preview])]
    (cond
      error (str "Join blocked · " error (when (= :bonds kind) " · Shift moves without fusing"))
      (= :bonds kind) (str "Release to fuse rings"
                          (when fit-scale (str " · Scale moving ring to " (js/Number (.toFixed (* 100 fit-scale) 2)) "%"))
                          (when rephased? " · Alternating bonds adjust")
                          " · Esc cancels")
      :else (let [element (when vertex (get-in (document state) [:nodes vertex :elem] :C))]
              (if (and element (not= :C element))
                (str "Release to join at " (name element) " · Alt for free placement")
                "Release to join atoms · Alt for free placement")))))

(defn- snapped-end [document start atom point order free?]
  (if free? point
    (let [[peer & others] (when atom (seq (m/neighbours document atom)))
          angle-of (fn [[x y]] (js/Math.atan2 y x))
          ;; A single incident bond sets the angle grid for its continuation.
          terminal? (and peer (empty? others))
          phase (if terminal?
                  (angle-of (v/displacement start (get-in document [:nodes peer :pos]))) 0)
          step (/ js/Math.PI 6)
          aim (angle-of (v/displacement start point))
          straight (+ phase js/Math.PI)
          ;; Give a linear centre a wider snap while the drag points along its continuation.
          linear-snap? (and terminal?
                            (m/linear-continuation? (:order (first (m/incident-bonds document atom)) 1) order)
                            (> (js/Math.cos (- aim straight)) (js/Math.cos (/ js/Math.PI 4))))
          angle (if linear-snap? straight (+ phase (* step (js/Math.round (/ (- aim phase) step)))))
          length (get-in document [:style :bond-length])]
      (v/translate start [(* length (js/Math.cos angle)) (* length (js/Math.sin angle))]))))

(defn space-around-atom [document id]
  (reduce drawing/space-abbreviation document (cons id (sort (m/neighbours document id)))))

(defn reflow-atom-label [document id properties]
  (if (some #(contains? properties %) (into atoms/chemical-keys [:label :mol-alias]))
    (let [around (space-around-atom document id)
          fitted (drawing/space-terminal-label around id)]
      (when (and (not (identical? around fitted)) (> (m/bond-order around id) 1))
        (let [obstacles (arrange/expansion-obstacles around fitted)]
          (when-let [message (arrange/branch-obstruction-message "Extending the attachment bond" obstacles)]
            (throw (ex-info message {:feature :terminal-label-spacing :obstacles obstacles})))))
      fitted)
    document))

(defn- check-abbreviation-clearance [document id]
  (when (get-in document [:nodes id :abbreviation :ports])
    (doseq [[bond-id bond] (abbreviations/external-bonds document id)]
      (let [[from to] (::drawing/axis (meta (drawing/bond document bond-id)))]
        (when (< (v/distance from to) (* 2 (:line-width (drawing/style document bond))))
          (throw (ex-info "Shorten the label or make room for its attachment bonds" {:bond bond-id}))))))
  document)

(defn- apply-label-to-atom [document id node properties]
  (let [before (get-in document [:nodes id])
        degree (count (m/incident-bonds document id))
        linker (when (and (contains? properties :label) (not (:abbreviation before))
                          (not (:abbreviation node)) (<= 2 degree))
                 (let [formula (atoms/linker-formula (:label node))]
                   (when (or (not (:oxos formula)) (= 2 degree)) formula)))
        updated (if linker (construction/typed-linker document id node linker) (m/edit-atom document id node))]
    (when (and (:abbreviation node) (not linker)
               (not= (select-keys before (conj atoms/chemical-keys :abbreviation))
                     (select-keys node (conj atoms/chemical-keys :abbreviation))))
      (abbreviations/placement updated id))
    (if linker
      (check-abbreviation-clearance updated id)
      (reflow-atom-label updated id properties))))

(defn- check-atom-label-clearance [before after ids]
  (when-let [bond-id (newly-hidden-label-bond before after ids)]
    ;; If an arrow points at the lost stroke, report its attachment first.
    (reflow-annotations before after {:require-bond-clearance? true})
    (throw (ex-info "The label would hide a bond. Use a smaller or shorter label, or move the atoms apart."
                    {:feature :hidden-bond-labels :bond bond-id})))
  after)

(defn edit-atom-label [document id node properties]
  (check-atom-label-clearance document (apply-label-to-atom document id node properties) #{id}))

(def ^:private atom-formula-properties #{:charge :radical :hydrogen-count})

(def atom-label-properties
  (into #{:elem :isotope :style :label-face :label-alignment} atom-formula-properties))

(defn- elemental-label? [node]
  (and node (atoms/element-set (:elem node :C)) (atoms/simple-label? node)
       (not-any? node [:abbreviation :mol-alias :attachment-point])))

(defn- isotope-element [document ids]
  (let [nodes (map (:nodes document) ids)
        element (:elem (first nodes) :C)]
    (when (every? #(and (= element (:elem % :C)) (elemental-label? %)) nodes)
      element)))

(defn edit-atom-labels [document ids {:keys [elem] :as properties}]
  (when-not (and (seq ids) (every? (:nodes document) ids)
                 (every? atom-label-properties (keys properties))
                 (or (not (contains? properties :elem)) (atoms/element-set elem)))
    (throw (ex-info "Select atoms and provide label properties" {})))
  (when (and (contains? properties :isotope) (not (or elem (isotope-element document ids))))
    (throw (ex-info "Select atoms of one element to set their isotope mass together" {})))
  (when (and (some #(contains? properties %) atom-formula-properties)
             (not (or elem (every? elemental-label? (map (:nodes document) ids)))))
    (throw (ex-info "Choose ordinary atoms or a replacement element to edit these properties together" {})))
  (let [label-properties (dissoc properties :elem)
        updated (reduce (fn [result id]
                          (let [before (get-in result [:nodes id])
                                replacement (if elem (atoms/choose-element before elem) before)
                                node (atoms/update-atom result id replacement label-properties)
                                edits (if (= before replacement) label-properties properties)]
                            (if (= node before) result
                              (apply-label-to-atom result id node edits))))
                        document (sort ids))]
    (check-atom-label-clearance document updated (set ids))))

(defn- replace-formula-linker [document id current properties]
  (let [{:keys [label] :as formula} (some-> (:label properties) str/trim atoms/linker-formula)
        typography (select-keys properties [:style :label-face])
        font (get-in document [:style :font])]
    (when-not formula
      (throw (ex-info "Enter a linker formula such as (CH2)4 or CONH" {:atom id})))
    (check-abbreviation-clearance
     (if (= (abbreviations/linker-signature formula) (abbreviations/linker-signature current))
       (update-in document [:nodes id]
                  #(atoms/update-node (abbreviations/rename-fragment % label) typography font))
       (let [shell (get-in document [:nodes id])
             node (-> (atoms/update-node shell (assoc typography :label label) font)
                      (dissoc :label-pos :label-box))
             base (update-in document [:nodes id] dissoc :abbreviation :abbreviation-axis)]
         (construction/typed-linker base id node formula)))
     id)))

(defn replace-group [document id properties]
  (if-let [current (abbreviations/formula-linker document id)]
    (replace-formula-linker document id current properties)
    (do
      (when-not (abbreviations/replaceable? document id)
        (throw (ex-info "Choose a linker formula or an abbreviation with a single attachment" {:atom id})))
      (let [node (atoms/replace-abbreviation (get-in document [:nodes id]) properties (get-in document [:style :font]))]
        (edit-atom-label document id node properties)))))

(defn add-bond-to [document a b properties]
  (if (<= (v/distance (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos])) 1e-8)
    (throw (ex-info "Move overlapping atoms apart before connecting them" {}))
    (let [candidate (drawing/reflow-imported-labels document (construction/draw-bond document a b properties) [a b])
          id (construction/edge-id candidate a b)]
      (when-let [ends (construction/unpainted-bond-ends candidate id)]
        (throw (ex-info "Move the atoms apart to make the bond visible"
                        {:bond-collision {:unpainted-ends ends :obstacles {:nodes ends} :document document}})))
      candidate)))

(defn brush-reversal [document [kind id] display]
  (when (= :bonds kind)
    (when-let [opposite (opposite-bond-brush display)]
      (let [current (get-in document [:bonds id :display])]
        (when (#{display opposite} current) (opposite-bond-brush current))))))

(defn- snapped-join-atom [document point end {:keys [zoom]}]
  (let [radius (min (/ 4 zoom) (* 0.15 (get-in document [:style :bond-length])))]
    (when-let [id (visible-atom-at document end radius :centre)]
      (when-not (covering-object document point [:nodes id]) id))))

(defn- paint-bond [document id properties]
  (let [old (merge {:order 1 :display :solid} (get-in document [:bonds id]))]
    (if (and (not (:query-order old)) (= properties (select-keys old (keys properties)))) document
      (construction/change-bond document id properties))))

(defn- pointed-bond-properties [document id point {:keys [display] :as properties} & [swept?]]
  (if-not (directional-brush? display)
    properties
    (let [bond (get-in document [:bonds id])
          [a b] (m/ends bond)
          start (get-in document [:nodes a :pos])
          end (get-in document [:nodes b :pos])
          wedge (m/wedged-atom bond)
          at-end? (if (and (m/opposite-wedge-end display) wedge)
                    (= wedge b)
                    ;; A near-centre click has no clear aim. Keep the default
                    ;; orientation within 4% of the bond midpoint.
                    (> (- (v/distance-squared point start) (v/distance-squared point end))
                       (* 0.08 (v/distance-squared start end))))]
      (if-let [reversed (brush-reversal document [:bonds id] display)]
        (assoc properties :display (if swept? (:display bond) reversed))
        (cond-> properties
          at-end? (assoc :display (opposite-bond-brush display)))))))

(defn- check-bond-clearance [source candidate ids]
  (let [obstacles (reduce #(merge-with set/union %1 (construction/bond-obstacles source candidate %2)) {} ids)]
    (when-let [obstruction (arrange/branch-obstruction obstacles)]
      (throw (ex-info (str (if (next ids) "Branches" "Bond") " would cross " obstruction)
                      {:bond-collision {:strokes (mapv #(drawing/bond candidate %) ids)
                                        :obstacles obstacles :document source}})))))

(defn- construction-layout [base document check-bonds]
  (let [drafted (mechanism-arrows/reflow-edited-ink base document)
        {:keys [document] :as reflow} (reaction-geometry/reflow-edited-participants base drafted)]
    (when (seq check-bonds)
      ;; Use the placed artwork when reaction layout moves a caption or reagent.
      (let [source (if (and (identical? (:nodes drafted) (:nodes document))
                            (identical? (:objects base) (:objects document))
                            (identical? (:groups base) (:groups document)))
                     base document)]
        (check-bond-clearance source document check-bonds)))
    reflow))

(defn build-branches [base atom {:keys [allow-overlap? colour]}]
  (let [{:keys [document bonds] :as result} (construction/sprout-branches base atom)
        document (colour-new-items {:drawing-colour colour} base document)]
    (assoc result :document (:document (construction-layout base document (when-not allow-overlap? bonds))))))

(defn- sprout-candidate [document atom properties allow-overlap?]
  (let [candidate (construction/sprout-bond document atom properties {:allow-overlap? allow-overlap?})
        id (construction/edge-id candidate atom (m/next-id document))]
    {:document candidate :bond id :check-bonds (when (and id (not allow-overlap?)) [id])}))

(defn- sprout-preview [state base atom properties allow-overlap?]
  (let [{:keys [document bond check-bonds]} (sprout-candidate base atom properties allow-overlap?)]
    {:bond bond :document (:document (construction-layout base (colour-new-items state base document) check-bonds))}))

(defn- new-bond-aim [{:keys [base start target view bond-properties bond-grip-offset dragged?]} point free?]
  (let [atom (when (= :nodes (first target)) (second target))
        origin (get-in base [:nodes atom :pos] start)
        near? #(<= (* (v/distance % point) (:zoom view)) 3)
        click? (near? start)]
    (cond
      (and dragged? (or click? (near? origin))) [:origin]
      click? [:sprout]
      :else
      (let [pointed (visible-atom-at base point (pointer-radius view) nil)
            ;; Draw from the atom centre along the label drag. A direct join
            ;; still uses the pointer and lands precisely on its target atom.
            aim (if bond-grip-offset (v/translate point bond-grip-offset) point)
            end (snapped-end base origin atom aim (:order bond-properties 1) free?)
            join (or (when (not= atom pointed) pointed)
                     (when-not free? (snapped-join-atom base point end view)))]
        (if join
          (if-let [existing (when atom (construction/edge-id base atom join))]
            [:existing existing]
            [:join join])
          [:extend end])))))

(defn- new-bond-preview [{:keys [base start target bond-properties]} [kind end] free?]
  (case kind
    :origin {:document base :bond-target {:kind :origin}}
    :existing {:document base :bond-target {:kind :existing :bond end}}
    (let [[document atom] (if (= :nodes (first target)) [base (second target)] (m/add-atom base start))]
      (if (= :sprout kind)
        (sprout-candidate document atom bond-properties free?)
        (let [join (when (= :join kind) end)
              candidate (if join (add-bond-to document atom join bond-properties)
                            (construction/extend-bond document atom end bond-properties (not free?)))]
          (cond-> {:document candidate}
            join (assoc :connect-to join)
            (not free?) (assoc :check-bonds
                               (when-let [id (construction/edge-id candidate atom (or join (m/next-id document)))]
                                 [id]))))))))

(defn- painted-bond-preview [{:keys [base start target bond-properties painted-bonds swept?]} click?]
  (let [contacts (cond swept? painted-bonds click? {(second target) start})
        painted (reduce (fn [document [id point]]
                          (paint-bond document id (pointed-bond-properties base id point bond-properties swept?)))
                        base (sort-by key contacts))]
    {:document (check-bond-edits base painted (keys contacts) bond-edit-clearance-message)}))

(defonce ^:private construction-hover-previews (js/WeakMap.))

(defn- cached-construction-preview [document key draw!]
  (let [[previous preview] (.get construction-hover-previews document)]
    (if (= key previous) preview
      (let [preview (try (draw!) (catch :default error (construction-error error)))]
        (.set construction-hover-previews document [key preview])
        preview))))

(defn- changed-bond-preview [document id properties]
  (cached-construction-preview document [id properties]
    #(let [painted (check-bond-edits document (paint-bond document id properties) [id] bond-edit-clearance-message)]
       (when-not (identical? document painted)
         {:document (:document (prepare-edit document painted)) :bond id :existing? true}))))

(defn- free-bond-hover [state base point properties alt?]
  ;; A disconnected bond needs only the drawing's style. Check the existing
  ;; artwork without rebuilding the drawing or reflowing its reaction steps.
  (let [fragment (assoc m/blank :style (:style base) :last-id (dec (m/next-id base)))
        [start atom] (m/add-atom fragment point)
        {:keys [document bond check-bonds]} (sprout-candidate start atom properties alt?)
        document (colour-new-items state fragment document)]
    (when (seq check-bonds) (check-bond-clearance base document check-bonds))
    {:document document :bond bond :free? true}))

(defn- bond-brush-hover [state base]
  (when (and (= :bond (:tool state)) (not= ::until-pointer-moves (:bond-preview-paused state)))
    (when-let [point (pointer-position state)]
      (let [[kind id :as target] (:hover state)
            alt? (get-in state [:pointer-modifiers :alt])
            {:keys [display] :as properties} (:bond-properties state {:order 1 :display :solid})]
        (case kind
          :nodes (cached-construction-preview base [:sprout id properties alt? (:drawing-colour state)]
                                              #(sprout-preview state base id properties alt?))
          :bonds (when-not (and (= target (:bond-preview-paused state)) (brush-reversal base target display))
                   (changed-bond-preview base id (pointed-bond-properties base id point properties)))
          (when-not (or (= ::free-bond (:bond-preview-paused state))
                        (some state [:space :touch :agent-edit]))
            (cached-construction-preview base [:free point properties alt? (:drawing-colour state) (raster-ink/revision)]
                                         #(free-bond-hover state base point properties alt?))))))))

(defn bond-hover-preview [state]
  (when-not (editing? state)
    (let [base (document state)]
      (try
        (if-let [{:keys [target add-branches? allow-overlap?]} (:item-menu state)]
          (when add-branches?
            (let [colour (:drawing-colour state)
                  atom (second target)]
              (cached-construction-preview base [:add-branches atom allow-overlap? colour]
                                           #(build-branches base atom {:allow-overlap? allow-overlap? :colour colour}))))
          (bond-brush-hover state base))
        (catch :default error (construction-error error))))))

(defn- construction-reaction-preview [document options]
  (when (and (some options [:atom :join :bond :attach-to])
             (some :follow-participants? (mapcat val (:schemes document))))
    (comp (partial reaction-geometry/follow-edited-participants document)
          (partial mechanism-arrows/reflow-edited-ink document))))

(defn build-chain [document options]
  (construction/chain document options (or (construction-reaction-preview document options) identity)))

(defn build-ring [document options]
  (construction/ring document options (construction-reaction-preview document options)))

(defn- chain-options [gesture point modifiers]
  (let [{:keys [base target start view]} gesture
        atom (when (= :nodes (first target)) (second target))
        origin (if atom (get-in base [:nodes atom :pos]) start)
        length (get-in base [:style :bond-length])
        pointed (visible-atom-at base point (pointer-radius view) :pick)
        pointed (when-not (= atom pointed) pointed)
        ;; A free drag from a written label follows the grip. An explicit
        ;; destination still supplies its own atom centre for the fit.
        toward (cond pointed (get-in base [:nodes pointed :pos])
                     atom (v/translate origin (v/displacement start point))
                     :else point)
        parameters (construction/drag-parameters origin toward length (:alt modifiers) false)
        parameters (if (and atom (seq (m/neighbours base atom)) (not pointed) (not (:alt modifiers)))
                     (construction/snap-chain-attachment base atom toward parameters)
                     (assoc parameters :flip? (construction/preferred-flip? base atom (:angle parameters))))
        {:keys [bonds angle flip?] :as aimed} (cond-> parameters (:shift modifiers) construction/flip-chain)
        endpoint (peek (construction/chain-points origin bonds length angle flip?))
        near (or pointed (when-not (:alt modifiers) (snapped-join-atom base point endpoint view)))
        join (when-not (= near atom) near)
        layout (if (:alt modifiers) aimed parameters)]
    (cond-> (assoc layout :at origin :atom atom :join join
                          :alternate? (:shift modifiers) :auto-flip? (not (:alt modifiers))
                          :free-angle? (:alt modifiers)
                          :allow-crossings? (:alt modifiers) :allow-overlap? (:alt modifiers))
      join (assoc :flip? nil))))

(defn- ring-atom-option [state document atom]
  (case (:ring-atom-mode state :auto)
    :share :atom
    :link :attach-to
    (if (construction/ring-bond-room? document atom 2) :atom :attach-to)))

(defn arm-ring [state size alternating?]
  (-> (activate-tool state :ring)
      (dissoc :ring-preview-paused?)
      (assoc :ring-size size :alternating alternating?)))

(defn- dragged-fusion-side [document bond start point zoom]
  (let [[a b] (mapv #(get-in document [:nodes % :pos]) (m/ends (get-in document [:bonds bond])))
        [dx dy] (v/displacement a b)
        normal (v/normalize [(- dy) dx] zoom)
        travel (v/inner-product normal (v/displacement start point))
        side (v/inner-product normal (v/displacement a point))]
    ;; Travel along the bond should not override the last intentional side.
    (when (and (> (abs travel) 3) (> (abs side) 3))
      (if (pos? side) :right :left))))

(defn ring-options [state {:keys [base target start ring-side]} point modifiers]
  (let [view (:view state)
        moved? (> (v/distance start point) (/ 3 (:zoom view)))
        drop-target (when (and moved? (not (or target (:alt modifiers))))
                      (ring-target base view point))
        [kind id] (or target drop-target)
        size (:ring-size state 6)
        options (cond-> {:size size :alternating? (or (:alternating state) (:shift modifiers))
                         :allow-crossings? (:alt modifiers) :allow-overlap? (:alt modifiers)}
                  drop-target (assoc :drop-target drop-target))
        angle (when (and moved? (not drop-target))
                ;; Written labels can extend well beyond the atom centre. Aim with
                ;; the movement of the grip while the geometry stays anchored.
                (let [angle (v/angle (v/displacement start point))]
                  (if (:alt modifiers) angle (* 30 (js/Math.round (/ angle 30))))))]
    (case kind
      :bonds (assoc options :bond id :side
                    (if drop-target
                      (construction/side-toward base id start)
                      (or (dragged-fusion-side base id start point (:zoom view)) ring-side)))
      :nodes (assoc options (ring-atom-option state base id) id :angle angle)
      (let [radius (construction/ring-radius size (get-in base [:style :bond-length]))]
        (assoc options :at (v/translate start (v/rotate-degrees [(- radius) 0] (or angle 0))) :angle angle)))))

(defn ring-preview [state]
  (when (and (= :ring (:tool state)) (not-any? state [:gesture :ring-preview-paused?]))
    (when-let [point (pointer-position state)]
      (let [base (document state)
            target (ring-target state point)
            options (ring-options state {:base base :target target :start point}
                                  point (:pointer-modifiers state))
            key [:ring options (boolean (:hover state)) (:drawing-colour state) (raster-ink/revision)]]
        (cached-construction-preview base key
          #(let [preview (construction-reaction-preview base options)
                result (if (:alternating? options) (construction/ring base options preview)
                           (construction/ring-layout base options preview))
                clearance (:clearance-document result)
                layout (cond-> (assoc (select-keys result [:points :link :replaced-hydrogens]) :target target)
                         (< 1 (count (:seams result))) (assoc :new-edges (construction/new-ring-edges result)
                                                             :seam-count (count (:seams result)))
                         clearance (assoc :document clearance))]
            (cond
              (and (:hover state) (or (seq (:replaced-hydrogens result)) (seq (:inferred-charges result))))
              (let [{:keys [document bonds attachment]}
                    (if (:document result) result (construction/ring base options preview))
                    placed (if clearance (preview document) document)]
                (assoc layout :document (colour-new-items state base placed) :attachment attachment
                       :preview-bonds (remove (:bonds base) (cond-> bonds attachment (conj attachment)))))

              (:alternating? options)
              (merge layout (construction/ring-interior-ink base result))

              :else layout)))))))

(def default-curve-bend 20)

(defn curve-bend [state]
  (:curve-bend state default-curve-bend))

(defn- curve-contact [document point zoom type]
  (or (mechanism-arrows/mark-at document point zoom (= :fishhook type))
      (let [{[kind :as item] :item :keys [ink-point]} (curve-pick document point zoom)]
        (case kind
          :nodes (mechanism-arrows/atom-contact document item)
          :bonds (mechanism-arrows/pointed-bond-contact document item point ink-point)
          nil))))

(defn curve-contact-point [contact]
  (or (:visible-point contact) (:point contact)))

(defn- curve-reaction-participant [document point zoom type]
  (when-let [ring (reaction-ring-target document point)]
    ;; Atom, bond and electron contacts are reserved for mechanism arrows.
    (when-not (curve-contact document point zoom type)
      (reaction-geometry/participant document ring))))

(defn- snap-curve-ends? [state {:keys [shift align]}]
  (and (mechanism-arrow-tool? state) (not (or shift align))))

(defn curve-start-contact [state]
  (when (and (not (or (:gesture state) (pending-arrow state))) (snap-curve-ends? state (:pointer-modifiers state)))
    (let [doc (document state)]
      (when-let [point (pointer-position state)]
        (when-not (or (arrow-item? doc (:hover state)) (handle-at state point))
          (curve-contact doc point (get-in state [:view :zoom]) (:arrow-style state)))))))

(defn- shape-curve [{:keys [from to arrow-type] :as arrow} bend bezier?]
  (let [midpoint (curves/interpolate from to 0.5)
        offset (v/scale (arrows/normal (v/displacement from to)) (/ bend 100))]
    (if bezier?
      (arrows/editable-bezier (assoc arrow :control (v/translate midpoint (v/scale offset 2)))
                               (#{:normal :fishhook :both} arrow-type))
      (arrows/set-handle arrow :bend (v/translate midpoint offset)))))

(defn arrow-draft [type from to]
  (arrows/with-type {:kind :arrow :from from :to to} type))

(defn arrow-sample [type shape head]
  (let [arrow (cond-> (arrow-draft type [3 7] [49 7]) head (assoc :head head))]
    (if shape (shape-curve arrow 20 (= :bezier shape)) arrow)))

(def ^:private crowded-curve "Leave more space between the arrow ends")

(defn- fit-snapped-curve [document arrow {:keys [from to] :as contacts} bend bezier?]
  (let [source (:point from (:from arrow))
        target (:point to (:to arrow))]
    (when (> (v/distance-squared source target) 1e-8)
      (let [style (drawing/style document arrow)
            shape #(shape-curve (assoc arrow :from %1 :to %2) bend bezier?)
            path (arrows/path (shape source target))
            start (if from (mechanism-arrows/clear-end document from (mechanism-arrows/inward-tangent path :from) style) source)
            end (if to (mechanism-arrows/clear-end document to (mechanism-arrows/inward-tangent path :to) style) target)]
        (when (mechanism-arrows/clear-span? source target start end (:line-width style))
          (let [anchors (into {} (keep (fn [[end contact]] (when contact [end (:anchor contact)]))) contacts)]
            (mechanism-arrows/fit-contact-heads document (m/with-arrow-anchors (shape start end) anchors) contacts)))))))

(defn- alternative-bends [bend]
  (let [magnitude (abs bend)
        side (if (neg? bend) -1 1)
        nearby (filter #(<= 0 % 60) (map #(+ magnitude %) [-8 8 -16 16 -24 24]))]
    (remove #{bend}
            (distinct (cons (- bend)
                       (for [amount (concat nearby [50 60])
                             direction [side (- side)]]
                         (* amount direction)))))))

(defn- snap-curve [document {:keys [from to] :as arrow} zoom bend bezier? source-contact]
  (let [tail (or source-contact (curve-contact document from zoom (:arrow-type arrow)))
        head (curve-contact document to zoom (:arrow-type arrow))]
    (cond
      (and (get-in source-contact [:anchor :pair-id])
           (= (:anchor source-contact) (:anchor head))) {:returning? true}
      (or tail head)
      (let [contacts (into [] (keep curve-contact-point) [tail head])
            document (mechanism-arrows/remember-electron-sites document {:anchors {:from (:anchor tail) :to (:anchor head)}})
            fit #(fit-snapped-curve document arrow {:from tail :to head} % bezier?)
            preferred (fit bend)]
        (assoc
         (if-not preferred
           {:error crowded-curve}
           (if-let [obstacles (not-empty (mechanism-arrows/obstructions document preferred))]
             (let [clear (some (fn [amount]
                                 (when-let [candidate (fit amount)]
                                   (when (empty? (mechanism-arrows/obstructions document candidate))
                                     candidate)))
                               (alternative-bends bend))
                   description (mechanism-arrows/obstruction-description obstacles)]
               (if clear
                 {:arrow clear :rerouted-around description}
                 {:error (str "Arrow would cross " description) :obstacles obstacles}))
             {:arrow preferred}))
         :contacts contacts :document document)))))

(defn- bend-attached-arc [document {:keys [from to anchors] :as arrow} rise requested style]
  (let [tail (mechanism-arrows/attached-contact document from (:from anchors))
        head (mechanism-arrows/attached-contact document to (:to anchors))
        source (:point tail from)
        target (:point head to)
        axis (v/normalize (v/displacement source target) 1)
        across (arrows/normal axis)
        midpoint (curves/interpolate from to 0.5)
        side (if (< (abs rise) 1e-8) (v/inner-product (v/displacement source midpoint) across) rise)
        crossed? (neg? (* side requested))
        opposite (fn [contact endpoint]
                   (if (and contact crossed?)
                     (let [offset (v/displacement (:point contact) endpoint)
                           reflected (v/displacement (v/scale across (* 2 (v/inner-product offset across))) offset)]
                       (mechanism-arrows/clear-end document contact reflected style))
                     endpoint))
        start (opposite tail from)
        end (opposite head to)]
    (when (and (or tail head) (mechanism-arrows/clear-span? source target start end (:line-width style)))
      (let [fitted (assoc arrow :from start :to end)
            bend #(arrows/set-handle fitted :bend (arrows/bend-point fitted %))]
        (if crossed?
          (let [aim (arrows/bend-point arrow requested)
                axis (v/normalize (arrows/normal (v/displacement start end)) 1)
                rise (v/inner-product (v/displacement (curves/interpolate start end 0.5) aim) axis)
                pointed (bend rise)]
            ;; A short arc can need a deeper bend to wrap around its label.
            (if (mechanism-arrows/crosses-contact-label? document pointed [tail head])
              (bend requested)
              pointed))
          (bend requested))))))

(defn- click-arrow-end [document start]
  (let [{:keys [bond-length line-width]} (drawing/style document {})]
    ;; Match the vertical-sided benzene rings in Structures.cdx, including the stroke.
    (v/translate start [(* 1.2 (+ (* (js/Math.sqrt 3) bond-length) line-width)) 0])))

(defn- brush-arrow [state start end]
  (cond-> (with-drawing-colour state (arrow-draft (:arrow-style state :normal) start end))
    (:arrow-head state) (assoc :head (:arrow-head state))))

(defn- bezier-brush? [state modifiers]
  (or (:alt modifiers) (= :bezier (:curve-shape state))))

(defn- shape-arrow-brush [state arrow bezier?]
  (if (curved-arrow-tool? state)
    (shape-curve arrow (curve-bend state) bezier?)
    arrow))

(defn- straight-reaction-arrow? [state]
  (and (not (curved-arrow-tool? state))
       (reactions/participant-arrow-types (:arrow-style state :normal))))

(defn- free-arrow-placement [state document arrow {:keys [alt align]}]
  (let [obstacles (when (and (straight-reaction-arrow? state) (not (or alt align)))
                    (let [paint (drawing/arrow-paint-regions document arrow)]
                      (into #{} cat
                            [(map #(vector :objects %) (drawing/foreground-artwork-contact document paint))
                             (map #(vector :nodes %) (drawing/atom-label-contact document paint #{}))
                             (map #(vector :bonds %) (drawing/bond-ink-contact document paint #{}))])))]
    (cond-> {:arrow arrow}
      (seq obstacles) (assoc :obstacles obstacles
                             :error (str "The arrow would cross " (mechanism-arrows/obstruction-description obstacles)
                                         " · Alt or ⌘/Ctrl allows overlap")))))

(declare pending-arrow-preview)

(defn- arrow-click-source [state document point {:keys [alt align shift]}]
  (let [type (:arrow-style state :normal)
        curved? (curved-arrow-tool? state)
        zoom (get-in state [:view :zoom])]
    (when (and (reactions/participant-arrow-types type) (not (or alt (and curved? align))))
      (if (and curved? (not shift))
        (curve-reaction-participant document point zoom type)
        (picked-participant document point zoom)))))

(defn- reaction-pick-outline [document picked]
  (let [atoms (reactions/participant-for-pick document picked)]
    {:item atoms :box (or (get (reaction-geometry/participant-boxes document) atoms)
                         (drawing/bounds document atoms []))}))

(defn arrow-placement-preview [state]
  (or (get-in state [:gesture :blocked-arrow])
      (when (and (= :arrow (:tool state)) (not (editing? state))
                 (not-any? state [:touch :space :item-menu :agent-edit :arrow-preview-paused?]))
        (if (pending-arrow state)
          (pending-arrow-preview state)
          (when-let [start (pointer-position state)]
            (let [document (document state)
                  hovered (:hover state)]
              (when (and (not (handle-at state start)) (not (arrow-item? document hovered)))
                (let [modifiers (:pointer-modifiers state)
                      straight? (straight-reaction-arrow? state)
                      source (arrow-click-source state document start modifiers)]
                  (if source
                    {:reaction-source (reaction-pick-outline document source)}
                    (when (or (nil? hovered) straight?)
                      (let [arrow (shape-arrow-brush state (brush-arrow state start (click-arrow-end document start))
                                                     (bezier-brush? state modifiers))
                            placement (free-arrow-placement state document arrow modifiers)]
                        (when (or (nil? hovered) (:error placement)) placement))))))))))))

(defn- aim-arrow [origin point {:keys [alt align]}]
  (if (or alt align) point
    (v/translate origin (arrows/snap-direction (v/displacement origin point)))))

(defn- linked-participant-bounds [document link picked]
  (when (and link (not (:error link)) picked)
    (get (reaction-geometry/participant-boxes document) picked)))

(defn- preview-arrow-drag [state base start end modifiers view]
  (let [id (m/next-id base)
        {:keys [arrow-type] :as arrow} (brush-arrow state start end)
        dragging? (> (v/distance start end) (/ 3 (:zoom view)))
        drawn-end (if dragging? (aim-arrow start end modifiers)
                    (click-arrow-end base start))
        curved? (curved-arrow-tool? state)
        bend (curve-bend state)
        zoom (:zoom view)
        {:keys [dragged?] :as gesture} (:gesture state)
        pending (pending-arrow state)
        click-link? (:reaction-source pending)
        bezier? (or (= :bezier (:curve-shape state)) (and (not click-link?) (:alt modifiers)))
        {:keys [reaction-source reaction-context]} (or pending gesture)
        free? (or (:alt modifiers) (and curved? (:align modifiers)))
        linking? (and dragging? reaction-context (or click-link? (not free?)))
        picked-product (when linking?
                         (if (and curved? (not click-link?))
                           (curve-reaction-participant base end zoom arrow-type)
                           (picked-participant base end zoom)))
        mechanism-end? (and linking? (not click-link?) curved? (= :normal arrow-type) (nil? picked-product)
                             (curve-contact base end zoom arrow-type))
        link (when (and linking? (not mechanism-end?))
               (let [[source product] (cond
                                        click-link? [reaction-source picked-product]
                                        (or reaction-source picked-product)
                                        [(or reaction-source (inferred-participant base @reaction-context start end))
                                         (or picked-product (inferred-participant base @reaction-context end start))]
                                        :else (inferred-gap-pair base @reaction-context start end))
                     complete? (and source product)]
                 ;; A single assignment requires an explicit pick. Preserve the existing inference for a complete step.
                 (when (if click-link? complete?
                         (and (not= source product) (or complete? reaction-source picked-product)))
                   (let [span (cond-> arrow (and source (not product)) (assoc :to drawn-end))
                         shaped (shape-arrow-brush state span bezier?)]
                     (reaction-edit/preview-direct-link base @reaction-context id shaped
                                                      (reactions/participant-for-pick base source)
                                                      (reactions/participant-for-pick base product)
                                                      {:snap-angle? (not (:align modifiers))})))))
        snapped (when (and dragging? (not click-link?) (nil? link) (snap-curve-ends? state modifiers))
                  (snap-curve base arrow zoom bend bezier? (:contact pending)))
        error (:error snapped)
        cancelled? (or (:returning? snapped) (and (or dragged? pending) (not dragging?)))
        arrow (when-not (or cancelled? error (:error link))
                (or (:arrow link) (:arrow snapped)
                    (when-not click-link? (shape-arrow-brush state (assoc arrow :to drawn-end) bezier?))))
        placement (when (and arrow (nil? link) (nil? snapped)) (free-arrow-placement state base arrow modifiers))
        blocked (when (:error placement) placement)
        preview (cond
                  cancelled? nil
                  (or (nil? arrow) blocked) base
                  :else (assoc-in (or (:document snapped) base) [:objects id] arrow))]
    (update state :gesture assoc :preview preview :dragged? (or dragged? dragging?) :curve-contacts (:contacts snapped)
            :curve-error error :curve-obstacles (:obstacles snapped) :curve-rerouted-around (:rerouted-around snapped)
            :returning-to-source? (:returning? snapped)
            :participant-bounds (linked-participant-bounds base link picked-product)
            :reaction-link link :blocked-arrow blocked)))

(defn- preview-arrow-at [state base start point modifiers view]
  (let [pending (pending-arrow state)
        start (or (:point pending) start)
        end (if (and (:shift modifiers) (not (:reaction-source pending)))
              (v/translate start (movement start point modifiers)) point)]
    (preview-arrow-drag state base start end modifiers view)))

(defn- pending-arrow-preview [state]
  (let [base (document state)
        source (:reaction-source (pending-arrow state))
        outline (when source (reaction-pick-outline base source))]
    (if-let [end (when-not (:gesture state) (pointer-position state))]
      (let [{:keys [preview curve-contacts curve-error curve-obstacles curve-rerouted-around reaction-link returning-to-source?]}
            (:gesture (preview-arrow-at state base nil end (:pointer-modifiers state) (:view state)))]
        {:arrow (get-in preview [:objects (m/next-id base)])
         :contacts curve-contacts :error curve-error :obstacles curve-obstacles
         :rerouted-around curve-rerouted-around :reaction-link reaction-link :reaction-source outline
         :returning-to-source? returning-to-source?})
      (when outline {:reaction-source outline}))))

(defn- snap-rise [rise zoom]
  (let [threshold (/ 3 zoom)
        t (min 1 (max 0 (- (/ (abs rise) threshold) 1)))]
    (* rise t t (- 3 (* 2 t)))))

(defn- bend-arrow [document arrow grip point snap style]
  (let [{:keys [from to]} arrow
        midpoint (curves/interpolate from to 0.5)
        normal (v/normalize (arrows/normal (v/displacement from to)) 1)
        rise (v/inner-product (v/displacement midpoint grip) normal)
        requested (snap (v/inner-product (v/displacement midpoint point) normal))]
    (if (seq (:anchors arrow))
      (or (bend-attached-arc document arrow rise requested style) arrow)
      (arrows/set-handle arrow :bend (arrows/bend-point arrow requested)))))

(defn- snap-control [arrow end point snap]
  (let [[from to] (cond
                    (#{:control :control2} end) ((juxt :from :to) arrow)
                    (and (vector? end) (= :beziers (first end)))
                    ((juxt first peek) (get-in arrow (pop end))))]
    (if (and from to)
      (let [normal (v/normalize (arrows/normal (v/displacement from to)) 1)
            rise (v/inner-product (v/displacement from point) normal)]
        (v/translate point (v/scale normal (- (snap rise) rise))))
      point)))

(defn- endpoint-participant [base context arrow end zoom]
  (let [opposite ({:to :from :from :to} end)
        point (arrow end)]
    (or (reaction-geometry/participant base (reaction-target base point zoom))
        (inferred-participant base context point (arrow opposite)))))

(defn- preview-existing-link [base context id end moved zoom previous]
  (let [arrow (get-in base [:objects id])
        fixed ({:to :from :from :to} end)
        stationary (when (reaction-edit/linkable-end? base id fixed)
                     (endpoint-participant base context arrow fixed zoom))
        [tail head :as endpoints] (if (= end :to) [stationary moved] [moved stationary])]
    (if (= endpoints (:endpoints previous)) previous
      (assoc (reaction-edit/preview-existing-link base context id tail head) :endpoints endpoints))))

(defn- preview-arrow-balance [state {:keys [base handle balance-drag]} delta modifiers]
  (let [[id] handle
        arrow (get-in base [:objects id])
        ratio (@balance-drag delta)]
    (try
      (let [preview (if (= ratio (:equilibrium-ratio arrow 1))
                      base
                      (reaction-geometry/update-arrow-appearance
                       base id (assoc arrow :equilibrium-ratio ratio) {:allow-overlap? (:align modifiers)}))]
        (update state :gesture assoc :preview preview :curve-error nil :curve-obstacles nil
                :drag-hint (if (= ratio 1) "Balanced shafts" "Release to set the shaft lengths · Esc cancels")))
      (catch :default error
        (update state :gesture assoc :preview base :curve-error (.-message error)
                :curve-obstacles (:obstacles (ex-data error)) :drag-hint (.-message error))))))

(defn- preview-arrow-handle [state {:keys [base handle view reaction-end reaction-link reaction-context
                                          open-reaction-end? bend-clearance carries-conditions?]} pointer delta modifiers]
  (let [[id end grip] handle
        arrow (get-in base [:objects id])
        point (v/translate grip delta)
        replacement (when (and reaction-end (not (:alt modifiers)))
                      (let [target (if (:shift modifiers) point pointer)]
                        (reaction-geometry/participant base (reaction-target base target (:zoom view)))))
        shared? (and reaction-end (next @(:participant-steps reaction-end)))
        scope (if (and shared? (:align modifiers)) :route :step)
        linked (when replacement
                 (if (and (= replacement (:replacement reaction-link)) (= scope (:scope reaction-link)))
                   reaction-link
                   (assoc (reaction-geometry/retarget-end base reaction-end replacement scope)
                          :replacement replacement :scope scope)))
        snap (if (:align modifiers) identity #(snap-rise % (:zoom view)))
        curve-end? (and (not reaction-end) (#{:from :to} end)
                        (not (m/step-participants? (reaction-edit/current-step (reactions/linked-step base id))))
                        (or (:anchors arrow) (:arc arrow) (:beziers arrow) (:control arrow))
                        (#{:normal :fishhook :both} (:arrow-type arrow)))
        ;; An off-centre grab preserves its offset for the free drag. Snap at the pointer.
        contact (when (and curve-end? (not (or (:shift modifiers) (:align modifiers))))
                  (curve-contact base pointer (:zoom view) (:arrow-type arrow)))
        attachment-base (if contact
                          (mechanism-arrows/remember-electron-sites base {:anchors {end (:anchor contact)}})
                          base)
        attached (when contact (mechanism-arrows/attach-end attachment-base arrow end contact))
        fixed ({:from :to :to :from} end)
        free-end? (and fixed (not reaction-end) (not-any? arrow [:anchors :arc :control :control2 :beziers]))
        aimed (if (and free-end? (not (:shift modifiers)) (> (* (:zoom view) (v/len delta)) 3))
                (aim-arrow (arrow fixed) point modifiers) point)
        updated (or attached (if (= end :bend)
                               (bend-arrow base arrow grip point snap (drawing/style base arrow))
                               (arrows/set-handle arrow end (snap-control arrow end aimed snap))))
        cleared (if (and curve-end? (not (or contact (:align modifiers))))
                  (mechanism-arrows/clear-fixed-end base arrow updated end)
                  updated)
        fixed-label (when-not cleared (get-in updated [:anchors fixed :item]))
        updated (or cleared updated)
        updated (if (and (seq (:anchors updated)) (not (or (#{:from :to} end) (:align modifiers))))
                  (mechanism-arrows/fit-attached-heads base updated)
                  updated)
        linking? (and reaction-context (or open-reaction-end? (:align modifiers)) (not (:alt modifiers))
                      (> (* (:zoom view) (v/len delta)) 3))
        explicit-pick (when linking?
                        (let [aim (if (or (:align modifiers) (:shift modifiers)) (updated end) pointer)]
                          (reaction-geometry/participant base (reaction-target base aim (:zoom view)))))
        pick (or explicit-pick (when (and linking? (:align modifiers))
                                 (inferred-participant base @reaction-context (updated end) (updated fixed))))
        new-link (when pick (preview-existing-link base @reaction-context id end pick (:zoom view) reaction-link))
        link-override (if open-reaction-end? " · Alt places the endpoint freely" " · Release ⌘/Ctrl to move freely")
        follow? (not (:alt modifiers))
        bend-obstacles (when-not (:align modifiers)
                         (when-let [blocked (some-> bend-clearance deref)]
                           (blocked updated follow?)))
        obstacles (or (when fixed-label #{fixed-label})
                      bend-obstacles
                      (when-not (or new-link (:align modifiers))
                        (mechanism-arrows/new-obstructions base attachment-base id updated)))
        curve-error (cond (and contact (nil? attached)) crowded-curve
                          bend-obstacles (str "The bend would cross " (mechanism-arrows/obstruction-description obstacles))
                          obstacles (str "Arrow would cross " (mechanism-arrows/obstruction-description obstacles)))
        linked (or linked new-link)
        map-notice (when-let [notice (reaction-geometry/replacement-map-notice (:cleared-pairs linked))] (str " · " notice))
        preview (cond
                  (or curve-error (:error new-link)) base
                  new-link (:document new-link)
                  :else (or (:document linked)
                            (reaction-geometry/update-arrow (mechanism-arrows/remember-electron-sites attachment-base updated)
                                                            id updated follow?)))]
    (update state :gesture assoc :preview preview :curve-contacts (when contact [(curve-contact-point contact)])
            :curve-error curve-error :curve-obstacles obstacles :reaction-link linked
            :participant-bounds (when-not curve-error (linked-participant-bounds base linked (or replacement explicit-pick)))
            :drag-hint (cond bend-obstacles (str curve-error " · ⌘/Ctrl allows overlap")
                             (and (:alt modifiers) carries-conditions?) "Conditions stay in place · Release Alt to carry them"
                             (and (:alt modifiers) reaction-end) "Free endpoint · Release Alt to reconnect"
                             (and (:alt modifiers) open-reaction-end?) "Free endpoint · Release Alt to link"
                             (:error linked) (str (:error linked)
                                                  (cond new-link link-override
                                                        (= scope :route) " · Release ⌘/Ctrl for this step"
                                                        :else " · Alt places the endpoint freely"))
                             new-link (str (if (:partial? new-link)
                                             "Release to link this end"
                                             "Release to link the existing arrow") link-override)
                             (:unchanged? linked) "Release to keep this link · Alt places the endpoint freely"
                             (:rejoining? linked) "Release to refit the arrow · Alt places the endpoint freely"
                             (:route-count linked) (str "Release to replace the molecule in " (:route-count linked)
                                                        " steps" map-notice " · Release ⌘/Ctrl for this step")
                             linked (str "Release to replace the "
                                         (name (:side reaction-end))
                                         map-notice
                                         (if shared? " · ⌘/Ctrl reconnects the route" " · Alt places the endpoint freely"))
                             reaction-end (str "Drag onto a molecule to reconnect"
                                               (if shared? " · ⌘/Ctrl reconnects the route" " · Alt places the endpoint freely"))
                             curve-error (str curve-error (if obstacles " · ⌘/Ctrl allows overlap" " · ⌘/Ctrl moves freely"))
                             (and (not (#{:from :to} end)) (:align modifiers)) "Free bend · Release ⌘/Ctrl to restore snap"
                             (and (= end :bend) (nil? (:arc updated))) "Straight · ⌘/Ctrl frees the bend"
                             attached "Release to attach this arrow end · ⌘/Ctrl moves freely"
                             open-reaction-end? "Drag the free end onto a molecule to link · Alt places it freely"
                             linking? "Point at a molecule to link this end"
                             (and curve-end? (:align modifiers)) "Free endpoint · Release ⌘/Ctrl to snap"
                             curve-end? (if (= :fishhook (:arrow-type arrow))
                                          "Drag onto an electron dot, atom, bond or lone pair to attach this end"
                                          "Drag onto an atom, bond or lone pair to attach this end")
                             (and free-end? (:shift modifiers)) "Axis locked · Release Shift for 15° stops"
                             (and free-end? (:alt modifiers)) "Free angle · Release Alt to restore the 15° stops"
                             (and free-end? reaction-context) "15° stops · Alt frees the angle · ⌘/Ctrl links a reaction step"
                             free-end? "15° stops · Alt or ⌘/Ctrl frees the angle"
                             reaction-context "Drag to move the endpoint · ⌘/Ctrl links a reaction step"
                             carries-conditions? "Conditions move with the arrow · Alt keeps them in place"))))

(defn- finish-ring [state document selection]
  (assoc (commit state document) :selection selection
         :hover nil :ring-preview-paused? true :message "Ring added"))

(defn graft-ring [state size alternating? flip? & [target]]
  (if-let [[kind id] (or target (when-not (import-placement? state)
                                 (some->> (pointer-position state) (ring-target state))))]
    (let [base (document state)]
      (try
        (let [options (merge {:size size :alternating? alternating?}
                             (case kind :nodes {(ring-atom-option state base id) id} :bonds {:bond id}))
              options (cond-> options
                        (and flip? (= kind :bonds))
                        (assoc :reverse-side? true)
                        (and flip? (= kind :nodes))
                        (assoc :angle (+ 180 (if (:attach-to options)
                                              (construction/ring-link-angle base id)
                                              (construction/open-direction base id)))))
              {:keys [document]} (build-ring base options)]
          (finish-ring state (colour-new-items state base document) #{}))
        (catch :default error (assoc state :message (:error (construction-error error))))))
    (arm-ring state size alternating?)))

(defn- anchored-ring-or-template? [{:keys [mode target template-aim]}]
  (and (#{:nodes :bonds} (first target))
       (or (= :ring mode) (and (= :template mode) (= target (:target template-aim))))))

(defn preview-construction [state build]
  (try
    (let [{:keys [document selection attachment fusion shared-atom side connect-to bond-target check-bonds
                  replaced-hydrogens condition-drop removed-maps?]} (build)
          {:keys [mode base error] :as gesture} (:gesture state)
          document (if (#{:bond :chain :ring} mode) (colour-new-items state base document) document)
          document (cond-> document connect-to (ring-fills/reconcile base))
          {:keys [document] :as reflow} (construction-layout base document check-bonds)
          bounds (when (and (seq selection) (anchored-ring-or-template? gesture))
                   (delay (arrange/bounds document selection)))]
      (cond-> (update state :gesture #(-> % (assoc :preview document :bond-target bond-target
                                                  :preview-bounds bounds
                                                  :reaction-arrow-obstacles (:arrow-artwork reflow)
                                                  :reaction-spacing-message (reaction-spacing-message reflow))
                                         (dissoc :error :unpainted-bonds :bond-collision :chain-collision :ring-collision :attachment :fusion :shared-atom :side
                                                 :connect-to :replaced-hydrogens :condition-drop :removed-maps? :curve-obstacles)))
        (and error (= error (:message state))) (dissoc :message)
        selection (assoc-in [:gesture :selection] selection)
        attachment (assoc-in [:gesture :attachment] attachment)
        connect-to (assoc-in [:gesture :connect-to] connect-to)
        fusion (assoc-in [:gesture :fusion] fusion)
        side (assoc-in [:gesture :side] side)
        shared-atom (assoc-in [:gesture :shared-atom] shared-atom)
        condition-drop (assoc-in [:gesture :condition-drop] condition-drop)
        removed-maps? (assoc-in [:gesture :removed-maps?] true)
        (seq replaced-hydrogens) (assoc-in [:gesture :replaced-hydrogens] replaced-hydrogens)))
    (catch :default error
      (let [failure (construction-error error)]
        (-> state
            (update :gesture #(merge (dissoc % :preview :preview-bounds :bond-target :unpainted-bonds :bond-collision :chain-collision :ring-collision
                                              :attachment :fusion :shared-atom :side :connect-to
                                              :reaction-spacing-message :reaction-arrow-obstacles
                                              :replaced-hydrogens :condition-drop :removed-maps? :curve-obstacles) failure))
            (assoc :message (:error failure)))))))

(defn- template-aim [state gesture point modifiers]
  (let [{:keys [base start target]} gesture
        template (:template state)
        start-target (template-point-target base template target start modifiers)
        moved? (> (v/distance start point) (/ 3 (get-in state [:view :zoom])))
        end-target (when (and moved? (not start-target))
                     (template-point-target base template (hit base point (/ 10 (get-in state [:view :zoom]))) point modifiers))
        snap (or start-target end-target)
        [kind id] snap
        direction (when moved?
                    (cond
                      (= kind :bonds) (construction/side-toward base id (if start-target point start))
                      (or end-target (= kind :reagent)) nil
                      :else (let [origin (if (= kind :nodes) (get-in base [:nodes id :pos]) start)
                                  angle (v/angle (v/displacement origin point))]
                              (if (:alt modifiers) angle (* 15 (js/Math.round (/ angle 15)))))))]
    {:target snap :direction direction}))

(defn- preview-template-drag [state {:keys [base start template-side template-turn template-preview-key] :as gesture} point modifiers]
  (let [{:keys [target direction] :as aim} (template-aim state gesture point modifiers)
        pinned? (= aim (:aim template-side))
        state (cond-> (assoc-in state [:gesture :template-aim] aim)
                (not pinned?) (update :gesture dissoc :template-side))
        turn (or template-turn 0)
        [placement direction] (cond
                                (= :bonds (first target)) [state (if pinned? (:side template-side) direction)]
                                (number? direction) [state (+ direction turn)]
                                :else [(update-in state [:template :angle] + turn) direction])
        key [(:template placement) target direction (:drawing-colour state) (select-keys modifiers [:alt :align :shift])]]
    (if (= template-preview-key key) state
      (preview-construction (assoc-in state [:gesture :template-preview-key] key)
                            #(place-armed-template placement base start target direction modifiers)))))

(defn- opposite-side [side]
  (if (= :left side) :right :left))

(defn rotate-template [state angle]
  (let [{:keys [mode last side template-aim template-side]} (:gesture state)]
    (if (= :template mode)
      (let [state (if (= :bonds (first (:target template-aim)))
                    ;; A side chosen by key holds until the pointer aims across the seam.
                    (let [side (or side (:side template-side) (:direction template-aim) (get-in state [:template :side]))]
                      (assoc-in state [:gesture :template-side] {:aim template-aim :side (opposite-side side)}))
                    (update-in state [:gesture :template-turn] (fnil + 0) angle))]
        (pointer-move state last (:pointer-modifiers state)))
      (let [preview (:template-preview state)
            state (if (= :bonds (first (:target preview)))
                    (assoc-in state [:template :side]
                              (opposite-side (or (:side preview) (get-in state [:template :side]))))
                    (update-in state [:template :angle] + angle))]
        (if-let [point (:template-point state)]
          (hover-template state point (:template-modifiers state))
          state)))))

(defn preview-transform [state gesture point modifiers]
  (let [{:keys [base selection frame grip start]} gesture
        {:keys [pivot operation value] :as transform} (arrange/frame-transform frame grip start point modifiers)
        options {:allow-overlap? (boolean (:align modifiers))}
        input [transform options (raster-ink/revision)]]
    ;; Pointer events inside the same snap interval leave the proposal intact.
    (if (= input (:transform-input gesture)) state
      (let [state (update state :gesture #(-> (dissoc % :error :on-pivot? :preview :transformation :curve-obstacles
                                                     :covered-labels :molecule-overlap :artwork-overlap)
                                              (assoc :transform-input input)))]
        (if transform
          (try
            (let [layout (if (#{:rotate :scale} operation)
                           (arrange/pivot-transform-layout base selection transform options)
                           {:document (case operation
                                        :wrap (arrange/wrap-caption base selection value)
                                        :stretch (brackets/stretch-pair base (:pair frame) value pivot)
                                        :round-shape (arrange/round-shape base (get-in frame [:shape :item]) value options)
                                        :resize-shape (arrange/resize-shape base (get-in frame [:shape :item]) value pivot options))})
                  error (arrange/layout-error layout)
                  clear? (nil? (:hidden-bond-error layout))]
              (update state :gesture merge
                      (select-keys layout [:covered-labels :molecule-overlap :artwork-overlap])
                      {:transformation transform :preview (when clear? (:document layout))}
                      (when error {:error (str (.-message error) " · ⌘/Ctrl allows overlap")})))
            (catch :default error
              (let [{:keys [feature obstacles]} (ex-data error)]
                (if (= :mechanism-clearance feature)
                  (update state :gesture assoc :curve-obstacles obstacles
                          :error (cond-> (.-message error) obstacles (str " · ⌘/Ctrl allows overlap")))
                  (throw error)))))
          (assoc-in state [:gesture :on-pivot?] true))))))

(defn transform-status [state]
  (let [{:keys [mode transformation error on-pivot?]} (:gesture state)
        {:keys [operation value]} transformation]
    (when (= :transform mode)
      (or error
          (when on-pivot? "Move away from the pivot to rotate")
          (when value
            (case operation
              :rotate (str "Rotation " (js/Math.round value) "°")
              :wrap (str "Wrap width " value " pt")
              :stretch "Resizing brackets · Shift keeps proportions · Alt from centre"
              :resize-shape "Resizing shape · Shift keeps proportions · Alt from centre"
              :round-shape (str "Corner radius " (.toFixed value 1) " pt · Shift snaps to whole points")
              :scale (str "Scale " (js/Math.round (* value 100)) "%")))))))

(defn- preview-region-selection [state {:keys [base before-selection]} enclosed {:keys [shift alt]}]
  (let [operation (cond alt :subtract shift :add :else :replace)
        preview (if alt
                  (selection/subtract-items base before-selection enclosed)
                  (into (if shift before-selection #{}) (m/expand-selection base enclosed)))]
    (update state :gesture assoc :selection-preview preview :selection-operation operation
            :drag-hint (when alt "Release to deselect · Esc cancels"))))

(defn finish-area-selection [state]
  (let [{:keys [area-dragged? click-selection selection-preview]} (:gesture state)]
    (assoc (cancel state) :selection (or (when-not area-dragged? click-selection) selection-preview))))

(defn- preview-shape [state {:keys [base start view]} point {:keys [shift alt]}]
  (let [[dx dy :as drag] (v/displacement start point)
        edge (max (abs dx) (abs dy))
        delta (if shift (mapv #(if (neg? %) (- edge) edge) drag) drag)
        from (if alt (v/translate start (v/invert delta)) start)
        to (v/translate start delta)
        visible? (every? #(> (* (:zoom view) (abs %)) 3) delta)
        kind (:shape-brush state)
        [preview selection] (when visible?
                              (if (brackets/shapes kind)
                                (brackets/add-pair base kind from to (when-let [color (:drawing-colour state)] {:color color}))
                                (when-let [object (shapes/from-corners kind from to)]
                                  [(assoc-in base [:objects (m/next-id base)] (with-drawing-colour state object))])))]
    (update state :gesture assoc :preview preview :selection selection)))

(defn- eraser-samples [last point view]
  (let [pixels (* (:zoom view) (v/distance last point))
        steps (max 1 (js/Math.ceil (/ pixels eraser-reach)))]
    (map #(curves/interpolate last point (/ % steps)) (range 1 (inc steps)))))

;; Continuous brushes consume the full input path but build just one preview.
(defn- swept-path [last points]
  (partition 2 1 (cons last points)))

(defn- brush-segments [{:keys [start last swept?]} points zoom]
  (when (or swept? (some #(> (* zoom (v/distance start %)) 3) points))
    (swept-path (if swept? last start) points)))

(defn- preview-bond-drag [state {:keys [painted-bonds base start view dragged? bond-properties bond-preview-key] :as gesture}
                          points modifiers]
  (let [point (peek points)
        away? (> (* (v/distance start point) (:zoom view)) 3)]
    (if-not painted-bonds
      (let [free? (:alt modifiers)
            state (assoc-in state [:gesture :dragged?] (or dragged? away?))
            aim (new-bond-aim (:gesture state) point free?)
            key [aim bond-properties free? (:drawing-colour state) (raster-ink/revision)]]
        (if (= bond-preview-key key) state
          (preview-construction (assoc-in state [:gesture :bond-preview-key] key)
                                #(new-bond-preview gesture aim free?))))
      (let [segments (brush-segments gesture points (:zoom view))
            painted (reduce (fn [contacts [from to]]
                              (if (= from to) contacts
                                (merge (selection/swept-bond-contacts base from to) contacts)))
                            painted-bonds segments)
            sweep? (some? segments)
            key [painted sweep? bond-properties]]
        (if (= bond-preview-key key) state
          (let [state (update state :gesture assoc :painted-bonds painted :swept? sweep? :bond-preview-key key)]
            (preview-construction state #(painted-bond-preview (:gesture state) (not away?)))))))))

(defn- preview-element-stroke [state {:keys [base] :as gesture} points]
  (when-let [segments (brush-segments gesture points (get-in state [:view :zoom]))]
    (let [radius (pointer-radius (:view state))
          hits (into #{} (mapcat (fn [[from to]]
                                   (when (not= from to) (swept-atoms base from to radius))))
                     segments)]
      (paint-elements (assoc-in state [:gesture :swept?] true) hits))))

(defn- extend-lasso [trace points zoom]
  (let [minimum (/ 2 zoom)]
    (reduce (fn [trace point]
              (if (> (v/distance (peek trace) point) minimum) (conj trace point) trace))
            trace points)))

(defn traces-pointer-path? [{:keys [mode painted-bonds drag-pan]}]
  (and (not drag-pan)
       (or (#{:lasso :ring-fill :erase :element} mode)
           (and (= :bond mode) (some? painted-bonds)))))

(defn- preview-chain-drag [state {:keys [base chain-preview-key] :as gesture} point modifiers]
  (let [{:keys [join] :as options} (chain-options gesture point modifiers)
        key [options (:drawing-colour state)]]
    (if (= chain-preview-key key) state
      (preview-construction (assoc-in state [:gesture :chain-preview-key] key)
                            #(let [result (build-chain base options)]
                               (cond-> result (and join (not= base (:document result))) (assoc :connect-to join)))))))

(defn- preview-ring-drag [state {:keys [base ring-preview-key] :as gesture} point modifiers]
  (let [{:keys [drop-target side] :as options} (ring-options state gesture point modifiers)
        key [options (:drawing-colour state) (raster-ink/revision)]]
    (if (= ring-preview-key key) state
      (preview-construction (update state :gesture assoc :ring-preview-key key :ring-drop-target drop-target
                                    :ring-side side)
                            #(build-ring base (dissoc options :drop-target))))))

(defn- preview-mark-move [state edit]
  (try
    (update state :gesture assoc :preview (edit) :clearance-error nil :drag-hint nil :curve-obstacles nil)
    (catch :default error
      (let [{:keys [feature obstacles]} (ex-data error)]
        (if (#{:mechanism-clearance :annotation-clearance} feature)
          (let [message (.-message error)]
            (update state :gesture assoc :preview nil :clearance-error message :curve-obstacles obstacles
                    :drag-hint (if (= :annotation-clearance feature) (str message " · ⌘/Ctrl allows overlap") message)))
          (throw error))))))

(defn begin-drag-pan [{:keys [gesture pointer-offset touch view] :as state}]
  (if (and gesture (not touch) (not= :pan (:mode gesture)) pointer-offset (nil? (:drag-pan gesture)))
    (assoc-in state [:gesture :drag-pan] {:view view :offset pointer-offset})
    state))

(defn- pan-during-drag [{:keys [pointer-offset] :as state} {:keys [view offset]}]
  (let [[dx dy] (v/scale (v/displacement offset pointer-offset) (/ 1 (:zoom view)))]
    (assoc state :view (-> view (update :x - dx) (update :y - dy)))))

(defn pointer-move [state point modifiers & [samples]]
  (if-let [{:keys [mode start last base view drag-pan edge-aim area-dragged?] :as gesture} (:gesture state)]
    (let [delta (movement start point modifiers)
          points (conj (or samples []) point)
          state (track-pointer state point modifiers)
          same-aim? (and edge-aim
                         ;; A revealed endpoint can be offset from the pointer.
                         ;; Small movements should not drop the preview.
                         (< (v/distance-squared (:offset edge-aim) (:pointer-offset state))
                            (if (#{:bridge :reaction-map :arrow :arrow-handle} mode) 9 1e-6)))
          aim (if same-aim? (:point edge-aim) point)
          arrow-aim (if (or (:alt modifiers) (and (= :arrow mode) (:align modifiers) (curved-arrow-tool? state)))
                      point aim)
          state (cond-> state
                  (not drag-pan) (assoc-in [:gesture :last] point)
                  (and (#{:box :lasso :reaction-box} mode) (not drag-pan) (not area-dragged?)
                       (let [zoom (get-in state [:view :zoom])]
                         (some #(> (* zoom (v/distance start %)) 3) points)))
                  (assoc-in [:gesture :area-dragged?] true)
                  (and edge-aim (not same-aim?)) (update :gesture dissoc :edge-aim))]
      (case (if drag-pan :drag-pan mode)
        :drag-pan (pan-during-drag state drag-pan)
        :reaction-map (preview-map-drag state gesture aim)
        :reaction-box (preview-role-box state start point)
        :move (if (and (:branch-side gesture) (not (:alt modifiers)))
                (preview-branch-drag state gesture point modifiers)
                (preview-translation state gesture delta modifiers))
        :transform (preview-transform state gesture point modifiers)
        :lasso (let [trace (extend-lasso (:points gesture) points (get-in state [:view :zoom]))]
                 (-> state (assoc-in [:gesture :points] trace)
                     (preview-region-selection gesture (selection/lasso base trace) modifiers)))
        :box (preview-region-selection state gesture (selection/rectangle base start point) modifiers)
        :arrow-handle (if (:balance-drag gesture)
                        (preview-arrow-balance state gesture (v/displacement start point) modifiers)
                        (let [end (second (:handle gesture))
                              threshold (cond (#{:from :to} end) 3 (:align modifiers) 0.25 :else 0.5)]
                          (if (> (* (get-in state [:view :zoom]) (v/distance start point)) threshold)
                            (preview-arrow-handle state gesture arrow-aim
                                                  (if (identical? arrow-aim point) delta (movement start arrow-aim modifiers))
                                                  modifiers)
                            (update state :gesture dissoc :preview :curve-contacts :curve-error :curve-obstacles
                                    :reaction-link :participant-bounds :drag-hint))))
        :bond (preview-bond-drag state gesture points modifiers)
        :chain (preview-chain-drag state gesture point modifiers)
        :ring (preview-ring-drag state gesture aim modifiers)
        :shape (preview-shape state gesture point modifiers)
        :symbol-move (preview-mark-move state
                       #(when (> (* (get-in state [:view :zoom]) (v/distance start point)) 3)
                          (annotations/move-mark base (:symbol-target gesture) delta {:allow-overlap? (:align modifiers)})))
        :lone-pair (let [{:keys [atom mark dragged?]} gesture
                         away? (> (* (:zoom view) (v/distance start point)) 3)]
                     (preview-mark-move (assoc-in state [:gesture :dragged?] (or dragged? away?))
                       #(when away? (annotations/set-lone-pair base atom point true mark {:allow-overlap? (:align modifiers)}))))
        :ring-fill (paint-rings state (swept-path last points))
        :erase (erase-at state (mapcat (fn [[from to]] (eraser-samples from to (:view state))) (swept-path last points)))
        :element (or (preview-element-stroke state gesture points) state)
        :bridge (drag-bridge state gesture aim modifiers)
        :template (preview-template-drag state gesture aim modifiers)
        :arrow (preview-arrow-at state base start arrow-aim modifiers view)
        :pan (let [delta (if-let [start (get-in gesture [:modifiers :client])]
                           (v/scale (v/displacement start (:client modifiers)) (/ 1 (:zoom view))) delta)]
               (assoc state :view (-> view (update :x - (first delta)) (update :y - (second delta)))))
        state))
    (let [state (track-pointer (dissoc state :symbol-hover :ring-interior-hover) point modifiers)]
      (cond
        (:number-edit state) (assoc state :hover (numbering-target state point))
        (:similar-selection state)
        (let [item (hover-target state point)]
          (assoc state :hover (when (similar-reference? (document state) item) item)))
        (:alternative-edit state) (assoc-in state [:alternative-edit :hover] (alternative-pick-at state point))
        (:alignment state) (preview-alignment (update state :alignment dissoc :in-toolbar?) point)
        (:branch-edit state) (preview-branch state point modifiers)
        (:reaction-extension state) (preview-extension (update state :reaction-extension dissoc :in-toolbar?) point modifiers)
        (get-in state [:reaction-edit :destination-choice])
        (let [[candidate & others] (reaction-destinations-at state point)]
          (cond-> (assoc-in state [:reaction-edit :destination-choice :hovered] (when-not (seq others) candidate))
            (not (seq others)) (update :reaction-edit dissoc :error)))
        (= :atom-map (get-in state [:reaction-edit :role])) state
        :else (case (:tool state)
          :template (hover-template state point modifiers)
          :bridge (preview-bridge state point modifiers)
          :ring-fill (assoc (clear-hover-message state) :cursor point :hover nil)
          :element (let [[kind :as item] (target state point)]
                     (assoc state :cursor point :hover (when (= :nodes kind) item)))
          :erase (let [target (erase-target (document state) point (:view state))]
                   (assoc state :cursor point
                          :symbol-hover (when (map? target) target)
                          :hover (when (vector? target) target)))
          :bracket-annotation (assoc state :cursor point :hover (bracket-target state point))
          (:select :lasso :annotation)
          (let [symbol (pointed-symbol state point)
                hit (when-not symbol
                      (if (= :annotation (:tool state))
                        (if (#{:overall-plus :overall-minus} (:annotation-brush state))
                          (bracket-target state point)
                          (when-let [id (annotation-target state point)] [:nodes id]))
                        (hover-target state point)))
                ring (when-not symbol (grabbable-ring-interior state point hit))]
            (cond-> (assoc state :cursor point :symbol-hover symbol
                           :ring-interior-hover ring :hover (when-not ring hit))
              (and (#{:select :lasso} (:tool state)) (#{:nodes :bonds} (first hit)) (not= hit (:hover state)))
              clear-hover-message))
          :plus (assoc state :cursor point :hover nil)
          :bond (let [hover (target state point)
                      paused (:bond-preview-paused state)
                      paused-until-move? (= ::until-pointer-moves paused)]
                  (cond-> (assoc state :cursor point :hover hover)
                    (not paused-until-move?) clear-hover-message
                    (and (not paused-until-move?) (not= hover paused)) (dissoc :bond-preview-paused)))
          :text (assoc (clear-hover-message state) :cursor point :hover (text-target state point))
          :shape (assoc state :cursor point
                        :hover (when (brackets/shapes (:shape-brush state)) (bracket-target state point)))
          :ring (cond-> (assoc state :cursor point :hover (ring-target state point))
                  (not (:ring-preview-paused? state)) clear-hover-message)
          :arrow (cond-> (assoc (dissoc state :blocked-arrow-message)
                                :hover (target state point) :cursor point)
                   (= crowded-curve (:message state)) (dissoc :message))
          (assoc state :hover (target state point) :cursor point))))))

(defn pointer-leave [state]
  (if (:gesture state) state
    (cond-> (dissoc state :hover :symbol-hover :ring-interior-hover :pointer-offset :pointer-modifiers
                    :bond-preview-paused :blocked-arrow-message)
      (:alternative-edit state) (update :alternative-edit dissoc :hover)
      (get-in state [:reaction-edit :destination-choice :hovered])
      (update-in [:reaction-edit :destination-choice] dissoc :hovered)
      (and (:alignment state)
           (not (get-in state [:alignment :touch-reference?]))
           (not (#{:axis :selection} (get-in state [:alignment :target]))))
      (update :alignment dissoc :target :preview :error)
      (and (= :bridge (:tool state)) (not (get-in state [:bridge :end])))
      (update :bridge dissoc :point :result)
      (not (import-placement? state)) (dissoc :template-point :template-preview))))

(def ^:private edge-pan-band 22)

(defn- edge-pressure [coordinate extent margin]
  (let [band (min margin (/ extent 4))]
    (cond
      (< coordinate band) (- (min 1 (/ (- band coordinate) band)))
      (> coordinate (- extent band)) (min 1 (/ (- coordinate (- extent band)) band))
      :else 0)))

(defn- attachment-beyond-edge? [document view size [dx dy] & [eligible?]]
  (let [{left :x top :y} view
        [right bottom] (view-point view size)]
    (some (fn [[id {[x y] :pos}]]
            (and (or (and (neg? dx) (< x left)) (and (pos? dx) (> x right))
                     (and (neg? dy) (< y top)) (and (pos? dy) (> y bottom)))
                 (or (nil? eligible?) (eligible? id))))
          (:nodes document))))

(defn- participant-reveal-bounds [{:keys [participant-bounds edge-aim]}]
  (or (:participant-bounds edge-aim) participant-bounds))

(defn- pan-to-preview [{:keys [gesture view size] :as state} delta]
  (when-let [[left top right bottom]
             (or (participant-reveal-bounds gesture)
                 (some-> (:preview-bounds gesture) deref)
                 (when-let [point (get-in (document state) [:nodes (:map-target gesture) :pos])]
                   (into point point)))]
    (let [{:keys [x y zoom]} view
          screen #(v/scale (v/displacement [x y] %) zoom)
          inset 12
          limit (fn [d near far extent]
                  (if (neg? d) (max d (min 0 (- near inset)))
                    (min d (max 0 (- (+ far inset) extent)))))]
      (mapv limit delta (screen [left top]) (screen [right bottom]) size))))

(defn- anchored-edge-preview? [gesture]
  (or (anchored-ring-or-template? gesture)
      (and (= :bridge (:mode gesture)) (:preview-bounds gesture))
      (participant-reveal-bounds gesture)
      (get-in gesture [:map-preview :pair])))

(defn drag-edge-direction [{:keys [gesture view size pointer-offset pointer-modifiers touch] :as state}]
  (let [{:keys [pointer-id mode start last drag-pan handle grip target base edge-pan bridge-start bridge-result]} gesture
        attachment-drag? (#{:ring :template} mode)]
    (when (and (if touch (= :drawing (:mode touch)) (some? pointer-id)) (not drag-pan)
               (or (#{:move :chain :ring :template :bridge :arrow :shape :box :lasso :reaction-map :reaction-box} mode)
                   (and (= :arrow-handle mode) (#{:from :to} (second handle)))
                   (and (= :transform mode) (#{:scale :resize-shape} (:operation grip)))
                   (and (= :bond mode) (nil? (:painted-bonds gesture))))
               (> (* (:zoom view) (v/distance start last)) 3)
               pointer-offset
               (every? (fn [[point extent]]
                         (and (pos? extent) (<= (- edge-pan-band) point (+ extent edge-pan-band))))
                       (map vector pointer-offset size)))
      ;; Leave room to trace the visible canvas without moving the artwork under a selection.
      (let [margin (if (#{:box :lasso :reaction-box} mode) 6 edge-pan-band)
            pressure (mapv #(edge-pressure %1 %2 margin) pointer-offset size)]
        (when (not= [0 0] pressure)
          (let [direction (cond
                            (anchored-edge-preview? gesture) (pan-to-preview state pressure)
                            (= :bridge mode)
                            (when (and (nil? bridge-result) (bridges/endpoint? base bridge-start)
                                       (attachment-beyond-edge? base view size pressure
                                         #(and (not= bridge-start %) (bridges/endpoint? base %))))
                              pressure)
                            (not attachment-drag?) pressure
                            (and (nil? target) (not (:alt pointer-modifiers))
                                 (or (:active? edge-pan) (attachment-beyond-edge? base view size pressure)))
                            pressure)]
            (when (some #(> (abs %) 1e-6) direction) direction)))))))

(defn pan-drag-at-edge [{:keys [gesture pointer-offset pointer-modifiers view] :as state} delta]
  (let [anchored? (anchored-edge-preview? gesture)
        [dx dy] (if anchored? (pan-to-preview state delta) delta)
        zoom (:zoom view)
        view (-> view (update :x + (/ dx zoom)) (update :y + (/ dy zoom)))
        state (cond-> (assoc state :view view)
                ;; The viewport can reveal the preview without changing its attachment.
                (and anchored? (nil? (:edge-aim gesture)))
                (assoc-in [:gesture :edge-aim] {:offset pointer-offset :point (:last gesture)
                                               :participant-bounds (:participant-bounds gesture)}))]
    (pointer-move state (view-point view pointer-offset) pointer-modifiers)))

(defn repoint [state]
  ;; Controls can wrap or change the footer height while a reference is held.
  (let [{:keys [candidate hovered]} (get-in state [:reaction-edit :destination-choice])]
    (if (or (get-in state [:alignment :in-toolbar?])
            (get-in state [:reaction-extension :in-toolbar?])
            (and (:reaction-extension state) (nil? (get-in state [:reaction-extension :point])))
            (and candidate (not hovered)))
      state
      (if-let [point (pointer-position state)]
        (pointer-move state point (:pointer-modifiers state))
        (-> state pointer-leave (dissoc :cursor :last-insert))))))

(defn change-view [state view size & [measured?]]
  (let [placement (:reaction-extension state)
        reframe? (and (not= size (:size state)) (= view (:view state) (:framed-view placement))
                      (nil? (:point placement)) (nil? (:gesture state)))
        review (when (and measured? (nil? (:gesture state)))
                 (some #(when (= (:view state) (get-in state [% :framed-view])) %)
                       (cond-> [:reaction-edit :structure-preview :transform-edit]
                         (import-placement? state) (conj :template))))
        updated (assoc state :view view :size size)
        updated (if-let [bounds (get-in state [review :frame-bounds])]
                  (let [previous (view-before-frame state review)
                        screen-shift (* (- (:y view) (get-in state [:view :y])) (:zoom view))
                        previous (update previous :y + (/ screen-shift (:zoom previous)))]
                    ;; Resize compensation is measured in screen pixels at the framed zoom.
                    ;; Restore that same offset at the original zoom when leaving the preview.
                    (if (= :template review)
                      (fit-import (assoc updated :view previous))
                      (frame-layout (assoc updated :view previous) review bounds)))
                  updated)]
    (cond-> updated
      reframe? frame-extension
      (nil? (:gesture state)) repoint)))

(defn cancel-gesture [state]
  (if-let [{:keys [mode before-selection before-symbol]} (:gesture state)]
    (if (and (= :arrow mode) (pending-arrow state))
      (cancel-pending-arrow state)
      (let [state (case mode
                    (:pan :reaction-box) (dissoc state :gesture)
                    :template (disarm-template state)
                    :bridge (cancel-bridge state)
                    :ring-fill (assoc (cancel state) :tool :select :message "Ring fill tool closed")
                    :transform (assoc (cancel state) :message "Transform cancelled")
                    (dissoc (cancel state) :message))]
        (cond-> (dissoc state :space :space-panned?)
          before-symbol (assoc :symbol-selection before-symbol)
          before-selection (assoc :selection before-selection))))
    state))

(defn- key-gesture-modifiers [state modifiers]
  (merge (select-keys (:pointer-modifiers state) [:client]) modifiers))

(defn change-gesture-ring [state size modifiers]
  (pointer-move (assoc state :ring-size size) (get-in state [:gesture :last]) modifiers))

(defn change-gesture-bond [state properties modifiers]
  (-> state (assoc :bond-properties properties)
      (assoc-in [:gesture :bond-properties] properties)
      (pointer-move (get-in state [:gesture :last]) (key-gesture-modifiers state modifiers))))

(defn refresh-modifiers [state modifiers]
  (let [{:keys [mode start last]} (:gesture state)
        ;; Keys can be released while a dropped file is still being read.
        state (cond-> state
                (some :from-clipboard? (:pending-imports state)) (update :pointer-modifiers merge modifiers)
                (seq (:pending-imports state))
                (update :pending-imports
                        #(mapv (fn [request]
                                 (cond-> request (:drop-modifiers request)
                                   (update :drop-modifiers merge modifiers))) %)))]
    (cond
      (get-in state [:gesture :drag-pan]) (update state :pointer-modifiers merge modifiers)

      (and (= :ring-fill mode) (not= (:alt modifiers) (get-in state [:pointer-modifiers :alt])))
      (pointer-move state last (key-gesture-modifiers state modifiers))

      (and (#{:move :symbol-move :lone-pair :transform :bond :chain :ring :shape :template :bridge :arrow :arrow-handle :box :lasso} mode)
           (or (not= start last) (#{:bond :ring :template :bridge :box :lasso} mode)))
      (pointer-move state last (key-gesture-modifiers state modifiers))
      mode state
      (:branch-edit state)
      (cond
        (mirror-branch? (get-in state [:branch-edit :operation])) (set-branch-overlap-key state (:align modifiers))
        (and (get-in state [:branch-edit :pointing?])
             (some #(not= (get modifiers %) (get-in state [:pointer-modifiers %])) [:alt :align]))
        (if-let [point (pointer-position state)] (pointer-move state point modifiers) state)
        :else state)
      (:reaction-extension state) (preview-extension state (get-in state [:reaction-extension :point]) modifiers)
      (and (= :template (:tool state)) (:template-point state))
      (-> state
          (update :pointer-modifiers merge modifiers)
          (hover-template (:template-point state) modifiers))
      (= :bridge (:tool state)) (refresh-bridge state modifiers)
      (#{:select :lasso} (:tool state)) (update state :pointer-modifiers merge modifiers)
      (= :bond (:tool state))
      (if-let [point (pointer-position state)] (pointer-move state point modifiers) state)
      (#{:ring :ring-fill :plus :text :arrow} (:tool state))
      (cond-> (update state :pointer-modifiers merge modifiers)
        (or (:alt modifiers) (:align modifiers)) (dissoc :blocked-arrow-message))
      :else state)))

(defn finish-bridge-drag [state point modifiers moved?]
  (let [{:keys [bridge-start bridge-result dragged?]} (:gesture state)
        [start end] (get-in bridge-result [:options :ends])]
    (cond
      (and moved? (:document bridge-result)) (commit-bridge state bridge-result)
      (and bridge-result (or moved? (not dragged?)))
      (assoc (cancel state) :bridge {:start start :end end :point point :modifiers modifiers :result bridge-result}
             :message nil :hover nil)
      dragged? (assoc (cancel state) :bridge (select-keys (:bridge state) [:start :end]) :hover nil
                      :message (cond (not bridge-start) "Start on an atom"
                                     moved? "Drop on another atom"
                                     :else "Bridge drag cancelled"))
      bridge-start (-> state cancel (assoc :bridge {:start bridge-start})
                       (preview-bridge point modifiers)
                       (assoc :message nil))
      :else (assoc (cancel state) :message "Start on an atom"))))

(defn- commit-reaction-arrow [state proposal id link]
  (let [{:keys [document candidate-schemes merge-schemes joined?]} (reaction-edit/apply-direct-link proposal id link)]
    (if (or (seq candidate-schemes) (seq merge-schemes))
      (let [base (get-in state [:history :present])
            choices (scheme-choices base (distinct (concat candidate-schemes merge-schemes)))]
        (assoc (cancel state) :tool :select :hover nil :message nil
               :reaction-edit {:base base :return-tool (:tool state) :direction-preview proposal
                               :destination-choice {:arrow id :proposal proposal :link link :choices choices
                                                    :merge-schemes merge-schemes
                                                    :keep-existing? (and (seq merge-schemes) (empty? candidate-schemes))
                                                    :candidate (when (seq merge-schemes) :merge)
                                                    :separate document :before-selection (get-in state [:gesture :before-selection] (:selection state))}}))
      (assoc (commit state document)
             :message (if (:partial? link)
                        (let [reactant? (seq (get-in link [:roles :reactants]))]
                          (str (if reactant? "Reactant" "Product")
                               (if joined? " linked to route" " linked")
                               " · Drag the free tip or choose Connect " (if reactant? "product" "reactant")))
                        "Reaction step linked")))))

(defn- finish-element [state]
  (let [{:keys [target start element edited swept? changed blocked]} (:gesture state)
        kind (first target)
        message (when (seq blocked) "Expand the abbreviation before painting its atoms.")]
    (repoint
     (cond
       (seq changed) (cond-> (commit state (m/retain-warnings edited)) message (assoc :message message))
       message (assoc (cancel state) :message message)
       swept? (cancel state)
       (= kind :nodes) (cancel state)
       (= kind :bonds) (assoc (cancel state) :message "Click a bond end to change its atom")
       :else (-> state cancel (assoc :selection #{} :hover nil) (set-element element start))))))

(defn- hold-bond-direction [state before item]
  (let [edited (document state)
        display (get-in state [:bond-properties :display])]
    (cond-> state
      (and (= :bond (:tool state)) (brush-reversal edited item display)
           (not= (get-in before item) (get-in edited item)))
      (assoc :hover item :bond-preview-paused item))))

(defn- finish-bond [state preview point]
  (let [{:keys [base bond-properties bond-target bond-collision error dragged? unpainted-bonds]} (:gesture state)
        display (:display bond-properties)]
    (cond
      (seq unpainted-bonds)
      (-> state cancel repoint (dissoc :message)
          (assoc :bond-preview-paused ::until-pointer-moves
                 :bond-edit-warning {:bonds unpainted-bonds :message error}))
      (and error (or (not dragged?) (seq (:unpainted-ends bond-collision))))
      (assoc (repoint (cancel state)) :message error)
      (or error bond-target) (cancel state)
      :else
      (let [state (assoc (commit state preview) :bond-preview-paused ::free-bond)]
        (if (directional-brush? display)
          ;; A sweep can finish away from the bond at which it started.
          (hold-bond-direction (dissoc state :hover) base (target state point))
          state)))))

(defn pointer-up [state point modifiers]
  (let [{:keys [mode base start last drag-pan area-dragged?] :as gesture} (:gesture state)
        click-radius (/ 3 (get-in state [:view :zoom]))
        state (if drag-pan (update (pointer-move state point modifiers) :gesture dissoc :drag-pan) state)
        ;; Once a box has been previewed, release commits its last drawn extent.
        ;; Very quick drags with no intermediate move still use the release point.
        point (if (or drag-pan (and (#{:box :reaction-box} mode) area-dragged?)) last point)
        state (pointer-move state point modifiers)
        doc (document state)
        moved? (> (v/distance start point) click-radius)
        repeat-mark (when (and (not (or moved? area-dragged? (:alt modifiers)))
                               (#{:move :box :lasso} mode) (#{:select :lasso} (:tool state)))
                      ;; A click can edit the mark without letting a drag pull it off its crossing bonds.
                      (let [[distance id] (bracket-hit base start (pointer-radius (:view state)))
                            item [:objects id]]
                        (when (and (seq (:bracket-peers (get-in base item)))
                                   (or (zero? distance) (nil? (:target gesture))))
                          item)))]
    (case (if repeat-mark :repeat-mark mode)
      :repeat-mark (let [{:keys [before-selection modifiers]} gesture
                         groups (:groups base)
                         selected (if (:shift modifiers)
                                    (groups/toggle-member groups before-selection repeat-mark)
                                    (groups/item-selection groups repeat-mark))]
                     (assoc (cancel state) :selection selected :hover repeat-mark :message nil))
      :pan (repoint (if (some state [:reaction-extension :alignment :structure-preview :branch-edit :alternative-edit :number-edit :pending-arrow :similar-selection])
                      (dissoc state :gesture) (cancel state)))
      :reaction-map (let [{:keys [map-dragged? map-preview map-atom] :as gesture} (:gesture state)
                          state (dissoc state :gesture)]
                      (if (active-map-gesture? (:reaction-edit state) gesture)
                        (if map-dragged?
                          (change-reaction state reaction-edit/apply-map map-preview)
                          (change-reaction state reaction-edit/pick [:nodes map-atom]))
                        state))
      :reaction-box (finish-role-box state)
      :move (let [{:keys [join-preview condition-drop plus-drop selection-preview click-selection clearance-error placement
                          on-pivot? reaction-spacing-message]} (:gesture state)
                  {:keys [target error selection kind]} join-preview
                  error (or clearance-error error (some-> (:overlap-error placement) .-message))]
              (cond
                (and moved? on-pivot?) (cancel state)
                (and moved? error) (assoc (cancel state) :message error)
                (and moved? target) (-> state (record-document doc reaction-spacing-message)
                                        (assoc :selection (m/expand-selection doc selection) :hover nil
                                               :message (if (= kind :bonds) "Rings fused" "Atoms joined")))
                ;; Plain translations already fitted their linked artwork. Check any
                ;; further geometry changes from finalizing the edit against that fit.
                moved? (cond-> (commit state doc (when-not (or condition-drop plus-drop) doc))
                         condition-drop (assoc :message (str "Reaction "
                                                             (cond (:multiple? condition-drop) "conditions"
                                                                   (:reagent? condition-drop) "reagent"
                                                                   :else "condition")
                                                             (cond (:copy? condition-drop) " copied"
                                                                   (:link? condition-drop) " linked"
                                                                   :else " moved")))
                         plus-drop (assoc :message (separator-message plus-drop))
                         selection-preview (assoc :selection selection-preview))
                :else (cond-> (cancel state)
                        click-selection (assoc :selection click-selection)
                        (and (get-in gesture [:modifiers :shift]) (:toggle-selection? gesture))
                        (update :selection set/difference (:target-items gesture))
                        (= :arrow (:tool state)) repoint)))
      :bond (finish-bond state doc point)
      :chain (let [{:keys [error chain-collision connect-to selection target]} (:gesture state)]
               (cond
                 (seq (:unpainted-ends chain-collision)) (assoc (cancel state) :message error)
                 (and moved? (not error))
                 (assoc (commit state doc) :selection (if (or (= :nodes (first target)) connect-to) #{} selection))
                 :else (cancel state)))
      :arrow (let [{:keys [reaction-link curve-error preview blocked-arrow dragged?]} (:gesture state)
                   pending (pending-arrow state)
                   contact (when (and (not pending) (not dragged?) (snap-curve-ends? state modifiers))
                             (curve-contact base start (get-in state [:view :zoom]) (:arrow-style state)))
                   reaction-start (when (and (not pending) (not dragged?) (nil? contact))
                                    (arrow-click-source state base start modifiers))
                   error (or curve-error (:error blocked-arrow))
                   id (m/next-id base)]
               (cond
                 contact (repoint (assoc (cancel state) :pending-arrow
                                         {:point start :contact contact :before-selection (:before-selection gesture)}))
                 reaction-start
                 (repoint (assoc (cancel state) :pending-arrow
                                 {:reaction-source reaction-start
                                  :reaction-context (or (:reaction-context gesture) (delay (reaction-edit/direct-link-context base)))
                                  :point start :before-selection (:before-selection gesture)}))
                 (nil? preview) (cancel-gesture state)
                 (and (:reaction-source pending) (or (nil? reaction-link) (:error reaction-link)))
                 (dissoc state :gesture)
                 (and pending error) (dissoc state :gesture)
                 error (cond-> (assoc (cancel state) :selection (:before-selection gesture) :message curve-error)
                         blocked-arrow (assoc :blocked-arrow-message error))
                 (:error reaction-link) (assoc (cancel state) :message (:error reaction-link) :arrow-preview-paused? true)
                 :else (let [curved? (curved-arrow-tool? state)
                             placed (if reaction-link (commit-reaction-arrow state doc id reaction-link) (commit state doc))]
                         (cond-> (repoint (cond-> placed
                                           (or curved? (:partial? reaction-link)) (assoc :selection #{[:objects id]})
                                           (and curved? (not reaction-link)) (dissoc :message)))
                           reaction-link (assoc :arrow-preview-paused? true)))))
      :arrow-handle (let [[id end] (:handle gesture)
                          {:keys [from to] :as arrow} (get-in doc [:objects id])
                          link (get-in state [:gesture :reaction-link])
                          error (or (:error link) (get-in state [:gesture :curve-error]))
                          endpoint? (#{:from :to} end)]
                      (cond
                        error (assoc (cancel state) :message error)
                        (and moved? (:endpoints link)) (commit-reaction-arrow state doc id link)
                        (and moved? link (not (:unchanged? link)))
                        (assoc (commit state doc) :message (replacement-message nil link))
                        (and (not= base doc)
                             (or (not endpoint?) (> (v/distance from to) (:line-width (drawing/style doc arrow)))))
                        (commit state doc)
                        :else (cancel state)))
      :transform (let [finished (cancel state)
                       picked (when (and (not moved?) (:shift modifiers)) (target finished start))
                       error (get-in state [:gesture :error])]
                   (cond
                     picked (let [items (m/expand-selection base #{picked})]
                              (update finished :selection #(if (% picked) (set/difference % items) (into % items))))
                     error (assoc finished :message error)
                     (and moved? (not= base doc)) (assoc (commit state doc) :message (transform-status state))
                     :else finished))
      :bridge (finish-bridge-drag state point modifiers moved?)
      :ring (let [{:keys [error target ring-drop-target selection]} (:gesture state)]
              (if error (cancel state)
                ;; Leave the joined molecule available to the normal click and drag rules.
                (finish-ring state doc (if (or target ring-drop-target) #{} selection))))
      :shape (let [{:keys [preview selection]} (:gesture state)]
               (repoint (if preview
                          (cond-> (commit state doc) selection (assoc :selection selection))
                          (cancel state))))
      :symbol-move (if-let [error (get-in state [:gesture :clearance-error])]
                     (assoc (cancel state) :message error)
                     (let [target (:symbol-target gesture)
                           state (if moved? (commit state doc) (cancel state))]
                       (repoint (cond-> state
                                  (#{:select :lasso} (:tool state))
                                  (assoc :selection #{} :symbol-selection target)))))
      :lone-pair (let [{:keys [dragged? clearance-error]} (:gesture state)
                       result (cond dragged? doc
                                    (:mark gesture) base
                                    :else (annotations/add-lone-pair base (:atom gesture)))]
                   (cond
                     clearance-error (assoc (cancel state) :message clearance-error)
                     (not= base result) (commit state result)
                     (:mark gesture) (assoc (cancel state) :message "Use Select to remove a lone pair")
                     :else (assoc (cancel state) :message "Drag from the atom to choose an open side")))
      :ring-fill (finish-ring-fill state doc)
      :erase (if (seq (get-in state [:gesture :erased])) (commit state doc) (cancel state))
      :element (finish-element state)
      :template (if (get-in state [:gesture :error])
                  (repoint (cancel state))
                  (commit-template state (assoc (:gesture state) :document doc) modifiers))
      (:box :lasso) (finish-area-selection state)
      (cancel state))))

(defn place-pending-arrow [state]
  (if-let [point (and (pending-arrow state) (pointer-position state))]
    (let [modifiers (:pointer-modifiers state)]
      (pointer-up (begin-gesture state point modifiers) point modifiers))
    state))

(defn transform-number [field input]
  (let [value (js/Number input)
        positive-message (case field
                           :percent "Enter a scale greater than 0%."
                           :width "Enter a width greater than 0 pt."
                           :height "Enter a height greater than 0 pt."
                           nil)]
    (when-not (and (not (str/blank? input)) (js/Number.isFinite value)
                   (or (nil? positive-message) (pos? (if (= :percent field) (/ value 100) value))))
      (throw (ex-info (or positive-message "Enter a finite number.") {:field field})))
    value))

(defn- display-size [value]
  (str (js/Number (.toPrecision value 12))))

(defn- preview-artwork-size [{:keys [base id fields size ratio allow-overlap?] :as draft} field]
  (let [number (fn [axis value] (let [input (fields axis)]
                                  (if (= input (display-size value)) value (transform-number axis input))))
        next-size (if ratio
                    (let [width? (= :width field)
                          value (number field (nth size (if width? 0 1)))]
                      (cond
                        (= value (nth size (if width? 0 1))) size
                        width? [value (/ value ratio)]
                        :else [(* value ratio) value]))
                    (mapv number [:width :height] size))
        sibling (if (= :width field) :height :width)]
    (cond-> (assoc draft :size next-size
                         :preview (arrange/resize-artwork base id next-size {:allow-overlap? allow-overlap?}))
      ratio (assoc-in [:fields sibling] (display-size (nth next-size (if (= :width sibling) 0 1)))))))

(defn- transform-preview-bounds [base preview selection]
  (let [selection (m/expand-selection preview selection)
        changed (fn [kind]
                  (let [original (kind base)]
                    (keep (fn [[id item]] (when (not= item (original id)) id)) (kind preview))))
        atoms (into (m/selection-nodes preview selection) (changed :nodes))
        objects (into (set (keep (fn [[kind id]] (when (= kind :objects) id)) selection))
                      (changed :objects))
        bonds (keep (fn [[id bond]] (when (some atoms (:nodes bond)) id)) (:bonds preview))]
    (drawing/bounds-with-bond-ink preview atoms objects bonds base)))

(defn- frame-transform-preview [state]
  (let [{:keys [base preview selection framed-view frame-bounds]} (:transform-edit state)]
    (cond
      ;; Keep a deliberate pan or zoom, including while a field is invalid.
      (and framed-view (not= (:view state) framed-view)) state
      (and preview (not= preview base))
      (let [bounds (transform-preview-bounds base preview selection)
            {view :view :as framed} (frame-layout state :transform-edit bounds)]
        (when-not (and (pos? (:zoom view)) (every? js/Number.isFinite (vals view)))
          (throw (ex-info "The transform exceeds the drawing’s coordinate range" {})))
        framed)
      frame-bounds (unframe-layout state :transform-edit)
      :else state)))

(defn- preview-transform-draft [state {:keys [base selection fields center edited atom-id pivot-atom allow-overlap?] :as draft} field]
  (let [draft (dissoc draft :preview :error :error-field :obstacles :blocked? :notice :arrow-artwork
                      :covered-labels :molecule-overlap :artwork-overlap)]
    (try
      (frame-transform-preview
       (assoc state :transform-edit
              (if (= :artwork-size (:kind draft))
                (preview-artwork-size draft field)
                (let [at (mapv (fn [axis origin] (if (contains? edited axis) (transform-number axis (fields axis)) origin))
                               [:x :y] center)
                      options {:allow-overlap? allow-overlap?}
                      layout (if atom-id
                               (let [delta (v/displacement center at)]
                                 (when-not (every? js/Number.isFinite delta)
                                   (throw (ex-info "The position exceeds the drawing’s coordinate range" {:field field})))
                                 (arrange/translation-placement base (arrange/translation base selection delta options) options))
                               (arrange/transform-layout base selection
                                                         (assoc options :at at :pivot-atom pivot-atom
                                                                :angle (transform-number :angle (:angle fields))
                                                                :factor (/ (transform-number :percent (:percent fields)) 100))))
                      error (arrange/layout-error layout)
                      hidden (:hidden-bond-error layout)
                      covered (or (:covered-labels layout) (:nodes (ex-data hidden)))]
                  (cond-> (merge draft (select-keys layout [:molecule-overlap :artwork-overlap :arrow-artwork])
                                 {:preview (when-not hidden (:document layout)) :notice (reaction-spacing-message layout)
                                  :covered-labels covered
                                  :label-overlap? (or (seq covered) (and allow-overlap? (:label-overlap? draft)))
                                  :obstacles (:obstacles (ex-data (:mechanism-error layout)))})
                    hidden (assoc :error-field field)
                    error (assoc :blocked? true :error (.-message error)))))))
      (catch :default error
        (let [{:keys [feature obstacles] marked-field :field} (ex-data error)]
          (frame-transform-preview
           (assoc state :transform-edit (assoc draft :error (.-message error)
                                                    :obstacles obstacles
                                                    :error-field (or marked-field (when (= :mechanism-clearance feature) field))))))))))

(defn preview-transform-edit [state field input]
  (let [draft (:transform-edit state)
        draft (assoc-in draft [:fields field] input)]
    (preview-transform-draft state (if (= :artwork-size (:kind draft))
                                     (assoc draft :size-field field)
                                     (update draft :edited conj field)) field)))

(defn allow-transform-overlap [state allow?]
  (let [{:keys [kind base selection axis] :as draft} (:transform-edit state)
        draft (assoc draft :allow-overlap? allow?)]
    (if (= :reflect kind)
      (assoc state :transform-edit (assoc draft :preview (when allow?
                                                           (arrange/reflect base selection axis {:allow-overlap? true}))))
      (preview-transform-draft state draft (or (:size-field draft) (:error-field draft))))))

(defn begin-artwork-size [state [_ id :as item]]
  (let [state (cancel state)
        base (document state)
        object (get-in base item)
        [width height :as size] (artwork/dimensions object)]
    (if (every? #(and (js/Number.isFinite %) (pos? %)) size)
      (assoc state :transform-edit {:kind :artwork-size :id id :base base :selection (selected-item-scope state item) :preview base
                                   :focus-field :width :size-field :width :size size :ratio (/ width height)
                                   :fields {:width (display-size width) :height (display-size height)}}
             :tool :select :hover nil :message nil)
      (assoc state :message "This artwork has no measurable size"))))

(defn toggle-artwork-proportions [state]
  (update state :transform-edit
          (fn [{:keys [ratio size] :as draft}]
            (assoc draft :ratio (when-not ratio (apply / size))))))

(defn positionable-atom [document selection]
  (let [[[kind id] & more] (m/expand-selection document selection)]
    (when (and (= :nodes kind) (empty? more) (get-in document [:nodes id :pos])) id)))

(defn begin-transform-edit [state & [focus-field {:keys [items atom-id pivot-atom]}]]
  (let [state (cancel state)
        base (document state)
        selection (or items (:selection state))]
    (if (empty? selection) (assoc state :message "Select artwork to transform")
      (let [[x y :as center] (if-let [anchor (or atom-id pivot-atom)]
                              (get-in base [:nodes anchor :pos])
                              (arrange/placement-center base selection))
            display #(str (js/Number (.toFixed % 3)))]
        (assoc state :transform-edit {:kind :transform :base base :selection selection :preview base :atom-id atom-id
                                     :pivot-atom pivot-atom :focus-field (or focus-field :x) :center center :edited #{}
                                     :fields {:x (display x) :y (display y) :angle "0" :percent "100"}}
               :tool :select :hover nil)))))

(defn begin-atom-transform [state atom]
  (let [base (document state)
        selection (m/expand-selection base (:selection state))
        items (if (and (not= selection #{[:nodes atom]})
                       (contains? (m/selection-nodes base selection) atom))
                selection
                (m/expand-selection base (molecule-nodes base atom)))]
    (begin-transform-edit (assoc state :message nil) :angle {:items items :pivot-atom atom})))

(defn preview-spacing-edit [state value]
  (let [{:keys [base selection axis anchor allow-overlap?] :as draft} (:transform-edit state)
        draft (-> draft (assoc-in [:fields :gap] value)
                  (dissoc :preview :gap :guides :expanded-selection :blocked? :error :error-field :obstacles
                          :molecule-overlap :artwork-overlap :notice))]
    (try
      (let [gap (when-not (str/blank? value) (js/Number value))
            {:keys [document guides mechanism-error molecule-overlap artwork-overlap] :as result}
            (arrange/distribution base selection axis gap anchor {:allow-overlap? allow-overlap?})
            {:keys [arrow obstacles]} (ex-data mechanism-error)
            error (arrange/layout-error result)
            next (assoc state :transform-edit
                        (cond-> (assoc draft :preview document :gap (:gap result) :guides guides
                                             :expanded-selection (:selection result) :notice (reaction-spacing-message result)
                                             :molecule-overlap molecule-overlap :artwork-overlap artwork-overlap :obstacles obstacles)
                          error (assoc :blocked? true :error (.-message error))))]
        ;; Keep a manual pan or zoom. Automatic framing starts from the view
        ;; before spacing, so smaller gaps can return to that view.
        (if (or (nil? (:framed-view draft)) (= (:view state) (:framed-view draft)))
          (let [collision-atoms (into #{} cat (concat (:molecules molecule-overlap) (:molecules artwork-overlap)))
                moved (into #{} cat (concat (:moved molecule-overlap) (:moved artwork-overlap)))
                source (into (m/molecular-items base moved) (map #(vector :objects %)) (:moved-objects artwork-overlap))
                items (cond-> (into (:selection result) (map #(vector :objects %)) (:objects artwork-overlap))
                        arrow (conj [:objects arrow])
                        (seq collision-atoms) (into (m/molecular-items document collision-atoms)))
                bounds (arrange/arrangement-bounds document items base)
                original (when (seq source) (arrange/arrangement-bounds base source))]
            (frame-layout next :transform-edit
                          (v/points-box (into (v/box-corners bounds) cat (cond-> guides original (conj (v/box-corners original)))))))
          next))
      (catch :default error
        (unframe-layout (assoc state :transform-edit (assoc draft :error (.-message error) :error-field :gap))
                        :transform-edit)))))

(defn spacing-options [state changes]
  (preview-spacing-edit (update state :transform-edit merge changes) (get-in state [:transform-edit :fields :gap])))

(defn begin-spacing-edit [state axis]
  (let [state (cancel state)]
    (-> state
        (assoc :transform-edit {:kind :spacing :axis axis :anchor :start :base (document state) :selection (:selection state)}
               :tool :select :hover nil)
        (preview-spacing-edit ""))))

(defn apply-transform-edit [state]
  (let [{:keys [base preview selection expanded-selection kind atom-id notice blocked?]} (:transform-edit state)
        selection (or expanded-selection (when (and preview (= :artwork-size kind))
                                           (m/expand-selection preview selection)))]
    (cond
      (not= base (get-in state [:history :present])) (assoc (cancel state) :message "The drawing changed. Open Transform again.")
      (and preview (not blocked?)) (cond-> (assoc (commit state preview) :message (case kind
                                                               :spacing "Selection spaced"
                                                               :reflect "Selection reflected"
                                                               :artwork-size "Artwork resized"
                                                               (if atom-id "Atom positioned" "Selection transformed")))
                selection (assoc :selection selection)
                notice (assoc :reaction-spacing-message notice))
      :else state)))

(defn- duplicate-selection [state document selection offset]
  (if offset
    (take 2 (arrange/duplicate document selection offset))
    (arrange/duplicate-nearby document selection (placement-viewport state))))

(defn arrange-selection [state operation argument]
  (cond
    (empty? (:selection state)) (assoc state :message "Select fragments or drawing objects first")
    (= :transform operation) (begin-transform-edit state)
    (= :distribute operation) (begin-spacing-edit state argument)
    (= :align-to operation) (begin-alignment state)
    (= :align operation) (align-selection state argument)
    :else
    (try
      (let [doc (document state)
            selection (:selection state)
            [result selected reveal]
            (case operation
              :duplicate (duplicate-selection state doc selection argument)
              :group (take 2 (m/group-items doc selection))
              :ungroup (m/ungroup-items doc selection)
              :layer [(arrange/layer-artwork doc selection argument) selection]
              :reflect [(arrange/reflect doc selection argument) selection]
              (:rotate :scale) [(arrange/pivot-transform doc selection {:operation operation :value argument} nil) selection])
            message (case operation
                      :group "Selection grouped"
                      :ungroup (if (= (:group-opacity doc) (:group-opacity result))
                                 "Selection ungrouped"
                                 "Selection ungrouped · Removed group opacity")
                      :layer (if (= :front argument) "Artwork brought to front" "Artwork sent to back")
                      :reflect "Selection reflected"
                      :duplicate "Selection duplicated"
                      "Selection arranged")]
        (cond-> (assoc (commit state result) :selection selected :hover nil :message message)
          reveal (assoc :view (reveal-bounds (:view state) (:size state) reveal))))
      (catch :default error
        (let [{:keys [feature arrow obstacles]} (ex-data error)]
          (if (and (= :reflect operation) (= :mechanism-clearance feature) (seq obstacles))
            (assoc state :message nil :transform-edit
                   {:kind :reflect :base (document state) :selection (:selection state) :axis argument
                    :arrow arrow :obstacles obstacles :error (.-message error)})
            (assoc state :message (.-message error))))))))

(defn- selection-after-history [before after selection]
  (let [items (m/expand-selection before selection)]
    (if (and (= items (m/expand-selection after selection))
             (every? (fn [[kind id :as item]]
                       (when-let [restored (get-in after item)]
                         (case kind
                           :nodes (= (m/neighbours before id) (m/neighbours after id))
                           :bonds (= (:nodes restored) (get-in before (conj item :nodes)))
                           :objects (= (:kind restored) (get-in before (conj item :kind)))
                           false))) items))
      items #{})))

(defn- resume-history [{:keys [drawing-bookmarks history size] :as state} previous message]
  (let [from (drawing-start drawing-bookmarks (:history previous))
        to (drawing-start drawing-bookmarks history)]
    (if (= from to)
      (-> state
          (update :selection #(selection-after-history (get-in previous [:history :present]) (:present history) %))
          (assoc :message message))
      (let [{:keys [center zoom]} (get drawing-bookmarks to)]
        (-> state
            clear-drawing-transfers
            (assoc :selection #{})
            (update-in [:drawing-bookmarks from] merge (view-bookmark previous))
            (cond-> center (change-view (centered-view center zoom size) size))
            (assoc :message (str message
                                 (when (seq (:pending-imports state)) " · Import cancelled")
                                 (when (:pending-open previous) " · Open cancelled"))))))))

(defn history-step [state step message]
  (let [history (:history state)
        updated (step history)
        moved? (not (identical? history updated))
        cancel-formula? (and moved? (some :formula-draft (:pending-imports state)))
        next (-> (if (import-placement? state) (disarm-template state) (cancel state))
                 (dissoc :reaction-edit :bridge :reaction-spacing-message :ring-preview-paused?)
                 (assoc :history updated :hover nil))]
    (cond-> next
      cancel-formula? (update :pending-imports #(filterv (complement :formula-draft) %))
      moved? (resume-history state (cond-> message cancel-formula? (str " · Pending formula cancelled")))
      ;; Releasing the shortcut's modifiers can retarget a stationary brush.
      (and moved? (= :bond (:tool state))) (assoc :bond-preview-paused ::until-pointer-moves)
      (and moved? (= :arrow (:tool state))) (assoc :arrow-preview-paused? true)
      (= :arrow (:tool state)) repoint
      (= :ring-fill (:tool state)) (assoc :ring-preview-paused? true))))

(defn- pending-import-undo? [state]
  (when-let [request (peek (:pending-imports state))]
    (identical? (:before request) (get-in state [:history :present]))))

(defn undo-available? [state]
  (if-let [draft (:reaction-edit state)]
    (or (:destination-choice draft) (reaction-edit/undo-available? draft))
    (or (pending-arrow state) (pending-import-undo? state) (import-placement? state)
        (seq (get-in state [:history :past])))))

(defn undo [state]
  (cond
    (pending-arrow state) (cancel-pending-arrow state)
    (get-in state [:reaction-edit :destination-choice]) (finish-reaction-destination state nil)
    (:reaction-edit state) (reaction-history state reaction-edit/undo)
    (pending-import-undo? state)
    (let [requests (:pending-imports state)
          remaining (pop requests)]
      (cond-> (assoc (dissoc state :pending-imports) :message
                     (if (:formula-draft (peek requests)) "Formula placement cancelled" "Import cancelled"))
        (seq remaining) (assoc :pending-imports remaining)))
    (import-placement? state) (disarm-template state)
    :else (history-step state h/undo "Undone")))

(defn redo [state]
  (if (:reaction-edit state) (reaction-history state reaction-edit/redo)
    (history-step state h/redo "Redone")))

(defn active-selection [state]
  (if-let [hover (:hover state)] #{hover} (:selection state)))

(defn select-molecule [state target extend?]
  (let [doc (document state)]
    (if-let [picked (molecule-selection doc target)]
      (assoc (activate-tool state (if (= :lasso (:tool state)) :lasso :select))
             :selection (if extend? (selection/add-members doc (:selection state) picked) picked)
             :hover nil)
      (assoc state :message "Point at an atom or bond to select its molecule"))))

(defn- choose-chemical-items [state items message]
  (-> (activate-tool state (if (= :lasso (:tool state)) :lasso :select))
      (dissoc :symbol-selection :symbol-hover)
      (assoc :selection items :hover nil :message message)))

(defn select-item [state item]
  (let [items (groups/item-selection (:groups (document state)) item)]
    (choose-chemical-items (activate-tool state :select) items nil)))

(defn ring-selection-scopes [document face]
  (let [items-for (partial selection/ring-items document)
        seed (first face)
        ring (items-for face)
        molecule (molecule-nodes document seed)
        whole (into molecule (map #(vector :bonds %)) (m/bonds-in-selection document molecule))
        partial? #(not= whole %)
        partial-ring? (partial? ring)
        system (when partial-ring? (some->> (ring-fills/ring-system document seed) items-for))]
    {:ring ring
     :partial-ring? partial-ring?
     :system (when (and system (not= ring system) (partial? system)) system)}))

(defn select-ring-items [state items message]
  (assoc (choose-chemical-items state items message) :tool :select))

(defn apply-similar-selection [state]
  (let [{:keys [base matches reference]} (:similar-selection state)]
    (cond
      (not (identical? base (document state))) (cancel state)
      (seq matches)
      (let [amount (count matches)
            noun (if (= :nodes (first reference)) "atom" "bond")]
        (choose-chemical-items (dissoc state :similar-selection)
                               matches (str amount " matching " noun (when (< 1 amount) "s") " selected")))
      :else state)))

(defn select-all [state]
  (let [state (cancel state)]
    (choose-chemical-items state (m/all-items (document state)) nil)))

(defn invert-selection [state]
  (let [items (selection/invert-items (document state) (:selection state))]
    (choose-chemical-items state items (if (seq items) "Selection inverted" "Nothing outside the selection"))))

(defn select-reaction-artwork [state item scope extend?]
  (let [doc (document state)
        {:keys [route ambiguous?] :as scopes} (reactions/artwork-scopes doc item)]
    (if-let [steps (get scopes scope)]
      (let [picked (m/expand-selection doc (reactions/scoped-items doc steps))]
        (assoc state :selection (if extend? (into (:selection state) picked) picked)
                     :tool (if (= :lasso (:tool state)) :lasso :select)
                     :hover nil :message (if (= scope :route) "Reaction route selected" "Reaction step selected")))
      (cond ambiguous? (assoc state :message "This artwork belongs to several routes. Pick a reaction arrow to select one.")
            route (assoc state :message "Pick a reaction arrow to select a single step.")))))

(defn release-space [state]
  (let [{:keys [last drag-pan]} (:gesture state)]
    (if drag-pan
      (pointer-move (update state :gesture dissoc :drag-pan) last (:pointer-modifiers state))
      (let [select? (and (:space state)
                         (not-any? state [:space-panned? :gesture :alignment :branch-edit :reaction-edit :reaction-extension
                                         :alternative-edit]))
            scope (if (= :route (:space state)) :route :step)
            state (dissoc state :space :space-panned?)]
        (if select?
          (let [pointed (when-let [point (pointer-position state)]
                          (artwork-with-ring-interior state point (target state point)))
                [single & more] (:selection state)
                item (or pointed (when-not (seq more) single))
                molecule? (#{:nodes :bonds} (first item))]
            (or (when (or (= scope :route) (= :objects (first item)))
                  (select-reaction-artwork state item scope false))
                (when molecule? (select-molecule state item false))
                (assoc state :tool :select :message nil)))
          state)))))

(defn- erase-items [state items message]
  (-> state
      (assoc :message message :hover nil)
      (commit (construction/delete-items (document state) items {:prune-carbons? true}))))

(defn delete-pointed-item [state [kind :as item]]
  (if (and item (nil? (:gesture state)) (get-in (document state) item))
    (erase-items state #{item} (case kind :nodes "Atom deleted" :bonds "Bond deleted" "Artwork deleted"))
    state))

(defn delete-items
  ([{:keys [selection hover gesture] :as state}]
   (let [[kind id] hover
         doc (document state)
         node (get-in doc hover)]
     (if (and (nil? gesture) (empty? selection) (= :nodes kind)
              (seq (drawing/atom-runs doc id)) (atoms/labelled? node))
       (-> state
           (assoc :message "Label removed")
           (commit (-> (abbreviations/remove-shell doc id)
                       (m/edit-atom id (atoms/clear-label node)))))
       (delete-items state (if (seq selection) selection (active-selection state))))))
  ([state items]
   (if (and (seq items) (nil? (:gesture state)))
     (-> (erase-items state (m/expand-selection (document state) items)
                      (if (seq (:selection state)) "Selection deleted" "Artwork deleted"))
         (assoc :selection #{}))
     state)))

(defn cut-ready? [state]
  (and (seq (:selection state)) (not-any? state [:cut-request :agent-edit]) (not (editing? state))))

(defn begin-cut [state]
  (if (cut-ready? state)
    (assoc state :cut-request (select-keys state [:history :selection]) :message "Cutting selection…")
    state))

(defn finish-cut [state request copied? message]
  (if (identical? request (:cut-request state))
    (let [state (dissoc state :cut-request)]
      (cond
        (not copied?) (assoc state :message message)
        (and (cut-ready? state) (identical? (:history request) (:history state))
             (identical? (:selection request) (:selection state)))
        (assoc (delete-items state (:selection request)) :message message)
        :else (assoc state :message "Selection copied. The drawing or selection changed before the cut.")))
    state))

(defn caption-id [document [kind id]]
  (when (and (= kind :objects) (= :text (get-in document [:objects id :kind]))) id))

(defn math-id [document [kind id]]
  (when (and (= kind :objects) (= :math-formula (get-in document [:objects id :kind]))) id))

(defn begin-math-edit [state point id]
  (let [state (cancel state)
        base (document state)
        previous (get-in base [:objects id])]
    (assoc state :math-edit
           {:id (or id (m/next-id base)) :previous previous :base base
            :center (or (:center previous) point (view-center state))
            :tex (:tex previous "") :size (str (:point-size previous (:font-size (drawing/style base {}))))
            :colour (:drawing-colour state) :preview (when previous base)}
           :hover nil :message nil)))

(defn begin-math-at [state point]
  (begin-math-edit state point (math-id (document state) (target state point))))

(defn change-math [state field value token]
  (if-let [draft (:math-edit state)]
    (assoc state :math-edit (-> draft (assoc field value :pending token) (dissoc :error :finish-after-preview)))
    state))

(defn apply-math [state]
  (let [{:keys [base preview id pending error tex]} (:math-edit state)]
    (cond
      (not= base (get-in state [:history :present])) (assoc (cancel state) :message "The drawing changed. Open the formula again.")
      (or pending error (str/blank? tex) (nil? preview)) state
      :else (-> (commit state preview)
                (assoc :tool :select :selection (m/expand-selection preview (selected-item-scope state [:objects id]))
                       :hover nil :message "Formula applied")))))

(defn request-math-apply [state & [when-ready]]
  (if (get-in state [:math-edit :pending])
    (update-in state [:math-edit :finish-after-preview] #(or when-ready % :apply))
    (apply-math state)))

(defn finish-math-preview [state token formula error]
  (let [{:keys [pending base id finish-after-preview] :as draft} (:math-edit state)]
    (if (identical? token pending)
      (let [draft (cond-> (-> draft (assoc :error error) (dissoc :pending :finish-after-preview))
                    formula (assoc :preview (assoc-in base [:objects id] (math-artwork formula draft))))
            state (assoc state :math-edit draft)]
        (if finish-after-preview (apply-math state) state))
      (receive-import state token (if error {:error (str "Edit discarded. " error)} {:formula formula})))))

(defn selected-caption [state]
  (let [doc (document state)
        ids (keep #(caption-id doc %) (active-selection state))]
    (when (= 1 (count ids)) (first ids))))

(defn condition-target [document [kind id]]
  (when (= kind :objects) (reaction-geometry/condition-target document id)))

(defn- caption-condition-at [state point item]
  (let [doc (document state)
        direct (condition-target doc item)]
    (or (when (and point (or direct (nil? item)))
          (reaction-geometry/nearby-caption-target
           doc point (min (get-in doc [:style :bond-length]) (/ 26 (get-in state [:view :zoom]))) (:arrow direct)))
        direct)))

(defn caption-condition-hover [state]
  (when (and (= :text (:tool state)) (not (editing? state)) (not (get-in state [:pointer-modifiers :alt])))
    (caption-condition-at state (pointer-position state) (:hover state))))

(defn selected-reaction-attachments [document selection]
  (when (and (seq selection) (seq (:schemes document))
             (empty? (reaction-edit/selected-arrows document selection)))
    (let [items (m/expand-selection document selection)
          links (group-by #(if (get-in % [:entry :object]) :conditions :reagents)
                          (reaction-geometry/selected-condition-links document items))
          pluses (into #{} (keep (fn [[kind id :as item]]
                                   (when (and (= :objects kind) (reactions/plus-sign? (get-in document item))
                                              (seq (reactions/plus-links document id)))
                                     id))) items)]
      (assoc links :pluses pluses))))

(defn unlink-selected-reaction-artwork [state kind]
  (let [doc (document state)
        attachments (get (selected-reaction-attachments doc (:selection state)) kind)]
    (if (seq attachments)
      (let [unlinked (reaction-geometry/unlink-artwork doc kind attachments)
            single? (if (= :pluses kind) (= 1 (count attachments))
                        (= 1 (count (into #{} (map :entry) attachments))))]
        (assoc (commit state unlinked)
               :message (case kind
                          :conditions (if single? "Reaction condition unlinked" "Reaction conditions unlinked")
                          :reagents (if single? "Reaction reagent unlinked" "Reaction reagents unlinked")
                          :pluses (if single? "Plus sign unlinked" "Plus signs unlinked"))))
      state)))

(defn unlink-condition [state item]
  (let [doc (document state)
        caption (caption-id doc item)
        link (if caption (reaction-geometry/linked-caption doc caption)
                 (reaction-geometry/linked-reagent doc item))]
    (if link
      (assoc (commit state (reaction-geometry/remove-condition doc link))
             :message (if caption "Reaction condition unlinked" "Reaction reagent unlinked"))
      state)))

(defn unlink-plus [state id]
  (let [doc (document state)]
    (if (and (reactions/plus-sign? (get-in doc [:objects id])) (seq (reactions/plus-links doc id)))
      (assoc (commit state (reactions/unlink-plus doc id)) :message "Plus sign unlinked")
      state)))

(defn unlink-reaction-step [state arrow]
  (let [doc (document state)]
    (if-let [updated (reactions/unlink-step doc arrow)]
      (assoc (commit state updated)
             :message (if (> (count (:schemes updated)) (count (:schemes doc)))
                        "Reaction step unlinked · Route split"
                        "Reaction step unlinked"))
      state)))

(defn- position-caption [base id caption {:keys [arrow side original-side contact] :as condition}]
  (cond
    (nil? condition) caption
    (= side original-side) (reaction-geometry/refit-caption base id caption condition)
    :else (reaction-geometry/place-condition base arrow side caption id contact)))

(defn- open-caption [state base position id condition]
  (let [condition-caption? (or (some? condition) (some? (:reaction-edit state))
                               (and id (reactions/condition-caption? base id)))
        fresh (cond-> {:kind :text :pos position :text ""}
                condition (assoc :text-anchor "middle"))
        caption (get-in base [:objects id] (with-drawing-colour state fresh))
        runs (captions/editing-runs caption)
        style (drawing/style base caption)
        anchor (:text-anchor caption "start")
        caret (if (and id position)
                (let [pos (:pos caption)]
                  (typography/caret-offset style anchor runs pos
                                           (typography/caption-point pos (- (:rotation caption 0)) position) caption))
                (count (captions/text runs)))
        range [caret caret]
        formula? (or (nil? id) (formula-text/format-by-default? caption))]
    (assoc state :text-edit {:base base :caption caption :id (or id (m/next-id base)) :existing? (some? id)
                             :runs runs :initial-runs runs :anchor anchor :formula? formula?
                             :text-history (h/create {:runs runs :formula? formula? :range range})
                             :range range :restore-range {:range range}
                             :condition condition :condition-caption? condition-caption?
                             :positioned (if id caption (position-caption base nil caption condition))})))

(defn begin-caption
  ([state position id] (begin-caption state position id nil))
  ([state position id condition]
   (let [ready (cancel state)
         base (document ready)
         condition (or condition (when id (reaction-geometry/editable-condition base id)))]
     (open-caption ready base position id condition))))

(defn begin-reaction-caption [state]
  (if-let [condition (reaction-edit/caption-target (:reaction-edit state))]
    (-> (open-caption state (document state) nil nil condition)
        (assoc-in [:text-edit :reaction-caption?] true))
    state))

(defn reaction-caption-at [state point]
  (when (and point (not (get-in state [:reaction-edit :destination-choice])))
    (reaction-condition-id (:reaction-edit state) (target state point true))))

(defn edit-reaction-caption [state id point]
  (let [draft (:reaction-edit state)]
    (if (reaction-edit/condition-caption? draft id)
      (let [base (document state)
            condition (reaction-edit/caption-placement draft base id)]
        (-> (open-caption state base point id condition)
            (assoc-in [:text-edit :reaction-caption?] true)))
      state)))

(defn begin-selected-condition [state]
  (let [[item & other] (:selection state)]
    (if-let [condition (when-not other (condition-target (document state) item))]
      (begin-caption state nil nil condition)
      state)))

(defn preview-caption [state runs anchor]
  (let [{:keys [base caption id existing? initial-runs size-input size-basis condition formula? spacing-input wrap-input reaction-caption?]
         :as draft} (:text-edit state)
        inherit-size? (= "" size-input)
        size (js/Number size-input)
        sized? (and (js/Number.isFinite size) (pos? size))
        resized? (and sized? (not= size-basis size))
        spacing (if (string? spacing-input) (js/Number spacing-input) spacing-input)
        spacing-valid? (captions/line-spacing? spacing)
        wrap-width (when-not (= "" wrap-input) (js/Number (or wrap-input js/NaN)))
        wrap-valid? (or (not (contains? draft :wrap-input)) (nil? wrap-width) (captions/wrap-width? wrap-width))
        value (captions/text runs)
        blank? (str/blank? value)
        definition (m/alternative-definition base [:objects id])
        remove? (and existing? blank? (nil? definition))
        caption (cond-> caption
                  (not= runs initial-runs) (captions/with-runs runs)
                  (or (contains? caption :formula-format?) (not formula?)
                      (some :auto-script? runs)) (assoc :formula-format? formula?)
                  (not= anchor (:text-anchor caption "start")) (assoc :text-anchor anchor)
                  (and inherit-size? (contains? (:style caption) :font-size)) (update :style dissoc :font-size)
                  (and inherit-size? (some :size runs))
                  (captions/with-runs (captions/compact (map #(dissoc % :size) runs)))
                  resized? (captions/scale-type (:font-size (drawing/style base caption)) (/ size size-basis))
                  (or resized? (and inherit-size? (contains? (:style caption) :font-size))) (dissoc :wrap-breaks)
                  (and (contains? draft :wrap-input) wrap-valid?
                       (captions/wrap-width-change? caption wrap-width))
                  (captions/with-wrap-width wrap-width)
                  (and (contains? draft :spacing-input) spacing-valid?) (captions/with-line-spacing spacing))
        {:keys [step side original-side entry]} condition
        object (cond
                 blank? (if existing? caption (position-caption base nil caption condition))
                 (and (not existing?) (nil? condition) (nil? (:runs caption)) (= "start" anchor) (= "+" (str/trim value)))
                 (with-drawing-colour state (m/plus-mark base (:pos caption)))
                 :else (position-caption base (when existing? id) caption condition))
        preview (cond
                  remove? (m/delete-selection base #{[:objects id]})
                  (not blank?)
                  (cond-> (if definition (alternatives/update-title base definition object)
                              (reactions/replace-caption base id object))
                    (and condition (not existing?) (not reaction-caption?)) (reaction-geometry/add-caption-condition condition id)
                    (and original-side (not= side original-side) (not reaction-caption?))
                    (-> (update-in (conj step original-side) #(filterv (partial not= entry) %))
                        (update-in (conj step side) (fnil conj []) entry))))]
    (update state :text-edit assoc :runs runs :anchor anchor :remove? remove?
            :error (cond (and definition blank?) "Enter a name for the R-group"
                         (and (contains? draft :size-input) (not (or inherit-size? sized?))) "Enter a positive text size"
                         (not spacing-valid?) "Enter line spacing from 0.1 to 1638.35 pt"
                         (not wrap-valid?) "Enter a whole wrap width from 1 to 32767 pt")
            :preview preview :positioned (if condition object caption))))

(defn change-caption-size [state value]
  (let [{:keys [runs anchor size-basis base caption]} (:text-edit state)
        basis (or size-basis (some :size runs) (:font-size (drawing/style base caption)))]
    (preview-caption (update state :text-edit assoc :size-input value :size-basis basis) runs anchor)))

(defn change-caption-spacing [state value]
  (let [{:keys [runs anchor base positioned]} (:text-edit state)
        input (if (= :fixed value)
                (let [style (drawing/style base positioned)
                      height (:line-height (typography/layout style (captions/editing-runs positioned) positioned))]
                  (str (/ (js/Math.round (* 20 height)) 20)))
                value)]
    (preview-caption (assoc-in state [:text-edit :spacing-input] input) runs anchor)))

(defn change-caption-wrap [state value]
  (let [{:keys [runs anchor]} (:text-edit state)]
    (preview-caption (assoc-in state [:text-edit :wrap-input] value) runs anchor)))

(defn change-caption-anchor [state anchor]
  (preview-caption state (get-in state [:text-edit :runs]) anchor))

(defn change-condition-side [state side]
  (let [{:keys [runs anchor]} (:text-edit state)]
    (preview-caption (assoc-in state [:text-edit :condition :side] side) runs anchor)))

(defn- change-caption-runs [state runs formula? & [{:keys [before after]}]]
  (let [runs (if formula? (formula-text/format-runs runs) (formula-text/clear-automatic runs))
        content {:runs runs :formula? formula?}]
    (-> state
        (update :text-edit (fn [{:keys [text-history range] :as draft}]
                             (let [after (or after range)
                                   history (if (= content (dissoc (:present text-history) :range))
                                             text-history
                                             (h/commit (assoc-in text-history [:present :range] (or before range))
                                                       (assoc content :range after)))]
                               (assoc draft :formula? formula? :text-history history :range after))))
        (preview-caption runs (get-in state [:text-edit :anchor])))))

(defn change-caption-text [state value & [edit]]
  (if-let [{:keys [runs initial-runs formula? typing-style]} (:text-edit state)]
    (let [runs (if-let [style (when (empty? runs) (first initial-runs))]
                 [(assoc style :text "")] runs)]
      (change-caption-runs state (captions/change-text runs value typing-style edit) formula? edit))
    state))

(defn- apply-caption-runs [state runs before after]
  (-> state
      (update :text-edit dissoc :typing-style)
      (change-caption-runs runs (get-in state [:text-edit :formula?]) {:before before :after after})
      (assoc-in [:text-edit :restore-range] {:range after})))

(defn replace-caption-range [state [anchor focus :as range] replacement]
  (let [runs (get-in state [:text-edit :runs])
        caret (+ (min anchor focus) (count (captions/text replacement)))]
    (apply-caption-runs state (captions/replace-range runs range replacement) range [caret caret])))

(defn drag-caption-range [state [anchor focus :as range] target copy?]
  (let [runs (get-in state [:text-edit :runs])
        start (min anchor focus)
        end (max anchor focus)
        length (- end start)]
    (if (or (zero? length) (and (not copy?) (<= start target end)))
      state
      (let [selected (captions/selected-runs runs range)
            remaining (if copy? runs (captions/replace-range runs range []))
            destination (if (and (not copy?) (> target end)) (- target length) target)
            result (captions/replace-range remaining [destination destination] selected)]
        (apply-caption-runs state result range [destination (+ destination length)])))))

(defn track-caption-drag [state range]
  (if-let [draft (:text-edit state)]
    (assoc state :text-edit (if range
                              (assoc draft :drag {:range range :runs (:runs draft)})
                              (dissoc draft :drag)))
    state))

(defn caption-drop-target [state point copy?]
  (let [{:keys [id runs base drag error reaction-caption?]} (:text-edit state)
        doc (document state)
        destination (when (and point drag (not (or error reaction-caption?)) (= runs (:runs drag))
                               (= base (get-in state [:history :present])))
                      (caption-id doc (target state point)))
        caption (get-in doc [:objects destination])]
    (when (and destination (not= id destination) (not (:overall-charge? caption))
               (not (reactions/plus-sign? caption))
               (or copy? (not (m/alternative-definition base [:objects id]))
                   (not (str/blank? (captions/text (captions/replace-range runs (:range drag) []))))))
      (let [{:keys [pos rotation text-anchor] :or {rotation 0 text-anchor "start"}} caption
            style (drawing/style doc caption)
            {:keys [offset baseline]} (typography/caret-at style text-anchor (captions/editing-runs caption) pos
                                                          (typography/caption-point pos (- rotation) point) caption)
            size (:font-size style)
            caret (mapv (fn [dy] (typography/caption-point pos rotation (v/translate baseline [0 (* size dy)])))
                        [-0.85 0.25])]
        {:id destination :offset offset :caret caret}))))

(defn- keep-run-style [source-style target-style run]
  (reduce (fn [run [run-key style-key]]
            (let [value (get source-style style-key)]
              (if (and value (not (contains? run run-key)) (not= value (get target-style style-key)))
                (assoc run run-key value)
                run)))
          (dissoc (captions/chemical-charge-glyph run) :auto-script?)
          [[:font :font] [:size :font-size] [:color :color]]))

(defn drop-caption-range [state destination offset copy?]
  (let [{:keys [base runs anchor positioned drag formula?]} (:text-edit state)
        range (:range drag)
        selected (captions/selected-runs (captions/editing-runs positioned) range)
        remaining (if copy? runs
                      (cond-> (captions/replace-range runs range [])
                        formula? formula-text/format-runs))
        edited (preview-caption state remaining anchor)
        doc (or (get-in edited [:text-edit :preview]) base)
        caption (get-in doc [:objects destination])
        inserted (map (partial keep-run-style (drawing/style base positioned) (drawing/style doc caption)) selected)
        in-range (captions/replace-range (captions/editing-runs caption) [offset offset] inserted)
        updated (captions/with-runs caption in-range)
        condition (reaction-geometry/editable-condition doc destination)
        updated (position-caption doc destination updated condition)
        definition (m/alternative-definition doc [:objects destination])
        doc (if definition (alternatives/update-title doc definition updated)
                (reactions/replace-caption doc destination updated))]
    (-> state (commit doc)
        (assoc :selection (m/expand-selection doc #{[:objects destination]}) :hover nil
               :message (if copy? "Text copied between captions" "Text moved between captions")))))

(defn reset-caption-typing [state]
  (update state :text-edit dissoc :typing-style))

(defn change-caption-range [state range]
  (cond-> (assoc-in state [:text-edit :range] range)
    (not= (first range) (second range)) (update :text-edit dissoc :typing-style)))

(defn format-caption [state [anchor focus :as range] face]
  (let [{:keys [runs typing-style]} (:text-edit state)
        start (min anchor focus) end (max anchor focus)]
    (if (= start end)
      (let [script? (= (captions/face-mask face) 96)
            typing-runs (if script? runs (formula-text/clear-automatic runs))
            bits (captions/toggled-face (:face typing-style (captions/face-at typing-runs start end)) face)]
        (update state :text-edit assoc :range range :typing-style
                (cond-> (assoc typing-style :face bits) script? (assoc :manual-script? true))))
      (apply-caption-runs state (captions/toggle-face runs start end face true) range range))))

(defn style-caption [state [anchor focus :as range] properties]
  (if (= anchor focus)
    (update state :text-edit #(-> % (assoc :range range) (update :typing-style merge properties)))
    (apply-caption-runs state (captions/style-range (get-in state [:text-edit :runs]) range properties) range range)))

(defn toggle-caption-formulas [state]
  (let [{:keys [runs formula?]} (:text-edit state)]
    (change-caption-runs state runs (not formula?))))

(defn caption-history [state redo?]
  (let [previous (get-in state [:text-edit :text-history])
        history ((if redo? h/redo h/undo) previous)
        {:keys [runs formula? range] :as snapshot} (:present history)
        anchor (get-in state [:text-edit :anchor])]
    (if (identical? history previous) state
      (-> state
          (update :text-edit #(-> % (assoc :text-history history :formula? formula?
                                           :range range :restore-range snapshot) (dissoc :typing-style)))
          (preview-caption runs anchor)))))

(defn interpretable-caption [{:keys [base id condition-caption? positioned runs error]}]
  (when-not (or condition-caption? error (m/alternative-definition base [:objects id])
                (not= (str/trim (captions/text runs)) (captions/text runs)))
    (formula-text/interpreted-label (captions/text runs))))

(defn interpret-caption [state]
  (let [{:keys [base positioned id existing?] :as draft} (:text-edit state)]
    (if-let [node (interpretable-caption draft)]
      (let [runs (formula-text/format-runs (captions/runs positioned))
            style (drawing/style base positioned)
            anchor (:text-anchor positioned "start")
            layout (typography/layout style runs)
            group (:abbreviation node)
            element (get-in group [:nodes (:attachment group) :elem] (:elem node :C))
            {:keys [x y ascent]} (typography/attachment style layout (name element) false)
            [px py] (:pos positioned)
            pos [(+ px x (typography/anchor-offset layout anchor 0)) (+ py y (- (/ ascent 2)))]
            drawing (if existing? (m/delete-selection base #{[:objects id]}) base)
            [drawing atom] (m/add-atom drawing pos
                                       (assoc node :label-runs runs :label-pos [px py]
                                              :label-anchor (keyword anchor) :style (:style positioned)))]
        (assoc (commit state drawing) :selection #{[:nodes atom]} :hover nil :tool :select :message "Chemical label placed"))
      state)))

(defn apply-caption [state]
  (let [{:keys [base id preview positioned existing? remove? runs error condition reaction-caption? selection]} (:text-edit state)
        committed (get-in state [:history :present])]
    (cond
      (not= (if reaction-caption? (get-in state [:reaction-edit :base]) base) committed)
      (assoc (cancel state) :message "The drawing changed. Start the caption again.")
      (or error (and (not remove?) (str/blank? (captions/text runs)))) state
      reaction-caption?
      (let [ready (dissoc state :text-edit)]
        (cond
          remove? (change-reaction ready reaction-edit/remove-caption id)
          (nil? preview) ready
          existing? (change-reaction ready reaction-edit/update-caption id condition positioned)
          :else (change-reaction ready reaction-edit/add-caption id condition positioned)))
      :else
      (let [updated (or preview base)
            item [:objects id]
            selection (if remove? (disj (or selection #{}) item) (conj (or selection #{}) item))]
        (-> state (commit updated)
            (assoc :selection (m/expand-selection updated selection) :hover nil
                   :message (cond remove? "Caption removed" existing? "Caption updated"
                                  condition "Reaction condition placed" :else "Caption placed")))))))

(defn stereo-atom [document [kind id]]
  (case kind :nodes id :bonds (m/wedged-atom (get-in document [:bonds id])) nil))

(defn stereocentre-target [document item]
  (let [center (stereo-atom document item)]
    (when (and center (or (m/tetrahedral-order document center)
                          (seq (m/stereocentre-bonds document center)))) center)))

(defn stereo-selection [state]
  (let [doc (document state)
        items (m/expand-selection doc (or (not-empty (:selection state)) (active-selection state)))
        centres (into #{} (keep #(stereo-atom doc %)) items)]
    (into #{} (filter centres) (m/stereo-targets doc items))))

(defn begin-stereo-edit [state & [explicit-ids]]
  (let [ids (or explicit-ids (stereo-selection state))
        state (cancel state)
        base (document state)
        groups (set (map #(get-in base [:nodes % :stereo-group]) ids))
        [kind number :as group] (when (= 1 (count groups)) (first groups))]
    (if (seq ids)
      (assoc state :stereo-edit {:base base :ids ids :initial-group group
                                 :kind (if (= 1 (count groups)) (or kind :none) :keep)
                                 :number (str number) :visibility :keep :preview base})
      (assoc state :message "Select a stereocentre with a wedge or hashed wedge"))))

(defn stereo-group-shortcut [state]
  (let [selected (stereo-selection state)
        pointed (some->> (pointer-position state) (hover-target state) (stereocentre-target (document state)))]
    (begin-stereo-edit state (if (and pointed (not (selected pointed))) #{pointed} selected))))

(defn change-stereo-kind [state kind]
  (let [[initial-kind number] (get-in state [:stereo-edit :initial-group])]
    (update state :stereo-edit assoc :kind kind :number (if (= kind initial-kind) (str number) ""))))

(defn stereo-changes [{:keys [base kind number visibility]}]
  (let [group (case kind
                :keep nil
                :none "none"
                :absolute "abs"
                (let [used (m/stereo-group-keys base)
                      number (if (str/blank? number)
                               (or (first (remove #(used [kind %]) (range 1 65536)))
                                   (throw (ex-info "All stereo group numbers of this type are in use" {})))
                               number)]
                  (m/stereo-group-label [kind number])))]
    (cond-> {}
      group (assoc :group group)
      (not= visibility :keep) (assoc :show-label (= visibility :show)))))

(defn apply-stereo-result [state draft updated]
  (if (= draft (:stereo-edit state))
    (if (= (:base draft) (get-in state [:history :present]))
      (-> state (commit updated) (assoc :message "Stereo groups updated"))
      (assoc (dissoc state :stereo-edit) :message "The drawing changed. Open Stereo groups again."))
    state))

(defn apply-stereo-preview [state]
  (let [{:keys [pending preview] :as draft} (:stereo-edit state)]
    (cond
      pending (assoc-in state [:stereo-edit :apply?] true)
      preview (apply-stereo-result state draft preview)
      :else state)))

(defn finish-stereo-preview [state token document error]
  (let [{:keys [pending apply?] :as draft} (:stereo-edit state)]
    (if (identical? token pending)
      (if (and document apply?)
        (apply-stereo-result state draft document)
        (assoc state :stereo-edit (cond-> (dissoc draft :pending :apply? :preview :error)
                                   document (assoc :preview document)
                                   error (assoc :error error))))
      state)))

(defn- check-condensable-labels [document selection]
  (let [nodes (map #(get-in document [:nodes %]) (m/selection-nodes document selection))]
    (when (some #(not (or (:abbreviation %) (abbreviations/r-group? %) (atoms/simple-label? %))) nodes)
      (throw (ex-info "Assign chemical identities to display-only labels before condensing" {})))))

(defn condensation-available? [document items]
  (when (and (every? (fn [[kind]] (#{:nodes :bonds} kind)) items)
             (next (filter (fn [[kind]] (= :nodes kind)) items)))
    (try
      (check-condensable-labels document items)
      (boolean (abbreviations/fragment-selection document items nil))
      (catch :default _ false))))

(defn condense-selection [document selection label root]
  (check-condensable-labels document selection)
  (let [[result id] (abbreviations/condense document selection label root)]
    [(drawing/space-abbreviation (check-abbreviation-clearance result id) id) id]))

(defn preview-condensation [state label]
  (let [{:keys [base selection] :as draft} (:condense-edit state)
        draft (-> draft (assoc :label label) (dissoc :preview :error :spacing))]
    (try
      (let [[condensed id] (condense-selection base selection (if (str/blank? label) "R" label) nil)
            {:keys [document spacing]} (prepare-edit base condensed)]
        (assoc state :condense-edit (assoc draft :preview document :id id :spacing spacing
                                               :placement (drawing/label-layout document id))))
      (catch :default error (assoc state :condense-edit (assoc draft :error (.-message error)))))))

(defn begin-condensation [state]
  (let [state (cancel state)
        base (document state)
        selection (:selection state)
        ids (m/selection-nodes base selection)
        node (when (= 1 (count ids)) (get-in base [:nodes (first ids)]))
        label (if (:abbreviation node) (:label node) "")
        draft (assoc state :condense-edit {:base base :selection selection} :message nil :tool :select :hover nil)
        edited (preview-condensation draft label)]
    (if-let [error (get-in edited [:condense-edit :error])]
      (assoc state :message error)
      edited)))

(defn apply-condensation [state]
  (let [{:keys [base preview id label spacing]} (:condense-edit state)]
    (cond
      (not= base (get-in state [:history :present]))
      (assoc (dissoc state :condense-edit) :message "The drawing changed. Select the fragment again.")
      (and preview (not (str/blank? label)))
      (-> state (record-document preview spacing)
          (assoc :selection #{[:nodes id]} :hover nil :tool :select :message (str "Condensed as " (str/trim label))))
      :else state)))

(defn expand-abbreviations [state & [items]]
  (let [base (document state)
        items (or items (:selection state))
        ids (abbreviations/expandable-ids base items)]
    (if (seq ids)
      (try
        (let [draft (reduce abbreviations/expand base ids)
              {:keys [document spacing removed-maps?]} (prepare-edit base draft)
              expansion {:items (into items (set/difference (m/all-items document) (m/all-items base)))
                         :spacing spacing :removed-maps? removed-maps?}]
          (if-let [obstacles (arrange/expansion-obstacles base document)]
            (assoc (cancel state) :hover nil :message nil
                   :structure-preview {:base base :selection (:selection state) :anchor-items items
                                       :title "Expand abbreviation" :apply-label "Expand"
                                       :preview document :expansion expansion :obstacles obstacles
                                       :summary (str "Expansion would overlap " (arrange/branch-obstruction obstacles))})
            (record-expansion state document expansion)))
        (catch :default error (assoc state :message (.-message error))))
      (assoc state :message "Select an expandable abbreviation first"))))

(defn expand-abbreviation-at-pointer [state]
  (let [pointed (some->> (pointer-position state) (target state))]
    (expand-abbreviations state (when (and (= :nodes (first pointed))
                                           (get-in (document state) (conj pointed :abbreviation))
                                           (not (contains? (:selection state) pointed)))
                                  #{pointed}))))

(defn- update-selected-atoms [state edit-atom]
  (let [ids (keep (fn [[kind id]] (when (= :nodes kind) id)) (active-selection state))]
    (if (seq ids)
      (try
        (commit state (m/retain-warnings (reduce edit-atom (document state) ids)))
        (catch :default error (assoc state :message (.-message error))))
      state)))

(defn change-atoms [state f]
  (update-selected-atoms state (fn [doc id] (m/edit-atom doc id (f (get-in doc [:nodes id]))))))

(defn set-element [state element & [position]]
  (if (and position (empty? (active-selection state)))
    (let [[document id] (m/add-atom (document state) position (with-drawing-colour state {:elem element}))]
      (-> state (commit document) (assoc :selection #{[:nodes id]} :hover nil)))
    (change-atoms state #(atoms/choose-element % element))))

(defn set-atom-key-element [state item element]
  (let [state (assoc state :hover item)]
    (case element
      :C (change-atoms state #(atoms/update-node % {:elem :C :label nil :label-visibility :show}))
      (:H :D) (change-atoms state #(atoms/update-node % {:elem :H :label nil :isotope (when (= element :D) 2)}))
      (set-element state element))))

(defn bracket-shortcut-item [state]
  (let [doc (document state)
        bracket? #(= :bracket (:kind (get-in doc %)))
        hover (:hover state)]
    (if (bracket? hover) hover
      (let [pointed (some->> (pointer-position state) (hover-target state))]
        (or (when-let [id (:bracket (:symbol-hover state))] [:objects id])
            (when (bracket? pointed) pointed)
            (when-not pointed
              (when-let [id (:bracket (selected-symbol state))] [:objects id])))))))

(defn adjust-charge [state delta & [circled? bracket-item]]
  (let [doc (document state)
        ids (brackets/annotation-targets doc (if bracket-item #{bracket-item} (active-selection state)))]
    (if (seq ids)
      (commit state (reduce #(brackets/adjust-charge %1 %2 delta) doc ids))
      (update-selected-atoms state #(annotations/adjust-charge %1 %2 delta circled?)))))

(defn charge-notation-targets [state]
  (let [document (document state)
        mark (selected-symbol state)
        ids (if (symbols/charge-signs (:symbol mark)) [(:atom mark)]
                (m/selection-nodes document (:selection state)))]
    (filterv #(= 1 (abs (get-in document [:nodes % :charge] 0))) ids)))

(defn toggle-charge-notation [state]
  (let [document (document state)
        ids (charge-notation-targets state)
        picked (selected-symbol state)
        circled? (not-every? #(annotations/circled-charge? (get-in document [:nodes %])) ids)]
    (if (seq ids)
      (let [updated (reduce #(annotations/set-charge-notation %1 %2 circled?) document ids)
            replacement (when (symbols/charge-signs (:symbol picked))
                          (let [atom (:atom picked)
                                symbol (symbols/unit-charge-symbol (get-in updated [:nodes atom :charge]) circled?)]
                            (annotations/resolve-mark updated {:atom atom :symbol symbol})))]
        (cond-> (assoc (commit state updated) :hover nil)
          replacement (assoc :symbol-selection replacement)
          (and (nil? replacement) (empty? (:selection state))) (assoc :selection (set (map #(vector :nodes %) ids)))))
      state)))

(defn toggle-transition-state [state & [bracket-item]]
  (let [doc (document state)
        ids (brackets/annotation-targets doc (if bracket-item #{bracket-item} (active-selection state)))]
    (if (seq ids) (annotate-brackets state ids :double-dagger)
      (assoc state :message "Select or point at a bracket"))))

(defn cycle-radical [state]
  (update-selected-atoms state
                         (fn [doc id]
                           (m/edit-atom doc id (atoms/cycle-radical doc id)))))

(defn selected-label-atoms [state]
  (m/selection-nodes (document state) (:selection state)))

(defn begin-atom-labels [state & [atom-ids]]
  (let [base (document state)
        ids (or atom-ids (selected-label-atoms state))
        element (isotope-element base ids)
        masses (set (map (fn [id]
                           (let [{:keys [isotope mass-difference]} (get-in base [:nodes id])]
                             (or isotope (when mass-difference :relative))))
                         ids))
        mass-hint (if (< 1 (count masses)) "Mixed masses"
                    (case (first masses)
                      nil "Natural" :relative "Relative mass" (str "Current: " (first masses))))]
    (if (< 1 (count ids))
      (assoc (cancel state) :hover nil :message nil :structure-preview
             {:base base :selection (:selection state) :title "Edit selected atoms" :apply-label "Apply"
              :atom-labels {:ids ids :element element :mass-hint mass-hint :fields {}}})
      state)))

(defn change-atom-labels [state field value]
  (let [{:keys [base atom-labels]} (:structure-preview state)
        {:keys [ids fields]} atom-labels
        fields (cond-> (assoc fields field value) (= field :elem) (dissoc :isotope))
        state (-> state
                  (assoc-in [:structure-preview :atom-labels :fields] fields)
                  (update :structure-preview dissoc :before? :error :preview :summary :preview-label :reaction-spacing-message))
        {:keys [elem isotope alignment charge radical hydrogens]} fields]
    (try
      (let [mass (when-not (str/blank? isotope) (atoms/integer isotope 0 65535 "Isotope mass"))
            properties (cond-> (atoms/typography-properties fields)
                         (not (str/blank? elem)) (assoc :elem (keyword elem))
                         (some? mass) (assoc :isotope (when (pos? mass) mass))
                         (not (str/blank? charge)) (assoc :charge (atoms/integer charge -128 127 "Charge"))
                         (not (str/blank? radical)) (assoc :radical (atoms/integer radical 0 3 "Radical type"))
                         (not (str/blank? hydrogens)) (assoc :hydrogen-count (when-not (= "auto" hydrogens)
                                                                              (atoms/integer hydrogens 0 14 "Hydrogen count")))
                         (not (str/blank? alignment)) (assoc :label-alignment (when-not (= alignment "auto")
                                                                             (keyword alignment))))
            updated (edit-atom-labels base ids properties)
            mapped (reactions/retain-compatible-atom-maps updated base)]
        (if (= base mapped) state
          (let [maps-removed? (not= (:schemes updated) (:schemes mapped))]
            (-> (preview-structure state (reflow-annotations base mapped {:require-bond-clearance? true})
                                   (str "Updated " (count ids) " atoms"
                                        (when maps-removed? " · Removed incompatible atom maps")))
                (assoc-in [:structure-preview :preview-label]
                          (str "Previewing " (count ids) " atoms"
                               (when maps-removed? " · Removes incompatible atom maps")))))))
      (catch :default error (assoc-in state [:structure-preview :error] (.-message error))))))

(defn begin-atom-edit [state position & [rename?]]
  (let [base (document state) ids (m/selection-nodes base (active-selection state))
        id (when (= 1 (count ids)) (first ids))
        node (get-in base [:nodes id] {:elem :C})
        abbreviation? (boolean (:abbreviation node))
        linker (when (and abbreviation? (not rename?)) (abbreviations/formula-linker base id))
        fields (cond-> (atoms/fields node) abbreviation? (assoc :label (or (:label linker) (:label node))))
        [preview result-id] (if id [base id] (m/add-atom base position (with-drawing-colour state {:elem :C})))]
    (if (> (count ids) 1) (assoc state :message "Select one atom to edit its label; +/− edits selected charges")
      (assoc (cancel state) :atom-edit {:base base :id id :position position :fields fields :initial fields
                                      :preview preview :result-id result-id :abbreviation? abbreviation?
                                      :formula-linker? (boolean linker) :label-runs (atoms/literal-label-runs node)}))))

(defn atom-input-value [{:keys [fields abbreviation? replacement? typed-label?]} node]
  ;; Property edits display the validated formula while the typed label remains the valence input.
  (if (contains? fields :mol-alias)
    (:mol-alias fields)
    (or (when-not (or abbreviation? replacement? typed-label?)
          (atoms/editable-formula node))
        (:label fields))))

(defn begin-group-replacement [state id]
  (let [base (document state)]
    (if (abbreviations/replaceable? base id)
      (-> state
          (assoc :hover [:nodes id])
          (begin-atom-edit (get-in base [:nodes id :pos]))
          (update :atom-edit assoc :replacement? true :abbreviation? false))
      (assoc state :message "Choose an abbreviation with a single attachment"))))

(defn begin-text-at [state point modifiers]
  (if (:alt modifiers)
    (begin-caption state point nil)
    (let [[kind :as item] (text-target state point)
          doc (document state)]
      (if-let [id (math-id doc item)]
        (begin-math-edit state point id)
        (if (= kind :nodes)
          (begin-atom-edit (assoc state :hover item) point)
          (begin-caption state point (caption-id doc item) (caption-condition-at state point item)))))))

(defn text-shortcut [state]
  (let [point (pointer-position state)
        item (when point (text-target state point))
        armed (activate-tool state :text)
        doc (document state)
        condition (caption-condition-at state point item)
        formula (math-id doc item)]
    (cond
      (= :nodes (first item)) (begin-atom-edit (assoc armed :hover item) point)
      formula (begin-math-edit armed point formula)
      (or condition (caption-id doc item)) (begin-caption armed point (caption-id doc item) condition)
      :else armed)))

(def atom-field-properties
  {:label (into atoms/chemical-keys [:label :generic-nickname])
   :mol-alias [:mol-alias]
   :charge [:charge] :isotope [:isotope] :radical [:radical] :hydrogens [:hydrogen-count]
   :atom-number [:atom-number :atom-number-hidden?] :show-atom-number [:atom-number-hidden?]
   :ring-bond-count [:ring-bond-count]
   :unsaturation [:unsaturation]
   :substitution-count [:substitution-count]
   :hydrogen-query [:hydrogen-query]
   :visibility [:label-visibility] :alignment [:label-alignment] :show-hydrogens [:hide-hydrogens?]})

(defn- atom-draft-properties [{:keys [base id fields initial edited-fields replacement?]}]
  (let [source (get-in base [:nodes id])
        original-query (:element-list source)
        parsed (cond-> (atoms/properties fields (when-not replacement? source))
                 (and original-query (= (:label fields) (:label initial)))
                 (assoc :element-list original-query)
                 (contains? fields :mol-alias)
                 (assoc :mol-alias (atoms/mol-alias (when-not (str/blank? (:mol-alias fields)) (:mol-alias fields)))))
        changed (into (set/intersection edited-fields #{:label :hydrogens})
                      (filter #(not= (get fields %) (get initial %))) (keys fields))
        properties (if id (select-keys parsed (mapcat atom-field-properties changed)) parsed)
        valence-edits (select-keys properties (filter edited-fields [:charge :radical]))]
    (if (and (seq valence-edits) (not (edited-fields :hydrogens)))
      (let [node (get-in base [:nodes id] {})
            edited-keys (keys valence-edits)
            ;; Rebuild the typed formula before applying separate charge or spin controls.
            formula (when (edited-fields :label) (atoms/parse-label (:label fields)))
            seed (cond-> (apply dissoc properties edited-keys)
                   formula (into (map (fn [key] [key (formula key)]) edited-keys)))
            seed (atoms/update-node node seed)
            edits (atoms/with-valence-hydrogens seed (if id (m/covalent-bond-order base id seed) 0) valence-edits)]
        (merge properties edits))
      properties)))

(defn- atom-edit-error [state error]
  (-> state (assoc-in [:atom-edit :error] (.-message error))
      (update :atom-edit dissoc :preview :preview-hydrogens :reaction-spacing-message)))

(defn- preview-atom-fields [state current {:keys [base id position fields abbreviation? replacement? formula-linker?]
                                           :as draft}]
  ;; Keep parsed chemistry in the draft even when the ink cannot fit yet.
  (let [state (assoc state :atom-edit draft)]
    (try
      (let [properties (when-not abbreviation? (atom-draft-properties draft))
            properties (merge properties (atoms/typography-properties fields))
            font (get-in base [:style :font])
            node (when-not (or replacement? formula-linker?)
                   (atoms/update-node current properties font (:label-runs draft)))
            [preview id] (cond formula-linker? [(replace-group base id (assoc properties :label (:label fields))) id]
                               replacement? [(replace-group base id properties) id]
                               id [(edit-atom-label base id node properties) id]
                               :else (let [[doc id] (m/add-atom base position (with-drawing-colour state node))]
                                       (when (:abbreviation node) (abbreviations/placement doc id))
                                       [(reflow-atom-label doc id properties) id]))
            preview (if (and abbreviation? (not formula-linker?))
                      (first (condense-selection preview #{[:nodes id]} (:label fields) id))
                      preview)
            preview (reflow-annotations base preview {:require-bond-clearance? true})
            {:keys [document] :as reflow} (reaction-geometry/reflow-edited-participants base preview)]
        (-> state (update :atom-edit assoc :preview (m/retain-warnings document) :result-id id
                    :preview-hydrogens (str (get-in document [:nodes id :hydrogen-count] ""))
                    :reaction-spacing-message (reaction-spacing-message reflow))
            (update :atom-edit dissoc :error)))
      (catch :default error (atom-edit-error state error)))))

(defn change-atom-field [state field value]
  (let [{:keys [base id fields abbreviation? replacement? edited-fields label-runs] :as draft} (:atom-edit state)
        fields (cond-> (assoc fields field value) (= field :label) (dissoc :mol-alias))
        edited-fields (cond-> (conj (or edited-fields #{}) field)
                        (= field :label) (disj :charge :radical :hydrogens))
        draft (cond-> (assoc draft :fields fields :edited-fields edited-fields)
                (= field :label) (assoc :typed-label? true)
                (and (= field :label) (some? label-runs)) (update :label-runs captions/change-text value)
                (#{:isotope :charge :radical :hydrogens} field) (dissoc :typed-label?))
        current (get-in base [:nodes id] {})]
    (try
      (let [fields (if (and (= field :label) (not abbreviation?))
                     (atoms/label-fields fields value (when-not replacement? current))
                     fields)]
        (preview-atom-fields state current (assoc draft :fields fields)))
      (catch :default error (atom-edit-error (assoc state :atom-edit draft) error)))))

(defn interpret-atom-alias [state]
  (let [alias (get-in state [:atom-edit :fields :mol-alias])]
    (try
      (let [parsed (atoms/parse-label alias)]
        (when (and (:label parsed) (not (abbreviations/known-label? (:label parsed))))
          (throw (ex-info "Enter an element, formula or known abbreviation to interpret this alias." {})))
        (change-atom-field state :label alias))
      (catch :default error (assoc-in state [:atom-edit :error] (.-message error))))))

(defn apply-atom-edit [state]
  (let [{:keys [base preview error result-id id abbreviation? replacement? formula-linker? edited-fields selection]} (:atom-edit state)
        updated (or preview base)
        selection (or selection (selected-item-scope state [:nodes id]))
        selection (cond-> (reduce disj (disj selection [:nodes id]) (remove #(get-in updated %) selection))
                    (or result-id id) (conj [:nodes (or result-id id)]))]
    (cond
      error state
      (and replacement? (not (contains? edited-fields :label))) (dissoc state :atom-edit)
      :else (-> state (dissoc :atom-edit)
                (assoc :message (cond replacement? "Group replaced" formula-linker? "Linker updated" abbreviation? "Abbreviation updated"
                                      id "Atom updated" :else "Atom placed"))
                (commit updated)
                (assoc :selection selection :hover nil
                       :tool (if (= :text (:tool state)) :text :select))))))

(defn set-bond [state properties & [ids]]
  (let [ids (or ids (keep (fn [[kind id]] (when (= kind :bonds) id)) (active-selection state)))
        base (document state)
        state (dissoc state :bond-edit-warning)]
    (try
      (hold-bond-direction (commit state (edit-bonds base ids properties)) base (:hover state))
      (catch :default error
        (if-let [bonds (:unpainted-bonds (ex-data error))]
          (assoc (dismiss-open-result state) :bond-edit-warning {:bonds bonds :message (.-message error)})
          (assoc state :message (.-message error)))))))

(defn set-bond-at [state id point properties]
  (set-bond state (if point (pointed-bond-properties (document state) id point properties) properties) [id]))

(defn set-crossing-order [state over under]
  (try
    (-> (commit state (drawing/set-crossing-order (document state) over under))
        (assoc :message "Crossing order changed"))
    (catch :default error (assoc state :message (.-message error)))))

(defn selected-bond [state]
  (let [ids (keep (fn [[kind id]] (when (= :bonds kind) id)) (active-selection state))]
    (when (= 1 (count ids)) (first ids))))

(defn selected-bond-ids [state]
  (let [document (document state)]
    (m/bonds-in-selection document (m/expand-selection document (:selection state)))))

(defn selected-bonds-at? [state [kind id]]
  (when (and (= kind :bonds) (seq (:selection state)))
    (let [ids (selected-bond-ids state)]
      (and (contains? ids id) (< 1 (count ids))))))

(defn- bond-key-targets [state [kind id]]
  (let [selected (selected-bond-ids state)]
    (cond
      (nil? kind) selected
      (not= :bonds kind) nil
      (selected id) selected
      :else [id])))

(defn- positionable-bonds [document ids]
  (filterv #(m/positionable-double? (get-in document [:bonds %])) ids))

(defn double-bonds-for-shortcut [state]
  (let [pointed (if-let [point (pointer-position state)]
                  (hover-target state point)
                  (:hover state))]
    (positionable-bonds (document state)
                        (bond-key-targets state pointed))))

(defn bold-stroke? [{:keys [order display] :or {order 1 display :solid}}]
  (and (or (= order 1) ((construction/multiple-bond-displays order) :bold))
       (#{:solid :bold} display)))

(def bond-dimensions
  [[:hash-spacing "Hash spacing (pt)"] [:line-width "Line width (pt)"] [:bold-width "Bold width (pt)"]
   [:margin "Label margin (pt)"] [:spacing "Stroke spacing (pt or %)"]])

(def drawing-dimensions
  (into [[:bond-length "New bond length (pt)"]] bond-dimensions))

(def drawing-dimension-defaults
  (select-keys m/reference-style (conj (mapv first drawing-dimensions) :bond-spacing)))

(defn dimension-fields
  ([dimensions style] (dimension-fields dimensions style str))
  ([dimensions style format-value]
   (assoc (into {} (map (fn [[key _]] [key (if-some [value (get style key)] (format-value value) "")]) dimensions))
          :spacing (cond
                     (:bond-spacing-abs style) (str (format-value (:bond-spacing-abs style)) " pt")
                     (m/relative-spacing? (:bond-spacing style)) (str (format-value (* 100 (:bond-spacing style))) "%")
                     :else ""))))

(defn read-dimension [key input]
  (let [[_ number unit] (re-matches #"([+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?)\s*(pt|%)?"
                                     (str/trim (str/lower-case input)))
        value (when number (js/Number number))
        relative? (and (= key :spacing) (= unit "%"))
        size (if relative? (/ value 100) value)
        field (case key :spacing (if relative? :bond-spacing :bond-spacing-abs) key)]
    (when-not (and (some? value) (js/Number.isFinite value)
                   (or (= key :spacing) (not= unit "%"))
                   (if relative? (<= 0.001 size 32.767)
                     (<= (if (= key :margin) 0 (/ 1 65536)) size (/ 2147483647 65536))))
      (throw (ex-info (if relative?
                        "Enter a stroke spacing between 0.1% and 3276.7%."
                        (str "Enter a valid value for "
                             (if (= key :length) "bond length (pt)"
                               (str/lower-case (get (into {} drawing-dimensions) key))) "."))
                      {:field key})))
    [field size]))

(defn patch-dimensions [style initial draft]
  (reduce-kv (fn [style key input]
               (if (= input (initial key)) style
                 (let [style (if (= key :spacing) (dissoc style :bond-spacing :bond-spacing-abs)
                               (dissoc style key))]
                   (if (str/blank? input) style
                     (let [[field size] (read-dimension key input)] (assoc style field size))))))
             style draft))

(defn- patch-bond-dimensions [document ids fields]
  (let [properties (patch-dimensions {} {} fields)
        replaced (mapcat #(if (= :spacing %) [:bond-spacing :bond-spacing-abs] [%]) (keys fields))]
    (reduce (fn [drawing id]
              (let [bond (get-in drawing [:bonds id])
                    style (merge (apply dissoc (:style bond) replaced) properties)]
                (if (= (not-empty style) (not-empty (:style bond))) drawing
                  (assoc-in drawing [:bonds id] (if (seq style) (assoc bond :style style) (dissoc bond :style))))))
            document ids)))

(defn set-bond-dimensions [document ids fields]
  (check-styled-bonds document (patch-bond-dimensions document ids fields) ids))

(defn begin-style-edit [state]
  (let [state (cancel state)
        base (document state)
        fields (dimension-fields drawing-dimensions (:style base))]
    (assoc state :style-edit {:base base :initial fields :fields fields} :hover nil)))

(defn preview-style-dimension [state field value]
  (let [{:keys [base initial fields] :as edit} (:style-edit state)
        fields (assoc fields field value)
        edit (-> edit (assoc :fields fields) (dissoc :preview :error :error-field :unpainted-bonds))]
    (try
      (let [dimensions (patch-dimensions (:style base) initial fields)
            style (merge drawing-dimension-defaults dimensions)
            styled (set-drawing-style base style)]
        (assoc state :style-edit (assoc edit :preview (mechanism-arrows/reflow-edited-ink base styled))))
      (catch :default error
        (let [{:keys [field unpainted-bonds]} (ex-data error)]
          (assoc state :style-edit (assoc edit :error (.-message error) :error-field field
                                         :unpainted-bonds unpainted-bonds)))))))

(defn apply-style-edit [state]
  (let [{:keys [base preview error]} (:style-edit state)]
    (cond
      (not= base (get-in state [:history :present])) (assoc (cancel state) :message "The drawing changed. Open Drawing style again.")
      error state
      (nil? preview) (cancel state)
      :else (assoc (commit state preview) :message "Drawing style updated"))))

(def ^:private edited-bond-keys
  [:order :query-order :display :display2 :double-side :topology :reaction-center :reaction-center-hidden?])

(defn begin-bond-edit [state id]
  (let [state (cancel state)
        base (document state)
        bond (get-in base [:bonds id])
        {:keys [length sides]} (arrange/bond-resize-options base id)
        fields (cond-> (merge {:order 1 :display :solid :display2 nil :double-side nil
                               :dimensions (dimension-fields bond-dimensions (:style bond))}
                              (select-keys bond edited-bond-keys))
                 length (assoc :length (str (js/Number (.toPrecision length 8))))
                 (seq sides) (assoc :fixed (:fixed (first sides))))]
    (assoc state :bond-edit {:id id :base base :initial fields :fields fields})))

(defn- selected-bond-strokes [document ids]
  (let [double-ids (positionable-bonds document ids)
        sides (distinct (map #(get-in document [:bonds % :double-side]) double-ids))]
    {:double-ids double-ids :initial-side (if (next sides) :mixed (first sides))}))

(defn- bold-stroke-ids [document ids]
  (filterv #(some-> (get-in document [:bonds %]) bold-stroke?) ids))

(defn- fillable-wedges [document ids]
  (select-keys (:bonds document)
    (filter (fn [id]
              (let [{:keys [display query-order] :as bond} (get-in document [:bonds id])]
                (and (nil? query-order) (#{:wedge :wedge-end :hollow :hollow-end} display)
                     (m/wedged-atom bond))))
            ids)))

(defn- set-wedge-outlines [document ids outline?]
  (reduce-kv (fn [drawing id bond]
               (let [style (if outline? :hollow :wedge)
                     display (if (m/reversed-wedge? bond) (m/opposite-wedge-end style) style)]
                 (if (= display (:display bond)) drawing
                   (construction/change-bond drawing id {:display display}))))
             document (fillable-wedges document ids)))

(defn- apply-bond-format [document ids {:keys [bold? wedge-outline? double-side] :as format}]
  (let [weighted (if (some? bold?)
                   (let [display (if bold? :bold :solid)
                         changed (remove #(= display (get-in document [:bonds % :display] :solid))
                                         (bold-stroke-ids document ids))]
                     (construction/change-bonds document changed {:display display}))
                   document)
        outlined (if (some? wedge-outline?) (set-wedge-outlines weighted ids wedge-outline?) weighted)]
    (if (and (contains? format :double-side) (not= :mixed double-side))
      (let [changed (remove #(= double-side (get-in outlined [:bonds % :double-side]))
                            (positionable-bonds outlined ids))]
        (construction/change-bonds outlined changed {:double-side double-side}))
      outlined)))

(defn format-bond-strokes [document ids format]
  (check-bond-edits document (apply-bond-format document ids format) ids))

(defn- shared-pressed-state [active total]
  (cond (zero? active) false (= active total) true :else "mixed"))

(defn selected-bond-format [document ids]
  (let [bonds (:bonds document)
        orders (distinct (map #(or (:query-order %) (:order % 1)) (map bonds ids)))
        eligible (bold-stroke-ids document ids)
        bold-count (count (filter #(= :bold (:display (bonds %))) eligible))
        wedges (vals (fillable-wedges document ids))
        hollow-count (count (filter #(#{:hollow :hollow-end} (:display %)) wedges))]
    {:shown-order (when-not (next orders) (first orders))
     :bold-enabled? (boolean (seq eligible))
     :bold-state (shared-pressed-state bold-count (count eligible))
     :outline-enabled? (boolean (seq wedges))
     :outline-state (shared-pressed-state hollow-count (count wedges))}))

(defn begin-selected-bond-edit [state & [bond-ids]]
  (let [base (document state)
        ids (or bond-ids (selected-bond-ids state))]
    (if (< 1 (count ids))
      (let [values (map #(dimension-fields bond-dimensions (get-in base [:bonds % :style])) ids)
            common (into {} (for [[key _] bond-dimensions
                                  :let [entries (distinct (map key values))]]
                              [key (if (next entries) :mixed (first entries))]))
            strokes (selected-bond-strokes base ids)
            [kind id] (:hover state)
            anchor (when (and (= :bonds kind) (ids id)) id)]
        (assoc (cancel state) :hover nil :message nil
               :bond-edit (assoc strokes :ids ids :anchor anchor :base base :selection (:selection state) :fields common
                                 :changes {} :shown-side (:initial-side strokes))))
      state)))

(defn preview-selected-bonds [state {:keys [dimensions] :as fields}]
  (let [draft (-> (:bond-edit state) (merge (dissoc fields :dimensions))
                  (update :changes merge dimensions) (update :fields merge dimensions)
                  (dissoc :preview :error :error-field :unpainted-bonds :reaction-spacing-message))
        {:keys [ids base changes order double-side]} draft]
    (try
      (let [styled (patch-bond-dimensions base ids changes)
            shaped (if (some? order)
                     (construction/change-bonds styled ids (if (m/bond-order-queries order)
                                                             {:query-order order} {:order order}))
                     styled)
            {:keys [initial-side] :as strokes} (selected-bond-strokes shaped ids)
            chosen-side (if (and (contains? draft :double-side) (not= :mixed double-side)) double-side initial-side)
            changed (check-bond-edits base (apply-bond-format shaped ids draft) ids)
            {:keys [document spacing]} (prepare-edit base changed)]
        (assoc state :bond-edit
               (assoc (merge draft strokes) :preview document :shown-side chosen-side :reaction-spacing-message spacing)))
      (catch :default error
        (let [{:keys [field unpainted-bonds]} (ex-data error)]
          (assoc state :bond-edit (assoc draft :error (.-message error) :error-field field
                                        :unpainted-bonds unpainted-bonds)))))))

(defn preview-bond [state field value]
  (let [{:keys [id base initial fields] :as draft} (:bond-edit state)
        fields (if (= field :order)
                 (if (m/bond-order-queries value)
                   (cond-> (assoc fields :order 1 :query-order value :display2 nil :double-side nil)
                     (not (m/query-bond-displays (:display fields))) (assoc :display :solid))
                   (-> fields (assoc :order value :query-order nil)
                       (update :display #(construction/display-for-order value %))))
                 (assoc fields field value))
        properties (into {} (remove (fn [[key value]] (= value (initial key))))
                         (select-keys fields edited-bond-keys))
        edit (-> draft (assoc :fields fields)
                 (dissoc :preview :error :error-field :covered-labels :unpainted-bonds :reaction-spacing-message))]
    (try
      (let [format-bond (fn [resized]
                          (let [before (get-in resized [:bonds id :style])
                                style (patch-dimensions before (:dimensions initial) (:dimensions fields))
                                properties (cond-> properties (not= before style) (assoc :style style))]
                            (if (seq properties) (construction/change-bond resized id properties) resized)))
            changed (if (= (:length fields) (:length initial))
                      (format-bond base)
                      (arrange/resize-bond base id (second (read-dimension :length (:length fields)))
                                           (:fixed fields) format-bond))
            changed (check-bond-edits base changed [id])
            changed (mechanism-arrows/reflow-edited-ink base changed)
            {:keys [document] :as reflow} (reaction-geometry/reflow-edited-participants base changed)]
        (assoc state :bond-edit (assoc edit :preview document :reaction-spacing-message (reaction-spacing-message reflow))))
      (catch :default error
        (let [{:keys [field covered-labels unpainted-bonds]} (ex-data error)]
          (assoc state :bond-edit (assoc edit :error (.-message error) :error-field field
                                        :covered-labels covered-labels :unpainted-bonds unpainted-bonds)))))))

(defn preview-bond-dimension [state key value]
  (preview-bond state :dimensions (assoc (get-in state [:bond-edit :fields :dimensions]) key value)))

(defn apply-bond-edit [state]
  (let [{:keys [id ids base preview error selection]} (:bond-edit state)]
    (cond
      (not= base (get-in state [:history :present])) (assoc (cancel state) :message "The drawing changed. Select the bond again.")
      error state
      (nil? preview) (cancel state)
      :else (-> state (commit preview)
                (assoc :selection (m/expand-selection preview (or selection #{[:bonds id]})) :hover nil
                       :message (if ids "Selected bonds updated" "Bond updated"))))))

(def item-edit-appliers
  {:atom-edit apply-atom-edit :text-edit apply-caption :caption-format apply-caption-format
   :bond-edit apply-bond-edit :arrow-edit apply-arrow
   :math-edit apply-math :condense-edit apply-condensation :repeat-edit apply-repeat
   :transform-edit apply-transform-edit})

(defn item-edit-key [state]
  (or (when (or (get-in state [:structure-preview :floating?]) (geometry-preview? (:structure-preview state)))
        :structure-preview)
      (when (:stereo-edit state) :stereo-edit)
      (when (#{:reflect :transform :spacing :artwork-size} (get-in state [:transform-edit :kind])) :transform-edit)
      (some #(when (state %) %) (keys item-edit-appliers))))

(defn dismiss-item-edit [state key]
  (let [{:keys [kind id error fields initial pending] :as draft} (state key)]
    (cond
      (= :structure-preview key) (finish-structure-preview state (not (or error (geometry-preview? draft))))
      (and (= :transform-edit key) (#{:transform :artwork-size} kind))
      (cond-> (if (:blocked? draft) (cancel state) (dissoc (apply-transform-edit state) key))
        error (assoc :message (str "Edit discarded. " error)))
      (#{:stereo-edit :transform-edit} key) (dissoc state key)
      (and (= :math-edit key) pending)
      (-> (assoc (dissoc state key) :tool :select :hover nil)
          (enqueue-import {:token pending :formula-draft (select-keys draft [:id :previous :center :colour])}))
      :else
      (let [empty-atom? (and (= :atom-edit key) (nil? id) (= fields initial))
            applied (if empty-atom? state ((item-edit-appliers key) state))]
        (cond-> (assoc (dissoc applied key) :tool :select :hover nil)
          error (assoc :message (str "Edit discarded. " error)))))))

(defn sprout-bond [state id & [properties allow-overlap?]]
  (try
    (let [base (document state)
          properties (or properties {:order 1 :display :solid})
          {:keys [document]} (sprout-preview state base id properties allow-overlap?)]
      (commit (dissoc state :message) document))
    (catch :default error (assoc state :message (:error (construction-error error))))))

(defn add-branches [state id & [allow-overlap?]]
  (try
    (let [{:keys [document]} (build-branches (document state) id
                                          {:allow-overlap? allow-overlap? :colour (:drawing-colour state)})]
      (commit (dissoc state :message) document))
    (catch :default error (assoc state :message (:error (construction-error error))))))

(defn branch-shortcut [state & [allow-overlap?]]
  (let [pointed (some->> (pointer-position state) (target state))
        selection (if pointed #{pointed} (active-selection state))
        [kind id :as item] (when (= 1 (count selection)) (first selection))]
    (case kind
      :bonds (graft-ring state 6 false allow-overlap? item)
      :nodes (add-branches state id allow-overlap?)
      (assoc state :message "Point at an atom to sprout branches or at a bond to add a ring"))))

(defn bond-shortcut [state properties & [allow-overlap?]]
  (let [stroke (directional-stroke-target state (pointer-position state) (:hover state) (:display properties))
        state (cond-> state stroke (assoc :hover stroke))
        selection (when-not (import-placement? state) (active-selection state))
        [kind id] (when (= 1 (count selection)) (first selection))
        ids (when (and (#{:select :lasso} (:tool state)) (= :solid (:display properties)))
              (seq (bond-key-targets state (:hover state))))]
    (cond
      ids (set-bond state properties ids)
      (and (= :bonds kind) (:hover state)) (set-bond-at state id (pointer-position state) properties)
      (some #(= :bonds (first %)) selection) (set-bond state properties)
      (= :nodes kind) (sprout-bond state id properties allow-overlap?)
      :else (assoc (activate-tool state :bond) :bond-properties properties))))
