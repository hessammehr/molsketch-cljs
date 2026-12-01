(ns molsketch-cljs.core
  (:require ["react" :refer [useLayoutEffect]]
            ["react-dom" :refer [flushSync]]
            [clojure.string :as str]
            [reagent.core :as r]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.alternative-groups :as alternatives]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.caption-input :as caption-input]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.chairs :as chairs]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.circle-style :as circle-style]
            [molsketch-cljs.command-menu :as command-menu]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.embedded-artwork :as artwork]
            [molsketch-cljs.agent-panel :as agent-panel]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.item-menu :as item-menu]
            [molsketch-cljs.math-editor :as math-editor]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as reaction-edit]
            [molsketch-cljs.reaction-extension :as extension]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reaction-panel :as reaction-panel]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.repeat-units :as repeat-units]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.search-panel :as search-panel]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.sdf-editor :as sdf-editor]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.shortcuts :as shortcuts]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.tool-icons :as tool-icons]
            [molsketch-cljs.touch :as touch]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.selection :as picking]
            [molsketch-cljs.events :as events]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.drawio :as drawio]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.printing :as printing]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.template-panel :as template-panel]
            [molsketch-cljs.templates :as templates]))

(defn message! [{:keys [app-state]} text] (swap! app-state assoc :message text))
(defn current [{:keys [app-state]}] (editor/document @app-state))
(defn exported [{:keys [app-state] :as session}] (m/copy-document (current session) (:selection @app-state)))
(defn exported-reaction [{:keys [app-state] :as session}]
  (reaction-smiles/selection-document (current session) (:selection @app-state)))

(defn- show-molecular-properties! [{:keys [app-state]} selection]
  (when-not (editor/editing? @app-state)
    (let [document (get-in @app-state [:history :present])
          token (js/Object.)
          finish (fn [result]
                   (swap! app-state
                          (fn [state]
                            (if (identical? token (get-in state [:molecular-properties :token]))
                              (update state :molecular-properties merge result) state))))]
      (swap! app-state assoc :molecular-properties
             {:token token :base document :selection selection
              :items (when (seq selection)
                       (m/molecular-items document (into #{} cat (chemistry/property-components document selection))))})
      (-> (js/Promise.resolve nil)
          (.then #(chemistry/molecular-properties document selection))
          (.then #(finish {:data %}))
          (.catch #(finish {:error (.-message %)}))))))

(defn- close-molecular-properties! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :molecular-properties)
  (events/focus-canvas! @svg-element))

(defn- molecular-properties-panel [{:keys [app-state svg-element] :as session} {:keys [data error caption-field]}]
  (let [{:keys [formula exact-mass average-mass charge components]} data
        rows (when data [["Formula" formula]
                         ["Exact mass" (str (.toFixed exact-mass 5) " Da")]
                         ["Average mass" (str (.toFixed average-mass 3) " Da")]
                         ["Formal charge" (if (zero? charge) "0" (chemistry/charge-sign charge))]])
        copy! (fn [text]
                (-> (js/Promise.resolve nil)
                    (.then #(.writeText (.-clipboard js/navigator) text))
                    (.then #(message! session "Copied molecular properties"))
                    (.catch #(message! session "Clipboard unavailable. Select the values to copy them."))))]
    [:section.atom-editor.molecular-properties {:role "region" :aria-label "Molecular properties"
                                                :on-key-down (fn [event]
                                                               (.stopPropagation event)
                                                               (when (= "Escape" (.-key event))
                                                                 (.preventDefault event)
                                                                 (close-molecular-properties! session)))}
     [:div.atom-editor-heading
      [:strong "Molecular properties"]
      [:button {:type "button" :aria-label "Close molecular properties" :title "Close (Esc)"
                :auto-focus true :on-click #(close-molecular-properties! session)} "×"]]
     (cond
       error [:p.atom-error {:role "alert"} error]
       data [:<>
             (when (> components 1) [:p.molecular-scope (str components " connected components combined")])
             [:dl (for [[label value] rows]
                    ^{:key label} [:<> [:dt label] [:dd value]])]
             [:div.atom-actions
              [:button {:type "button" :on-click #(copy! formula)} "Copy formula"]
              [:button {:type "button" :on-click #(copy! (str/join "\n" (map (partial str/join "\t") rows)))}
               "Copy data"]]
             [:div.atom-actions.analysis-caption-actions
              [:select {:aria-label "Analysis caption fields" :value (name (or caption-field :all))
                        :on-change #(swap! app-state assoc-in [:molecular-properties :caption-field]
                                           (keyword (.. % -target -value)))}
               [:option {:value "all"} "All three"]
               [:option {:value "formula"} "Formula"]
               [:option {:value "exact-mass"} "Exact mass"]
               [:option {:value "average-mass"} "Molecular weight"]]
              [:button {:type "button"
                        :on-click #(let [show (if (analysis/field-codes caption-field) [caption-field] analysis/fields)]
                                     (swap! app-state editor/place-analysis-caption show)
                                     (events/focus-canvas! @svg-element))}
               "Add live caption"]]]
       :else [:p {:role "status"} "Calculating…"])]))

(defn- update-viewport [state svg view size & [measured?]]
  (let [client (get-in state [:pointer-modifiers :client])
        offset (when (and svg client) (events/svg-local-point svg client))]
    (editor/change-view (assoc state :pointer-offset offset) view size measured?)))

(defn measure-viewport
  ([state svg] (measure-viewport state svg nil))
  ([{:keys [view size canvas-layout] :as state} svg fit-bounds]
   (let [canvas (some-> svg .-parentElement)
         pane (some-> canvas .-parentElement)
         measured-size (when canvas [(.-clientWidth canvas) (.-clientHeight canvas)])
         state (cond-> state pane (assoc :pane-size [(.-clientWidth pane) (.-clientHeight pane)]))
         fit (fn [state size] (update-viewport state svg (editor/fitted-view fit-bounds size) size))]
     (if (and pane (every? pos? measured-size))
       (let [top (.-offsetTop canvas)
             reaction? (.hasAttribute pane "data-reaction-edit")
             compact? (and (not reaction?) (.hasAttribute pane "data-compact-inline-edit"))
             {old-top :top old-reaction? :reaction? old-compact? :compact? compact-offset :compact-offset} canvas-layout
             offset (- top (or old-top top))
             shift (cond
                     (or reaction? old-reaction?) offset
                     (= compact? old-compact?) 0
                     compact? offset
                     ;; Save this in pixels, since the preview may zoom while the toolbar is hidden.
                     :else (- (or compact-offset 0)))
             ;; Fit consumes the same measurement as a resize. A later observer has no old offset to apply.
             state (assoc state :canvas-layout {:top top :reaction? reaction? :compact? compact?
                                                :compact-offset (when compact? (+ (or compact-offset 0) shift))})]
         (cond
           fit-bounds (fit state measured-size)
           (or (not= measured-size size) (not (zero? shift)))
           (update-viewport state svg (update view :y + (/ shift (:zoom view))) measured-size true)
           :else state))
       (if fit-bounds (fit state size) state)))))

(defn- sync-viewport-layout [{:keys [app-state svg-element]} pane-width pane-height compact?]
  (useLayoutEffect
   (fn []
     ;; Measure again after the responsive toolbar has committed its new height.
     (when-let [svg @svg-element]
       (let [{:keys [view size]} @app-state
             measured (swap! app-state measure-viewport svg)]
         (when (or (not= view (:view measured)) (not= size (:size measured)))
           (r/flush))))
     js/undefined)
   #js [pane-width pane-height compact?])
  nil)

(defn new-drawing! [{:keys [app-state svg-element]}]
  (swap! app-state #(-> (measure-viewport % @svg-element)
                       (editor/replace-document m/blank)
                       (assoc :tool :select :view {:x -20 :y -20 :zoom 2.5} :message "New drawing"))))

(defn- history! [{:keys [app-state svg-element]} step]
  (swap! app-state #(step (measure-viewport % @svg-element))))

(defn- arrange! [{:keys [app-state svg-element]} operation argument]
  (swap! app-state #(editor/arrange-selection (measure-viewport % @svg-element) operation argument)))

(declare inline-control-boxes screen-ink-box)

(defn- floating-control-box [svg selector]
  (when-let [control (some-> svg .-parentElement (.querySelector selector))]
    (let [left (.-offsetLeft control) top (.-offsetTop control)
          width (.-offsetWidth control) height (.-offsetHeight control)]
      (when (and (pos? width) (pos? height))
        [left top (+ left width) (+ top height)]))))

(defn- fit-items! [{:keys [app-state svg-element]} state items & [control-selector]]
  (let [document (editor/document state)
        bounds (arrange/selection-bounds document items)
        bounds (if (and bounds control-selector) (mapv + bounds [-2.5 -2.5 2.5 2.5]) bounds)
        control-box #(floating-control-box @svg-element (or control-selector ".selection-toolbar"))
        apply! (fn [update!]
                 (flushSync (fn []
                              (swap! app-state update!)
                              (r/flush))))]
    ;; Commit the current pane's toolbar and footer layout before reading the
    ;; drawing area. The previous chrome may still wrap during a host resize.
    (apply! #(measure-viewport % @svg-element))
    (apply! #(measure-viewport % @svg-element bounds))
    (let [{:keys [size view]} @app-state]
      (when bounds
        (when-let [[left top right bottom :as bar] (control-box)]
          (let [ink (if control-selector [bounds]
                        (filterv #(v/boxes-intersect? bounds %) (inline-control-boxes document nil)))
                overlaps? (fn [view control]
                            (and control (some #(v/boxes-intersect? control (screen-ink-box view %)) ink)))
                place! (fn [camera] (apply! #(update-viewport % @svg-element camera size)))]
            (when (overlaps? view bar)
              ;; The toolbar can reflow once the drawing moves. Use the first
              ;; clear view in order of zoom, with no intermediate paint.
              (when-not (some (fn [camera]
                                (place! camera)
                                (not (overlaps? camera (control-box))))
                              (editor/fitted-views-beside-control bounds size view [(- right left) (- bottom top)]))
                (place! view)))))))))

(defn fit! [{:keys [app-state] :as session} & [selection?]]
  (let [state @app-state
        selection (when selection? (m/expand-selection (editor/document state) (:selection state)))]
    (if (and selection? (empty? selection))
      (message! session "Select artwork to fit")
      (fit-items! session state selection))))

(defn- fit-drawing-shortcut? [^js event]
  (and (= "0" (.-key event)) (or (.-metaKey event) (.-ctrlKey event))
       (not (or (.-altKey event) (.-shiftKey event)))))

(defn- fit-from-key! [session ^js event]
  (when-not (.-repeat event) (fit! session))
  true)

(defn- fit-reaction! [{:keys [app-state] :as session} scope]
  (if (= scope :drawing)
    (fit! session)
    (let [{draft :reaction-edit :as state} @app-state
          steps (if (= scope :step)
                  (when-let [step (reaction-edit/current-step draft)] [step])
                  (:steps draft))]
      (when-let [items (not-empty (reactions/scoped-items (editor/document state) steps))]
        (fit-items! session state items)))))

(defn point [{:keys [svg-element]} event]
  (events/svg-point (events/canvas-layer @svg-element) event))

(defn zoom-at! [{:keys [app-state]} position factor & [modifiers]]
  (swap! app-state
         (fn [{:keys [size] :as state}]
           (let [state (if position (editor/track-pointer state position modifiers) state)
                 anchor (or position (editor/pointer-position state) (editor/view-center state))]
             (editor/change-view state (editor/zoomed-view state anchor factor) size)))))

(defn drawing-modifiers [event]
  {:shift (.-shiftKey event) :alt (.-altKey event) :align (or (.-metaKey event) (.-ctrlKey event))})

(defn modifiers [{:keys [app-state]} event]
  (assoc (drawing-modifiers event) :client [(.-clientX event) (.-clientY event)]
         :pan (or (= 1 (.-button event)) (:space @app-state))))

(defn- transfer-details-path [state]
  (if (and (editor/import-placement? state) (get-in state [:template :import-details]))
    [:template :import-details]
    [:transfer-details]))

(defn- transfer-details [state]
  (get-in state (transfer-details-path state)))

(defn- close-transfer-details [state]
  (update-in state (transfer-details-path state) dissoc :open?))

(defn- reviewing-import? [state]
  (and (editor/import-placement? state) (get-in state [:template :import-details :open?])))

(defn canvas-wheel! [{:keys [app-state] :as session} event]
  (let [mode (.-deltaMode event)
        dx (.-deltaX event) dy (.-deltaY event)
        {:keys [view size gesture touch] :as state} @app-state]
    (when (or (not (zero? dx)) (not (zero? dy)))
      (.preventDefault event)
      (when-not (or gesture touch (reviewing-import? state))
        (let [position (point session event)
              mods (modifiers session event)
              [unit-x unit-y] (case mode 1 [16 16], 2 size, [1 1])]
          (if (:align mods)
            (when-not (zero? dy)
              (zoom-at! session position (js/Math.exp (* -0.001 unit-y dy)) mods))
            (let [zoom (:zoom view)
                  panned (-> view (update :x + (/ (* unit-x dx) zoom)) (update :y + (/ (* unit-y dy) zoom)))]
              (swap! app-state #(editor/change-view (cond-> % position (editor/track-pointer position mods))
                                                   panned size)))))))))

(defn- finish-file-open! [{:keys [app-state svg-element] :as session} {:keys [history filename] :as request}
                          document error]
  (let [state @app-state]
    (when (and @svg-element (identical? request (:pending-open state)))
      (let [state (dissoc state :pending-open)
            failure (cond
                      (not (identical? history (:history state))) (str "Drawing changed while opening " filename)
                      (or (editor/editing? state) (some state [:agent-edit :cut-request]))
                      (str "Finish the current edit, then open " filename " again")
                      error (str "Could not open " filename " · " (.-message error)))]
        (if failure
          (reset! app-state (editor/report-open state failure))
          (let [opened (-> (editor/replace-document (measure-viewport state @svg-element) document filename)
                           (editor/report-import (str "Opened " filename) document))]
            (reset! app-state (editor/report-open opened (:message opened)))
            (fit! session)))))))

(defn load-file! [{:keys [app-state svg-element] :as session} file]
  (let [filename (.-name file)
        request {:history (:history @app-state) :filename filename}]
    (swap! app-state assoc :pending-open request :message nil)
    (events/focus-canvas! @svg-element)
    (.then (transfer/read-file file)
           #(finish-file-open! session request % nil)
           #(finish-file-open! session request nil %))))

(defn- begin-transfer! [{:keys [app-state]} & [message]]
  (let [request (js-obj)]
    (swap! app-state #(cond-> (-> %
                                  (assoc :transfer-request request)
                                  (dissoc :transfer-details :chemistry-issue :chemistry-check))
                        message (assoc :message message)))
    request))

(defn- finish-transfer! [{:keys [app-state]} request label heading result separator]
  (let [result (update result :warnings (comp vec distinct))
        text (transfer/result-message result separator)]
    (swap! app-state
           (fn [state]
             (if (identical? request (:transfer-request state))
               (cond-> (-> state (dissoc :transfer-request) (assoc :message text))
                 (seq (:warnings result))
                 (assoc :transfer-details (assoc result :heading heading :status text :hint (str label " notices in File"))))
               state)))))

(defn- transfer-failed! [{:keys [app-state]} base prefix error & [request]]
  (let [{:keys [kind atoms]} (ex-data error)
        text (str prefix (.-message error))
        sites (when (#{:invalid-valence :invalid-aromaticity} kind)
                (into #{} (keep #(when (get-in base [:nodes %]) [:nodes %])) atoms))]
    (swap! app-state
           (fn [state]
             (if (and request (not (identical? request (:transfer-request state))))
               state
               (let [state (cond-> state request (dissoc :transfer-request))]
                 (if (identical? base (editor/document state))
                   (if (and (seq sites) (identical? base (get-in state [:history :present])))
                     (assoc state :chemistry-issue {:findings [{:message text :items sites}] :index 0} :message nil)
                     (assoc state :message text))
                   state)))))))

(def ^:private save-formats
  [[:native "Editable drawing"] [:svg "SVG"] [:emf "EMF"] [:pdf "PDF…"] [:drawio "draw.io"] [:cdx "CDX"]
   [:cdxml "CDXML"] [:mol "MOL"] [:sdf "SDF"] [:rxn "RXN"] [:smiles "SMILES"]])

(def ^:private transfer-format-names (into {} save-formats))

(defn copy! [{:keys [app-state] :as session} format selection?]
  (let [[copy action] (case format
                        :svg [transfer/copy-svg "copy"]
                        :picture [transfer/copy-picture "copy picture"]
                        :cdxml [transfer/copy-chemdraw "copy for ChemDraw"]
                        :drawio [transfer/copy-drawio "copy for draw.io"]
                        :smiles [transfer/copy-smiles "copy SMILES"])
        base (current session)
        label (if (= :picture format) "picture" (transfer-format-names format))
        scoped? (and selection? (seq (:selection @app-state)))
        heading (str (if scoped? "Copied selection as " "Copied ") label)
        request (begin-transfer! session (case format
                                           :svg "Copying vector artwork…"
                                           :picture "Copying picture…"
                                           nil))
        failed! #(transfer-failed! session base (str "Could not " action ": ") % request)]
    (try
      (let [document (cond
                       (not selection?) (current session)
                       (= :smiles format) (exported-reaction session)
                       :else (exported session))]
        (-> (copy document)
            (.then (fn [result]
                     (finish-transfer! session request label heading
                       (cond-> result
                         (:svg-link? result)
                         (assoc :message (str "SVG link copied · File → " (if scoped? "Save selection" "Save") " → SVG")))
                       " · ")))
            (.catch failed!)))
      (catch :default error (failed! error)))))

(defn- copy-reaction! [{:keys [app-state]} scope format]
  (let [{:keys [history reaction-edit]} @app-state
        {:keys [active base copy-feedback]} reaction-edit]
    (when-not (:pending? copy-feedback)
      (let [token (js/Object.)
            label (if (= :route scope) "Route" (str "Step " (inc active)))
            done! (fn [message]
                    (swap! app-state
                           (fn [state]
                             (if (identical? token (get-in state [:reaction-edit :copy-feedback :token]))
                               (assoc-in state [:reaction-edit :copy-feedback] {:message (str label " · " message)})
                               state))))
            failed! #(done! (str "Could not copy: " (.-message %)))]
        (swap! app-state assoc-in [:reaction-edit :copy-feedback]
               {:token token :pending? true :message (str label " · Copying…")})
        (try
          (when (not= base (:present history))
            (throw (ex-info "The drawing changed. Open the scheme again." {})))
          (let [document (reaction-edit/copy-drawing reaction-edit scope)
                copy (if (= :cdxml format) transfer/copy-chemdraw transfer/copy-svg)]
            (-> (copy document) (.then #(done! (transfer/result-message % " · "))) (.catch failed!)))
          (catch :default error (failed! error)))))))

(defn cut! [{:keys [app-state] :as session}]
  (let [state @app-state]
    (cond
      (:cut-request state) nil
      (empty? (:selection state)) (message! session "Select artwork to cut")
      (not (editor/cut-ready? state)) (message! session "Finish the current edit before cutting")
      :else
      (let [{:keys [cut-request]} (swap! app-state editor/begin-cut)
            finish! #(swap! app-state editor/finish-cut cut-request %1 %2)
            failed! #(finish! false (str "Could not cut selection. " (.-message %)))]
        (try
          (let [document (editor/document state)
                selection (m/expand-selection document (:selection state))]
            (-> (transfer/copy-svg (m/copy-document document selection))
                (.then #(finish! true (str "Selection cut · " (transfer/result-message % " · "))))
                (.catch failed!)))
          (catch :default error (failed! error)))))))

(defn insert-position [{:keys [app-state] :as session} & [queued?]]
  (let [state @app-state previous (or (when queued? (last (filter :pos (:pending-imports state)))) (:last-insert state))]
    (if (and previous (= (:cursor previous) (:cursor state)))
      (v/translate (:pos previous) (repeat 2 (get-in (current session) [:style :bond-length])))
      (or (:cursor state)
          (editor/view-center state)))))

(defn- begin-structure-input! [{:keys [app-state] :as session}]
  (swap! app-state assoc :structure-input {:value "" :position (insert-position session)}))

(defn receive-import! [{:keys [app-state svg-element]} source request failure]
  (let [token (js-obj)
        request (assoc request :token token :cursor (:cursor @app-state))
        finish! #(when @svg-element (swap! app-state editor/receive-import token %))]
    (swap! app-state editor/enqueue-import request)
    (-> source
        (.then #(finish! (if (and (nil? %) (:from-clipboard? request))
                           {:needs-paste? true}
                           {:fragment %})))
        (.catch #(finish! {:error (str failure (.-message %))})))))

(defn editing-text? [event]
  (or (#{"INPUT" "TEXTAREA" "SELECT"} (.-tagName (.-target event))) (.-isContentEditable (.-target event))))

(defn paste! [{:keys [app-state] :as session} event]
  (when-not (editing-text? event)
    (when-let [source (transfer/read-data (.-clipboardData event) (:style (current session)) true)]
      (.preventDefault event)
      (.stopPropagation event)
      (let [state @app-state
            point (editor/pointer-position state)
            request (if (:paste-placement? state)
                      {:pos (insert-position session true) :preview? true :from-clipboard? true}
                      {:pos (or point (editor/view-center state)) :paste? true :find-space? (nil? point)})]
        (receive-import! session source request "Could not paste: ")))))

(defn paste-and-place! [session]
  (receive-import! session (transfer/read-clipboard (:style (current session)))
                   {:pos (insert-position session true) :preview? true :from-clipboard? true} "Could not paste: "))

(defn- hover-import-drop! [{:keys [app-state] :as session} event]
  (.preventDefault event)
  (let [content (transfer/drop-kind (.-dataTransfer event))]
    (swap! app-state editor/hover-import-drop content (when content (point session event)) (modifiers session event))))

(defn- leave-import-drop! [{:keys [app-state]} event]
  (let [destination (.-relatedTarget event)]
    (when-not (and (some-> destination .-nodeType) (.contains (.-currentTarget event) destination))
      (swap! app-state dissoc :import-drop))))

(defn drop! [{:keys [app-state svg-element] :as session} event]
  (.preventDefault event)
  (swap! app-state dissoc :import-drop)
  (when-not (get-in @app-state [:text-edit :drag])
    (when-let [source (transfer/read-data (.-dataTransfer event) (:style (current session)))]
      (events/focus-canvas! @svg-element)
      (let [{:keys [shift] :as event-modifiers} (modifiers session event)]
        (receive-import! session source (cond-> {:pos (point session event) :preview? shift}
                                          shift (assoc :drop-modifiers (select-keys event-modifiers [:alt :align :client])))
                         "Could not drop drawing: ")))))

(defn- caption-drop [{:keys [app-state svg-element] :as session} event]
  (let [target (.-target event)
        area? (or (identical? target (.-currentTarget event)) (.contains @svg-element target))
        copy? (or (.-altKey event) (.-ctrlKey event))]
    (when area?
      (some-> (editor/caption-drop-target @app-state (point session event) copy?) (assoc :copy? copy?)))))

(defn- hover-caption-drop! [{:keys [app-state] :as session} event]
  (when (get-in @app-state [:text-edit :drag])
    (let [destination (caption-drop session event)]
      (swap! app-state assoc-in [:text-edit :drag :destination] destination)
      (when destination
        (.preventDefault event)
        (set! (.. event -dataTransfer -dropEffect) (if (:copy? destination) "copy" "move"))))))

(defn- leave-caption-drop! [{:keys [app-state]} event]
  (when (and (get-in @app-state [:text-edit :drag :destination])
             (not (and (some-> (.-relatedTarget event) .-nodeType)
                       (.contains (.-currentTarget event) (.-relatedTarget event)))))
    (swap! app-state update-in [:text-edit :drag] dissoc :destination)))

(defn- drop-caption! [{:keys [app-state svg-element] :as session} event]
  (when (get-in @app-state [:text-edit :drag])
    (.preventDefault event)
    (if-let [{:keys [id offset copy?]} (caption-drop session event)]
      (do (swap! app-state editor/drop-caption-range id offset copy?)
          (events/focus-canvas! @svg-element))
      (swap! app-state editor/track-caption-drag nil))))

(defn- caption-drop-caret [[[x1 y1] [x2 y2]]]
  (let [line {:x1 x1 :y1 y1 :x2 x2 :y2 y2 :vector-effect "non-scaling-stroke"}]
    [:g {:data-caption-drop-caret true :pointer-events "none"}
     [:line (assoc line :stroke "white" :stroke-width 4)]
     [:line (assoc line :stroke "#205f61" :stroke-width 2)]]))

(defn submit-structure! [{:keys [app-state svg-element] :as session} {:keys [value position link-steps?]} preview?]
  (swap! app-state dissoc :structure-input)
  (events/focus-canvas! @svg-element)
  (receive-import! session (transfer/read-text value nil (:style (current session)) {:link-steps? link-steps?})
                   {:pos position :preview? preview?} "Could not insert structure: "))

(defn finish-structure-preview! [{:keys [app-state svg-element]} apply?]
  (swap! app-state editor/finish-structure-preview apply?)
  (when-not (get-in @app-state [:structure-preview :floating?])
    (events/focus-canvas! @svg-element)))

(defn run-structure-edit! [{:keys [app-state] :as session} preview?
                           {:keys [pending-label failure-label] :as labels} operation]
  (let [base (current session)
        selection (:selection @app-state)
        request (when preview? (js-obj))
        request-current? #(identical? request (get-in % [:structure-preview :request]))]
    (if request
      (swap! app-state assoc :structure-preview (assoc labels :base base :selection selection :request request) :message nil)
      (message! session pending-label))
    (-> (js/Promise.resolve nil)
        (.then #(operation base selection))
        (.then (fn [{:keys [document changed? summary preview-label inspection-aromatic chair-options]}]
                 (swap! app-state
                        (fn [state]
                          (cond
                            (not (request-current? state)) state
                            (or (not= base (get-in state [:history :present]))
                                (and request (not= selection (:selection state))))
                            (assoc (dissoc state :structure-preview) :message
                                   (if request "The drawing or selection changed. Start the edit again."
                                       "The drawing changed. Start the edit again."))
                            (and request changed?)
                            (cond-> (editor/preview-structure state document summary)
                              preview-label (assoc-in [:structure-preview :preview-label] preview-label)
                              (some? inspection-aromatic) (assoc-in [:structure-preview :inspection-aromatic] inspection-aromatic)
                              (seq chair-options) (editor/set-chair-options chair-options))
                            changed? (assoc (editor/commit state document) :message summary)
                            :else (assoc (dissoc state :structure-preview) :message summary))))))
        (.catch (fn [error]
                  (swap! app-state #(cond-> % (request-current? %)
                                      (-> (dissoc :structure-preview)
                                          (assoc :message (str failure-label ". " (.-message error)))))))))))

(defn- preview-stereocentres! [session ids action]
  (let [n (count ids)
        count-label (str n (if (= 1 n) " stereocentre" " stereocentres"))
        [edit title apply-label failure summary]
        (case action
          :invert [chemistry/invert-stereocentres "Invert stereocentres" "Apply inversion"
                   "Could not invert stereochemistry" (str "Inverted " count-label)]
          :unknown [chemistry/mark-stereocentres-unknown "Mark stereochemistry unknown" "Mark unknown"
                    "Could not mark stereochemistry unknown" (str "Marked " count-label " unknown")])]
    (run-structure-edit! session true
      {:title title :apply-label apply-label :pending-label "Checking stereochemistry…"
       :failure-label failure :stereo-ids ids}
      (fn [document _]
        (-> (edit document ids)
            (.then #(hash-map :document % :changed? true :summary summary)))))))

(defn draw-as-chair! [session bond]
  (run-structure-edit! session true
    {:title "Draw as chair" :apply-label "Apply chair" :pending-label "Checking stereochemistry…" :chair-bond bond
     :failure-label "Could not draw the chair"}
    (fn [document _]
      (-> (chemistry/chair-conformers document bond true)
          (.then (fn [[chair opposite :as chairs]]
                   {:document chair :changed? (or (not= document chair) (some? opposite))
                    :chair-options chairs :summary "Drew ring as a chair"}))))))

(defn- cleanup-scope-label [selection]
  (if (seq selection) "Complete molecules touched by the selection" "Whole drawing"))

(defn clean! [{:keys [app-state] :as session} & [preview?]]
  (when-not (:cleaning? @app-state)
    (when-not preview? (swap! app-state assoc :cleaning? true))
    (let [selection (:selection @app-state)
          document (current session)
          result
          (run-structure-edit! session preview?
            {:title "Geometry cleanup" :apply-label "Apply cleanup" :pending-label "Checking molecular geometry…"
             :failure-label "Could not clean up structure" :apply-after-on-dismiss? true
             :scope-label (when preview? (cleanup-scope-label selection))
             :cleanup-targets (when (and preview? (seq selection))
                                (chemistry/property-components document (m/expand-selection document selection)))}
            (fn [base selection]
              (-> (chemistry/cleanup-result base selection)
                  (.then (fn [{:keys [document cleaned skipped]}]
                           (let [count-label (str cleaned (if (= cleaned 1) " molecule" " molecules"))
                                 skipped-note (when (seq skipped)
                                                (str " · Skipped " (count skipped) ": " (:error (first skipped))))]
                             {:document document :changed? (pos? cleaned)
                              :preview-label (when (pos? cleaned) (str "Previewing cleanup for " count-label skipped-note))
                              :summary (str (cond (pos? cleaned) (str "Cleaned " count-label)
                                                  (seq skipped) "No geometry changed"
                                                  :else "Molecular geometry is already clean") skipped-note)}))))))]
      (if preview? result (.finally result #(swap! app-state dissoc :cleaning?))))))

(defn- molecules-available? [state document]
  (and (not (editor/editing? state))
       (if (seq (:selection state))
         (seq (m/selection-nodes document (m/expand-selection document (:selection state))))
         (seq (:nodes document)))))

(defn- clean-available? [state document]
  (and (not (:cleaning? state)) (molecules-available? state document)))

(defn- check-structure! [{:keys [app-state] :as session}]
  (let [base (current session)
        request (js-obj)
        selection (m/expand-selection base (:selection @app-state))
        finish! (fn [message issue]
                  (swap! app-state
                         (fn [state]
                           (if (identical? request (:chemistry-check state))
                             (cond-> (dissoc state :chemistry-check)
                               (identical? base (get-in state [:history :present]))
                               (assoc :message message :chemistry-issue issue))
                             state))))]
    (swap! app-state #(-> % (assoc :chemistry-check request :message nil)
                         (dissoc :chemistry-issue)))
    (-> (chemistry/check-structures base selection)
        (.then (fn [{:keys [count findings]}]
                 (if (seq findings)
                   (finish! nil {:findings findings :index 0})
                   (finish! (if (= 1 count) "No issues found in the molecule"
                              (str "No issues found in " count " molecules")) nil))))
        (.catch #(finish! (str "Could not check structure. " (.-message %)) nil)))))

(defn change-hydrogens! [session mode]
  (let [explicit? (= :explicit mode)
        title (if explicit? "Add explicit hydrogens" "Collapse explicit hydrogens")]
    (run-structure-edit! session true
      {:title title :apply-label "Apply hydrogens" :pending-label "Checking hydrogen counts…"
       :failure-label "Could not change hydrogens"}
      (fn [base selection]
        (-> (chemistry/change-hydrogens base selection mode)
            (.then (fn [{:keys [document count]}]
                     {:document document :changed? (pos? count)
                      :summary (if (pos? count)
                                 (str (if explicit? "Added " "Collapsed ") count (if (= 1 count) " hydrogen" " hydrogens"))
                                 (if explicit? "No attached hydrogens to make explicit" "No ordinary hydrogens to collapse"))})))))))

(defn- review-aromatic! [{:keys [svg-element] :as session}]
  (events/focus-canvas! @svg-element)
  (run-structure-edit! session true
    {:title "Review aromatic bonds" :apply-label "Restore aromatic bonds"
     :pending-label "Checking the imported ring chemistry…" :failure-label "Could not restore aromatic bonds"}
    (fn [base selection]
      (-> (chemistry/restore-aromatic-orders base selection)
          (.then (fn [{:keys [document count inspection-aromatic]}]
                   {:document document :changed? (pos? count) :inspection-aromatic inspection-aromatic
                    :summary (if (pos? count)
                               (str "Proposed aromatic bond orders for " count (if (= count 1) " ring" " rings"))
                               "Select a flagged ring with its original circle, or clear the selection to review all rings.")}))))))

(defn depict-aromatic! [{:keys [app-state] :as session} mode & [at]]
  (let [base (current session) selection (:selection @app-state)]
    (-> (chemistry/aromatic-depiction base selection mode at)
        (.then (fn [{:keys [document mode systems unverified]}]
                 (if (and (= base (current session)) (= selection (:selection @app-state)))
                   (do (when (not= base document) (swap! app-state editor/commit document))
                       (message! session (str (cond
                                        (zero? systems) (if at "No aromatic ring at the pointer" "No aromatic depiction changed")
                                        (= mode :circle) "Delocalised depiction enabled"
                                        :else "Bond-line depiction restored")
                                      (when (pos? unverified) (str " · " unverified " structures could not be verified")))))
                   (message! session "The drawing or selection changed. Apply aromatic depiction again."))))
        (.catch #(message! session (str "Could not change aromatic depiction: " (.-message %)))))))

(defn- toggle-aromatic! [session state]
  (if (seq (:selection state))
    (let [document (editor/document state)
          atoms (m/selection-nodes document (m/expand-selection document (:selection state)))]
      (depict-aromatic! session :toggle (ring-fills/selected-face document atoms)))
    (let [point (editor/pointer-position state)
          [kind id :as item] (when point (editor/target state point true))
          ring (:face (editor/ring-interior-at state point item))
          document (editor/document state)]
      (cond
        ring (depict-aromatic! session :toggle ring)
        (= kind :objects) (message! session "No aromatic ring at the pointer")
        :else (depict-aromatic! session :toggle
                (or (when point (ring-fills/at document point))
                    (case kind
                      :nodes [id]
                      :bonds (m/ends (get-in document item))
                      nil)))))))

(defn close-stereo! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :stereo-edit)
  (events/focus-canvas! @svg-element))

(defn apply-stereo! [{:keys [app-state svg-element]}]
  (when-not (:stereo-edit (swap! app-state editor/apply-stereo-preview))
    (events/focus-canvas! @svg-element)))

(defn- change-stereo! [{:keys [app-state svg-element]} change & args]
  (when (:stereo-edit @app-state)
    (let [token (js-obj)
          {:keys [base ids] :as draft}
          (:stereo-edit (swap! app-state (fn [state]
                                          (update (apply change state args) :stereo-edit
                                                  #(-> % (assoc :pending token) (dissoc :error :apply?))))))
          finish (fn [document error]
                   (when (identical? token (get-in @app-state [:stereo-edit :pending]))
                     (when-not (:stereo-edit (swap! app-state editor/finish-stereo-preview token document error))
                       (events/focus-canvas! @svg-element))))]
      (-> (js/Promise.resolve)
          (.then #(chemistry/edit-stereo base ids (editor/stereo-changes draft)))
          (.then #(finish % nil) #(finish nil (.-message %)))))))

(defn- download-drawing! [document format circles? opened selection?]
  (let [download (fn [content mime fallback]
                   (transfer/download content mime (transfer/export-filename opened fallback selection?)))]
    (case format
      :svg (-> (svg/export-drawing document)
               (.then (fn [{:keys [source warnings]}]
                        (download source "image/svg+xml" "structure.svg")
                        warnings)))
      :emf (-> (emf/export-drawing document)
               (.then (fn [{:keys [bytes warnings]}]
                        (download bytes "image/emf" "structure.emf")
                        warnings)))
      :drawio (-> (drawio/export-drawing document)
                  (.then (fn [{:keys [source warnings]}]
                           (download source "application/vnd.jgraph.mxfile" "drawing.drawio")
                           warnings)))
      :cdx (download (chemdraw/write-binary document circles?) "chemical/x-cdx" "structure.cdx")
      :cdxml (download (cdxml/write-for-transfer document circles?) "chemical/x-cdxml" "structure.cdxml")
      (:mol :sdf)
      (-> (chemistry/export-ctfile document format)
          (.then (fn [{:keys [text warnings]}]
                   (if (= format :mol)
                     (download text "chemical/x-mdl-molfile" "structure.mol")
                     (download text "chemical/x-mdl-sdfile" "structures.sdf"))
                   warnings)))
      :smiles (-> (reaction-smiles/write document)
                  (.then #(download (str % "\n") "chemical/x-daylight-smiles" "structure.smi")))
      :rxn (-> (rxn/write document)
               (.then (fn [{:keys [text warnings]}]
                        (download text "chemical/x-mdl-rxnfile" "reaction.rxn")
                        warnings)))
      :native (download (native/write document) "application/edn" "drawing.molsketch"))))

(defn- export-result [document format format-warnings circles?]
  (let [warnings (seq (concat (when (#{:svg :emf :drawio :cdx :cdxml :native} format)
                                (analysis/warnings document))
                       (case format
                        (:svg :emf :drawio) (concat (drawing/artwork-warnings document) format-warnings)
                        :cdx (chemdraw/export-warnings document circles?)
                        :cdxml (cdxml/export-warnings document circles?)
                        (:mol :sdf :rxn) (concat format-warnings (drawing/embedded-artwork-omission document))
                        :smiles (concat (reaction-smiles/warnings document) (drawing/embedded-artwork-omission document))
                        nil)))]
    (cond
      warnings {:warnings warnings}
      (and (#{:mol :sdf} format) (some #(not= :bracket (:kind %)) (vals (:objects document))))
      {:warnings ["Chemical structure exported. Captions and arrows remain in the drawing."]}
      :else {:message "Drawing exported"})))

(defn save! [{:keys [app-state] :as session} format & [selection? chemdraw-stereobonds?]]
  (let [state @app-state
        base (editor/document state)
        opened (editor/opened-filename state)
        document (cond
                   (not selection?) base
                   (#{:smiles :rxn} format) (exported-reaction session)
                   :else (exported session))
        circles? (:chemdraw-circles? state)
        label (transfer-format-names format)
        heading (str (if selection? "Saved selection as " "Saved ") label)
        request (begin-transfer! session)]
    (-> (analysis/await-pending document)
        (.then (fn [document]
                 (if (and chemdraw-stereobonds? (#{:cdx :cdxml} format))
                   (chemistry/prepare-chemdraw-stereo document)
                   document)))
        (.then (fn [document]
                 (.then (js/Promise.resolve (download-drawing! document format circles? opened selection?))
                        #(finish-transfer! session request label heading (export-result document format % circles?) " "))))
        (.catch #(transfer-failed! session base "Export failed: " % request)))))

(defn print! [{:keys [app-state] :as session} & [selection?]]
  (let [document (if selection? (exported session) (current session))
        title (transfer/export-title (editor/opened-filename @app-state) "Molsketch structure" selection?)]
    (-> (analysis/await-pending document)
        (.then (fn [document]
                 (message! session (str/join " · " (concat ["Choose Save as PDF in the print dialog"]
                                                           (analysis/warnings document) (drawing/artwork-warnings document))))
                 (printing/print-drawing document title)))
        (.catch #(message! session (str "Could not prepare the print preview: " (.-message %)))))))

(defn finish-caption! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-caption) (swap! app-state dissoc :text-edit))
  (when-not (:text-edit @app-state) (events/focus-canvas! @svg-element)))

(defn- edit-caption-range! [{:keys [app-state caption-element]} apply-style]
  (when-let [input @caption-element]
    (let [range (or (caption-input/selection input) (get-in @app-state [:text-edit :range]))]
      (swap! app-state apply-style range)
      (.focus input #js {:preventScroll true})
      (caption-input/select! input range))))

(defn format-caption! [session face]
  (edit-caption-range! session #(editor/format-caption %1 %2 face)))

(defn- caption-enter-applies? [{:keys [formula? condition-caption?]}]
  (or formula? condition-caption?))

(defn caption-key! [{:keys [app-state caption-element] :as session} ^js event]
  (when-not (.-isComposing (.-nativeEvent event))
    (let [key (.-key event)
          command? (or (.-metaKey event) (.-ctrlKey event))
          shift? (.-shiftKey event)
          writing? (= (.-target event) @caption-element)
          face (when (and command? writing?)
                 (cond
                   (= "b" (str/lower-case key)) 1
                   (= "i" (str/lower-case key)) 2
                   (= "u" (str/lower-case key)) 4
                   (or (= "Equal" (.-code event)) (#{"=" "+"} key)) (if shift? 64 32)))
          handled? (cond
                     (= "Escape" key) (do (finish-caption! session false) true)
                     (and (= "Enter" key)
                          (or command? (and writing? (not shift?) (caption-enter-applies? (:text-edit @app-state)))))
                     (do (finish-caption! session true) true)
                     face (do (format-caption! session face) true)
                     (and writing? command? (= "z" (str/lower-case key)))
                     (do (swap! app-state editor/caption-history shift?) true))]
      (when handled? (.preventDefault event) (.stopPropagation event)))))

(defn edit-atom! [{:keys [app-state] :as session}]
  (swap! app-state editor/begin-atom-edit (insert-position session)))

(defn edit-item! [{:keys [app-state] :as session}]
  (let [state @app-state
        document (editor/document state)
        caption (editor/selected-caption state)
        bond (editor/selected-bond state)
        items (editor/active-selection state)
        target (when (= 1 (count items)) (first items))
        hover (:hover state)
        selected (:selection state)
        caption-ids (editor/caption-size-targets document selected)
        caption-batch? (and (next caption-ids)
                            (if hover (and (= :objects (first hover)) (caption-ids (second hover)))
                              (every? #(and (= :objects (first %)) (caption-ids (second %))) selected)))
        arrows (editor/selected-arrow-ids state)
        arrow-batch? (and (next arrows)
                          (if hover (and (editor/arrow-item? document hover) (some #{(second hover)} arrows))
                            (every? #(editor/arrow-item? document %) selected)))
        bond-batch? (if hover (editor/selected-bonds-at? state hover)
                        (and (next selected) (every? #(= :bonds (first %)) selected)))
        batch? (and (not (and bond (= 1 (count selected))))
                    (or (nil? hover) (and (= :nodes (first hover)) (contains? selected hover)))
                    (< 1 (count (editor/selected-label-atoms state))))
        formula (editor/math-id document target)]
    (cond
      caption-batch? (swap! app-state editor/begin-caption-format)
      arrow-batch? (swap! app-state editor/begin-selected-arrow-edit)
      bond-batch? (swap! app-state editor/begin-selected-bond-edit)
      batch? (swap! app-state editor/begin-atom-labels)
      (and target (get-in document (conj target :bracket-members)))
      (swap! app-state editor/begin-repeat items)
      (editor/arrow-item? document target) (swap! app-state editor/begin-arrow-edit (second target))
      formula (swap! app-state editor/begin-math-edit nil formula)
      (artwork/graphic? (get-in document target)) (swap! app-state editor/begin-artwork-size target)
      caption (let [point (editor/pointer-position state)
                    at-caption? (and point (= [:objects caption] (editor/target state point)))]
                (swap! app-state editor/begin-caption (when at-caption? point) caption))
      bond (swap! app-state editor/begin-bond-edit bond)
      :else (edit-atom! session))))

(defn- edit-at-pointer! [{:keys [app-state] :as session} circle?]
  (let [state @app-state
        point (when (and (#{:select :lasso} (:tool state)) (not (:symbol-hover state)))
                (editor/pointer-position state))
        hit (when point (editor/hover-target state point))
        select? (= :select (:tool state))
        face (when select? (:face (editor/ring-interior-at state point hit)))
        selected (:selection state)
        picked-face-bond? (and face (not circle?) (seq selected) (every? #(= :bonds (first %)) selected)
                               (let [edges (set (aromatic/edges face))
                                     document (editor/document state)]
                                 (some #(edges (get-in document (conj % :nodes))) selected)))
        circle (when (and select? circle? point) (editor/circle-face-at state point hit face))]
    (cond circle (swap! app-state editor/begin-circle-edit circle)
          (and face (not picked-face-bond?)) (swap! app-state editor/begin-ring-fill-edit face)
          :else (let [hit (when-not picked-face-bond? hit)]
                  ;; Double-click and Space can change the selection without a pointer move.
                  (when (and point (not= hit (:hover state)))
                    (swap! app-state assoc :hover hit))
                  (edit-item! session)))))

(defn finish-atom-edit! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-atom-edit) (swap! app-state dissoc :atom-edit))
  (when-not (:atom-edit @app-state) (events/focus-canvas! @svg-element)))

(defn rotate! [{:keys [app-state] :as session} angle]
  (case (:tool @app-state)
    :template (swap! app-state editor/rotate-template angle)
    :bridge (let [length (+ (:bridge-length @app-state 1) (if (pos? angle) -1 1))]
              (swap! app-state editor/bridge-option :bridge-length (min bridges/max-atoms (max 1 length))))
    (try
      (swap! app-state editor/commit
             (arrange/pivot-transform (current session) (:selection @app-state) {:operation :rotate :value angle} nil))
      (catch :default error
        (if (#{:mechanism-clearance :artwork-overlap :molecule-overlap} (:feature (ex-data error)))
          (swap! app-state assoc :message (.-message error))
          (throw error))))))

(def modifier-keys #{"Alt" "Shift" "Meta" "Control"})

(declare track-edge-pan!)

(defn- track-held-preview-pan! [{:keys [app-state svg-element] :as session}]
  (let [{:keys [pointer-id preview-bounds]} (:gesture @app-state)]
    (when (and pointer-id preview-bounds @svg-element (.hasPointerCapture @svg-element pointer-id))
      (track-edge-pan! session @svg-element pointer-id))))

(defn update-gesture-modifiers! [{:keys [app-state] :as session} event]
  (when (modifier-keys (.-key event))
    (swap! app-state editor/refresh-modifiers (drawing-modifiers event))
    (track-held-preview-pan! session)))

(def nudge-directions {"ArrowLeft" [-1 0] "ArrowRight" [1 0] "ArrowUp" [0 -1] "ArrowDown" [0 1]})

(def bridge-element-keys
  (into {} (map (juxt (comp str/lower-case name) identity)) bridges/brush-elements))

(defn- open-shortcuts! [{:keys [svg-element]}]
  (when-let [menu (some-> @svg-element (.closest ".molsketch-editor") (.querySelector ".shortcuts-menu"))]
    (when-not (.-open menu) (.click (.querySelector menu "summary")))
    (some-> (.querySelector menu ".shortcuts-filter") (.focus #js {:preventScroll true}))
    true))

(defn canvas-key? [{:keys [svg-element standalone?]} event]
  (let [target (.-target event)]
    (or (= @svg-element target)
        (and standalone? (= (.-body js/document) target)))))

(defn begin-reaction! [{:keys [app-state svg-element]} & [infer?]]
  (swap! app-state editor/begin-reaction infer?)
  (events/focus-canvas! @svg-element))

(defn finish-reaction! [{:keys [app-state svg-element]} apply? & [mark-changes? destination]]
  (let [choosing? (boolean (get-in @app-state [:reaction-edit :destination-choice]))
        {:keys [reaction-edit]} (swap! app-state editor/finish-reaction apply? mark-changes? destination)]
    (when (or (nil? reaction-edit) (not= choosing? (boolean (:destination-choice reaction-edit))))
      (events/focus-canvas! @svg-element))))

(defn review-reaction-bonds! [{:keys [app-state]} scope]
  (let [{:keys [base bond-review steps active]} (:reaction-edit @app-state)
        candidates (if (= :scheme scope) (map-indexed vector steps) [[active (get steps active)]])
        candidates (filterv (comp reaction-edit/reviewable? second) candidates)]
    (if (and (= :step scope) bond-review)
      (swap! app-state update :reaction-edit dissoc :bond-review)
      (when (seq candidates)
        (let [request (js-obj)
              finish! (fn [result]
                        (swap! app-state
                               (fn [state]
                                 (if (identical? request (get-in state [:reaction-edit :bond-review :request]))
                                   (assoc-in state [:reaction-edit :bond-review] (assoc result :scope scope))
                                   state))))]
          (swap! app-state assoc-in [:reaction-edit :bond-review] {:pending? true :request request :scope scope})
          (-> (js/Promise.resolve nil)
              (.then #(chemistry/reaction-bond-changes-for-steps base (mapv second candidates)))
              (.then #(finish! {:results (zipmap (map first candidates) (array-seq %))}))
              (.catch #(finish! {:error (str "Could not check mapped bonds. " (.-message %))}))))))))

(defn finish-extension! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/place-extension editor/cancel))
  (events/focus-canvas! @svg-element))

(defn finish-alignment! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/place-alignment editor/cancel))
  (when-not (:alignment @app-state) (events/focus-canvas! @svg-element)))

(defn- finish-similar-selection! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/apply-similar-selection editor/cancel))
  (when-not (:similar-selection @app-state) (events/focus-canvas! @svg-element)))

(defn finish-alternative-group! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/place-alternative-group editor/cancel))
  (events/focus-canvas! @svg-element))

(defn finish-numbering! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/apply-numbering editor/cancel))
  (events/focus-canvas! @svg-element))

(defn finish-branch! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/place-branch editor/cancel))
  (events/focus-canvas! @svg-element))

(defn begin-branch-preview! [{:keys [app-state]} id operation & [fixed]]
  (let [{:keys [base request]} (:branch-edit
                               (swap! app-state #(cond-> (editor/begin-branch-preview % operation)
                                                   fixed (assoc-in [:branch-edit :selected-side?] true))))
        preview (case operation
                  :flip-alkene chemistry/alkene-flips
                  :reflect #(chemistry/branch-reflections %1 %2 fixed)
                  :clean chemistry/branch-cleanups)]
    (-> (js/Promise.resolve)
        (.then #(preview base id))
        (.then #(swap! app-state editor/finish-branch-preview request % nil))
        (.catch #(swap! app-state editor/finish-branch-preview request nil (.-message %))))))

(defn- invert-pointed-stereocentre! [{:keys [app-state]} id]
  (let [{:keys [history selection] :as start} @app-state
        request (js-obj)
        finish! (fn [document error]
                  (swap! app-state
                         (fn [state]
                           (if (identical? request (:stereocentre-edit state))
                             (let [state (dissoc state :stereocentre-edit)]
                               (if (and (identical? history (:history state)) (= selection (:selection state))
                                        (not (editor/editing? state)))
                                 (if error
                                   (assoc state :message error)
                                   (assoc (editor/commit state document) :message "Stereocentre inverted"))
                                 (assoc state :message "Stereocentre edit cancelled")))
                             state))))]
    (swap! app-state assoc :stereocentre-edit request :message "Checking stereochemistry…")
    (-> (js/Promise.resolve)
        (.then #(chemistry/invert-stereocentre (editor/document start) id))
        (.then #(finish! % nil))
        (.catch #(finish! nil (.-message %))))))

(defn set-cip-visibility! [{:keys [app-state] :as session} items show?]
  (let [{:keys [history selection] :as start} @app-state
        document (editor/document start)]
    (-> (cip/set-visibility document items show?)
        (.then (fn [updated]
                 (swap! app-state
                        (fn [state]
                          (if (and (identical? history (:history state)) (= selection (:selection state))
                                   (not (editor/editing? state)))
                            (assoc (editor/commit state updated) :message
                                   (if show? "Stereochemistry shown" "Stereochemistry hidden"))
                            state)))))
        (.catch #(message! session (.-message %))))))

(defn placement-key [{:keys [app-state] :as session} event key lower command finish!]
  (cond
    (= key "Escape") (do (finish! session false) true)
    (and command (= "z" lower)) (do (history! session (if (.-shiftKey event) editor/redo editor/undo)) true)
    command false
    (= key "Enter") (do (finish! session true) true)
    (= key " ") (do (swap! app-state assoc :space true) true)
    (= lower "f") (do (fit! session (.-shiftKey event)) true)
    :else false))

(defn- reaction-history-key! [session event]
  (let [key (str/lower-case (.-key event))]
    (when (and (or (.-metaKey event) (.-ctrlKey event)) (#{"z" "y"} key))
      (.preventDefault event)
      (.stopPropagation event)
      (when-not (.-repeat event)
        (history! session (if (or (= key "y") (.-shiftKey event)) editor/redo editor/undo)))
      true)))

(defn reaction-key [{:keys [app-state] :as session} event state key lower command]
  (let [draft (:reaction-edit state)
        target (.-target event)
        button? (= "BUTTON" (.-tagName target))
        role (reaction-panel/shortcuts key)]
    (cond
      (= key "Escape")
      (do (when-not (.-repeat event)
            (cond
              (:destination-choice draft) (finish-reaction! session false)
              (:fragment-edit draft) (swap! app-state editor/change-reaction reaction-edit/cancel-fragment-edit)
              (:map-start draft) (swap! app-state editor/change-reaction reaction-edit/cancel-map-pick)
              :else (finish-reaction! session false)))
          true)
      (reaction-history-key! session event) true
      (and command (not (.-shiftKey event)) (not (:destination-choice draft))
           (or (= lower "c") (= "KeyC" (.-code event))))
      (do (when-not (.-repeat event)
            (copy-reaction! session :step (if (.-altKey event) :cdxml :svg))) true)
      (fit-drawing-shortcut? event) (fit-from-key! session event)
      command false
      (= key "?") (open-shortcuts! session)
      (and (= key "Enter") (not button?)) (do (finish-reaction! session true) true)
      (and (= key " ") (not button?)) (do (swap! app-state assoc :space true) true)
      (= lower "f") (do (fit-reaction! session (if (.-shiftKey event) :step :drawing)) true)
      (:destination-choice draft)
      (when-let [direction (#{"ArrowLeft" "ArrowRight"} key)]
        (when (canvas-key? session event)
          (swap! app-state editor/cycle-reaction-destination (if (= direction "ArrowLeft") -1 1))
          true))
      (and (.-shiftKey event) (#{"g" "u"} lower))
      (do (when-not (.-repeat event)
            (swap! app-state editor/change-reaction reaction-edit/start-fragment-edit
                   (if (= "g" lower) :group :split))) true)
      (= lower "g") (do (when-not (.-repeat event)
                         (swap! app-state editor/change-reaction reaction-edit/suggest-roles {:include-open-steps? true})) true)
      (and (= lower "t") (not (or (.-altKey event) (.-shiftKey event))))
      (let [at (editor/pointer-position state)]
        (if-let [id (editor/reaction-caption-at state at)]
          (do (when-not (.-repeat event) (swap! app-state editor/edit-reaction-caption id at)) true)
          (when (reaction-edit/caption-target draft)
            (when-not (.-repeat event) (swap! app-state editor/begin-reaction-caption))
            true)))
      (and (canvas-key? session event) (or (= key "ContextMenu") (and (= key "F10") (.-shiftKey event))))
      (item-menu/open-reaction-caption! app-state (editor/pointer-position state))
      (= lower "m") (do (when-not (.-repeat event)
                         (swap! app-state editor/change-reaction
                                (if (.-shiftKey event) reaction-edit/suggest-all-maps reaction-edit/suggest-maps))) true)
      (= lower "l") (do (when-not (.-repeat event)
                         (swap! app-state editor/change-reaction reaction-edit/toggle-layout)) true)
      (and (#{"ArrowLeft" "ArrowRight"} key) (canvas-key? session event))
      (do (swap! app-state editor/change-reaction reaction-edit/choose-step
                 (+ (:active draft) (if (= key "ArrowLeft") -1 1))) true)
      (and role (reaction-edit/current-step draft))
      (do (swap! app-state update :reaction-edit reaction-edit/choose-role role) true)
      :else false)))

(defn- reaction-picker-key! [{:keys [app-state svg-element] :as session} ^js event]
  (let [state @app-state
        key (.-key event)
        command (or (.-metaKey event) (.-ctrlKey event))]
    ;; The focused control owns Enter, Space and its navigation keys.
    (when (and (:reaction-edit state)
               (not (or (.-defaultPrevented event) (.. event -nativeEvent -isComposing)
                        (#{"Enter" " "} key) (and (.-altKey event) (not command))))
               (reaction-key session event state key (str/lower-case key) command))
      (.preventDefault event)
      (.stopPropagation event)
      (when (reaction-panel/shortcuts key)
        (events/focus-canvas! @svg-element)))))

(defn- resize-ring-gesture [state size modifiers]
  (let [drawer-ring? (and (nil? (:ring-picker-template state))
                          (= (:ring-size state 6) (:ring-picker-size state 6))
                          (= (boolean (:alternating state)) (boolean (:ring-picker-alternating? state))))]
    (editor/change-gesture-ring (cond-> state drawer-ring? (assoc :ring-picker-size size)) size modifiers)))

(defn gesture-key! [{:keys [app-state] :as session} event mode ring-key bond-properties]
  (let [key (.-key event) lower (str/lower-case key) repeat? (.-repeat event)
        ring-step ({"[" -1 "]" 1 "{" -1 "}" 1} key)
        {:keys [shift align] :as modifiers} (drawing-modifiers event)]
    (cond
      (or (= "Escape" key) (and align (= "z" lower) (not shift)))
      (do (when-not repeat? (swap! app-state editor/cancel-gesture)) true)

      (#{"Backspace" "Delete"} key) true

      (and (= " " key) (not align))
      (do (when-not repeat? (swap! app-state editor/begin-drag-pan)) true)

      align (or (fit-drawing-shortcut? event)
                (contains? #{"a" "c" "d" "g" "k" "p" "s" "x" "y" "z" "+" "=" "-"} lower))

      (and (= :ring mode) ring-key)
      (do (when-not repeat?
            (swap! app-state resize-ring-gesture (js/parseInt ring-key) modifiers)) true)

      (and (= :ring mode) ring-step)
      (do (when-not repeat?
            (swap! app-state
                   (fn [state]
                     (let [size (+ (:ring-size state 6) ring-step)]
                       (if (construction/ring-size? size)
                         (resize-ring-gesture state size modifiers)
                         state))))) true)

      (and (= :bond mode) bond-properties)
      (do (when-not repeat?
            (swap! app-state editor/change-gesture-bond bond-properties modifiers)) true)

      (and (= :bridge mode) (bridge-element-keys lower))
      (do (swap! app-state editor/bridge-option :bridge-element (bridge-element-keys lower)) true)

      (and (= :template mode) (= "x" lower))
      (do (when-not repeat? (swap! app-state editor/reverse-template-fusion)) true)

      (and (#{:bridge :template} mode) (#{"[" "]"} key))
      (do (rotate! session (if (= "[" key) 15 -15)) true)

      :else (or (= 1 (count key)) (contains? nudge-directions key)
                (#{"Enter" "ContextMenu" "F10"} key)))))

(defn- structure-preview-key! [{:keys [app-state] :as session} event key lower command]
  (let [element ({"c" :C "n" :N "o" :O "s" :S} lower)
        {:keys [insertion removal chair-options]} (:structure-preview @app-state)]
    (cond
      (and (next chair-options) (not command) (= "x" lower))
      (do (when-not (.-repeat event) (swap! app-state editor/flip-chair-preview)) true)

      (and insertion (not command)
           (or element (and (nil? (:ring-size insertion)) (#{"ArrowLeft" "ArrowRight"} key))))
      (do (when-not (.-repeat event)
            (cond
              element (swap! app-state editor/preview-bond-insertion {:element element})
              (= key "ArrowLeft") (swap! app-state editor/swap-insertion-side)
              :else (swap! app-state editor/flip-insertion-bend)))
          true)

      (and removal (nil? (:ring-size removal)) (not command) (= key "ArrowLeft"))
      (do (when-not (.-repeat event) (swap! app-state editor/swap-removal-side)) true)

      :else (placement-key session event key lower command finish-structure-preview!))))

(defn- apply-for-save [state item apply-edit]
  (let [edited (cond
                 (= :math-edit item) (editor/request-math-apply state :save)
                 apply-edit (apply-edit state)
                 :else state)]
    (cond-> edited
      (and (:reaction-edit edited) (not (get edited item))) (editor/finish-reaction true))))

(declare update-transform!)

(defn- save-open-edit! [{:keys [app-state svg-element] :as session} item apply-edit]
  (let [state @app-state
        base (or (get-in state [:reaction-edit :base]) (get-in state [item :base]))]
    (if (and base (not= base (get-in state [:history :present])))
      (message! session "The drawing changed. Reopen the edit before saving.")
      (let [apply-draft #(apply-for-save % item apply-edit)
            edited (if (= item :transform-edit)
                     (do (update-transform! session apply-draft) @app-state)
                     (swap! app-state apply-draft))]
        (cond
          (not (or (get edited item) (:reaction-edit edited)))
          (do (events/focus-canvas! @svg-element) (save! session :native))
          (not (or (get-in edited [item :finish-after-preview])
                   (get-in edited [item :error])
                   (get-in edited [:reaction-edit :error])))
          (message! session "Finish the open edit before saving."))))))

(defn- save-key! [{:keys [app-state] :as session} ^js event]
  (when (and (not (.-defaultPrevented event))
             (or (.-metaKey event) (.-ctrlKey event))
             (not (or (.-altKey event) (.-shiftKey event)))
             (= "s" (str/lower-case (.-key event))))
    (let [state @app-state
          comparison? (get-in state [:structure-preview :apply-after-on-dismiss?])
          item (cond
                 comparison? :structure-preview
                 (:style-edit state) :style-edit
                 (:sdf-edit state) :sdf-edit
                 :else (editor/item-edit-key state))
          apply-edit (case item
                       :style-edit editor/apply-style-edit
                       :sdf-edit #(editor/finish-sdf-edit % true)
                       (if comparison? editor/dismiss-structure-preview (editor/item-edit-appliers item)))
          open-edit? (or apply-edit (:reaction-edit state))
          toolbox-menu? (some-> (.-target event)
                                (.closest "nav.toolbox details.toolbox-menu[open], .selection-toolbar details[open]"))]
      ;; Toolbar menus keep drawing shortcuts from reaching the canvas.
      (when (or open-edit? toolbox-menu? (:similar-selection state))
        (.preventDefault event)
        (.stopPropagation event)
        (when-not (or (.-repeat event) (.. event -nativeEvent -isComposing))
          (if open-edit?
            (save-open-edit! session item apply-edit)
            (save! session :native)))))))

(defn key-down! [{:keys [app-state] :as session} event]
  (update-gesture-modifiers! session event)
  (when (and (:structure-search @app-state) (not (.-defaultPrevented event)))
    (search-panel/key! session event))
  (when-not (or (.-defaultPrevented event) (editing-text? event)
                (and (#{"Enter" " "} (.-key event)) (#{"BUTTON" "SUMMARY"} (.-tagName (.-target event))))
                (:template-panel @app-state) (:condense-edit @app-state) (:structure-search @app-state)
                (:atom-edit @app-state) (:bond-edit @app-state) (:style-edit @app-state) (:arrow-edit @app-state) (:stereo-edit @app-state)
                (:text-edit @app-state) (:caption-format @app-state) (:math-edit @app-state) (:repeat-edit @app-state) (:transform-edit @app-state)
                (:sdf-edit @app-state))
    (let [alt? (.-altKey event)
          key (shortcuts/drawing-key (.-key event) (.-code event) alt?)
          lower (str/lower-case key) command (or (.-metaKey event) (.-ctrlKey event))
          ring-key (or (when (#{"4" "5" "6" "7" "8"} key) key)
                       (when (or (.-altKey event) (.-shiftKey event))
                         (second (re-matches #"(?:Digit|Numpad)([4-8])" (or (.-code event) "")))))
          bond-properties (shortcuts/bond-properties key (.-shiftKey event))
          charge (shortcuts/charge-delta key)
          direction (nudge-directions key)
          nudge? (and direction (not command) (not (.-altKey event)) (canvas-key? session event)
                      (editor/nudge-ready? @app-state))
          _ (when (and (:nudge @app-state) (not (or nudge? (modifier-keys key) (= key "Escape"))))
              (swap! app-state editor/finish-nudge))
          state @app-state selection (editor/active-selection state)
          atom-element (when-not (or command (.-altKey event) (:gesture state))
                         (shortcuts/atom-element key (.-shiftKey event)))
          atom-point (when (and (not command) (not (:gesture state)) (or atom-element charge (= key ".")))
                       (editor/pointer-position state))
          pointed (when atom-point
                    (let [hit (editor/target state atom-point)]
                      (or (editor/directional-stroke-target state atom-point hit (:display bond-properties)) hit)))
          use-pointed-item (fn [current] (cond-> current atom-point (assoc :hover pointed)))
          atom-item (if pointed (when (= :nodes (first pointed)) pointed)
                      (when (and (= 1 (count selection)) (= :nodes (ffirst selection))) (first selection)))
          double-side (when-not (or command (.-altKey event) (.-shiftKey event) (:gesture state))
                        (shortcuts/double-side key))
          double-bonds (when (some? double-side) (seq (editor/double-bonds-for-shortcut state)))
          handled?
          (cond
            (reviewing-import? state)
            (do (when (= "Escape" key) (swap! app-state close-transfer-details))
                (#{"Enter" "Escape"} key))
            (and (= :reaction-map (get-in state [:gesture :mode])) (#{"ArrowLeft" "ArrowRight"} key))
            (reaction-key session event state key lower command)
            (:gesture state) (gesture-key! session event (get-in state [:gesture :mode]) ring-key bond-properties)
            (and (editor/pending-arrow state) (= "Enter" key) (canvas-key? session event))
            (do (when-not (.-repeat event) (swap! app-state editor/place-pending-arrow)) true)
            (fit-drawing-shortcut? event) (fit-from-key! session event)
            (:structure-preview state) (structure-preview-key! session event key lower command)
            (:reaction-edit state) (reaction-key session event state key lower command)
            (:reaction-extension state)
            (let [replace? (= :replace-participant (get-in state [:reaction-extension :operation]))]
              (placement-key session event key lower (and command (not (and replace? (= key "Enter")))) finish-extension!))
            (:alignment state)
            (let [{:keys [atom bond mode]} (:alignment state)
                  orient? (and bond (not (editor/bond-match-modes mode)))
                  orientation (when-not command
                                (cond atom ({"h" :y "v" :x} lower)
                                      orient? ({"h" :horizontal "v" :vertical "p" :parallel} lower)))]
              (cond
                orientation (do (swap! app-state editor/set-alignment-mode orientation) true)
                (and orient? (not (or command alt?)) (= "a" lower))
                (do (when-let [input (some-> @(:svg-element session) (.closest ".molsketch-editor")
                                              (.querySelector "[data-bond-angle-input]"))]
                      (.focus input #js {:preventScroll true})
                      (.select input))
                    true)
                :else (placement-key session event key lower command finish-alignment!)))
            (:alternative-edit state) (placement-key session event key lower command finish-alternative-group!)
            (:similar-selection state) (placement-key session event key lower command finish-similar-selection!)
            (:number-edit state) (placement-key session event key lower command finish-numbering!)
            (:branch-edit state)
            (if-let [direction (when-not command ({"ArrowLeft" 1 "ArrowRight" -1} key))]
              (do (if (= :rotate (get-in state [:branch-edit :operation]))
                    (swap! app-state editor/step-branch-angle (* direction (if (.-altKey event) 1 30)))
                    (swap! app-state editor/switch-branch-end))
                  true)
              (placement-key session event key lower command finish-branch!))
            (and (= key "?") (not command))
            (open-shortcuts! session)
            (and (canvas-key? session event) (or (= key "ContextMenu") (and (= key "F10") (.-shiftKey event))))
            (item-menu/open-keyboard! app-state alt?)
            nudge?
            (do (swap! app-state editor/nudge key (v/scale direction (if (.-shiftKey event) 10 1)) (.-repeat event)) true)
            (= key "Escape")
            (do (swap! app-state (cond
                                   (:space state) #(-> % editor/cancel (dissoc :space :space-panned?))
                                   (:nudge state) editor/cancel-nudge
                                   (editor/pending-arrow state) editor/cancel-pending-arrow
                                   (:molecular-properties state) #(dissoc % :molecular-properties)
                                   (:pending-open state)
                                   #(-> % (dissoc :pending-open) (editor/report-open "Open cancelled"))
                                   (:paste-placement? state)
                                   #(assoc (dissoc % :paste-placement?) :message "Paste placement cancelled")
                                   (= :template (:tool state)) editor/disarm-template
                                   (= :bridge (:tool state)) editor/cancel-bridge
                                   (= :plus (:tool state)) #(assoc % :tool :arrow :hover nil :message nil)
                                   (= :ring-fill (:tool state)) #(-> % editor/cancel
                                                                 (assoc :tool :select :message "Ring fill tool closed"))
                                   (seq (:pending-imports state)) editor/cancel-imports
                                   :else #(-> % editor/cancel (assoc :selection #{} :hover nil :tool :select)))) true)
            (= key " ") (do (when-not (.-repeat event)
                                (swap! app-state assoc :space (if (.-shiftKey event) :route true))) true)
            (and command (= lower "z"))
            (do (when-not (.-repeat event) (history! session (if (.-shiftKey event) editor/redo editor/undo))) true)
            (and command (= lower "y")) (do (when-not (.-repeat event) (history! session editor/redo)) true)
            (and command (= lower "a")) (do (swap! app-state editor/select-all) true)
            (and command (.-shiftKey event) (not alt?) (= lower "i") (canvas-key? session event))
            (do (when-not (.-repeat event) (swap! app-state editor/invert-selection)) true)
            (and command (.-altKey event) (not (.-shiftKey event))
                 (or (= lower "c") (= "KeyC" (.-code event))))
            (do (when-not (.-repeat event) (copy! session :cdxml true)) true)
            (and command (= lower "c")) (do (copy! session (if (.-shiftKey event) :smiles :svg) true) true)
            (and command (= lower "x")) (do (when-not (.-repeat event) (cut! session)) true)
            (and command (.-shiftKey event) (= lower "v") (canvas-key? session event))
            (do (when-not (.-repeat event) (paste-and-place! session)) true)
            (and command (= lower "k") (.-shiftKey event)) (do (agent-panel/open! app-state) true)
            (and command (= lower "k")) (do (begin-structure-input! session) true)
            (and command (= lower "s")) (do (save! session :native) true)
            (and command (= lower "p")) (do (print! session true) true)
            (and command (= lower "f") (not (or (.-shiftKey event) (.-altKey event))) (seq (:nodes (current session))))
            (do (search-panel/open! app-state) true)
            (and command (= lower "d")) (do (arrange! session :duplicate nil) true)
            (and command (= lower "g")) (do (swap! app-state editor/arrange-selection (if (.-shiftKey event) :ungroup :group) nil) true)
            (and command (#{"+" "=" "-"} key))
            (do (zoom-at! session nil (if (= "-" key) (/ 1 1.25) 1.25)) true)
            (and (#{"Backspace" "Delete"} key) (.-shiftKey event) (not command))
            (do (when-not (.-repeat event) (swap! app-state editor/arm-eraser)) true)
            (#{"Backspace" "Delete"} key)
            (do (when-not (.-repeat event)
                  (swap! app-state #(or (editor/delete-symbol %) (editor/delete-items %)))) true)
            command false
            (and (= :bridge (:tool state)) (bridge-element-keys lower))
            (do (swap! app-state editor/bridge-option :bridge-element (bridge-element-keys lower)) true)
            double-bonds
            (do (when-not (.-repeat event) (swap! app-state editor/set-bond {:double-side double-side} double-bonds)) true)
            (and atom-element atom-item)
            (do (when-not (.-repeat event)
                  (swap! app-state editor/set-atom-key-element atom-item atom-element)) true)
            (and (= lower "m") (.-shiftKey event))
            (do (swap! app-state (if (editor/import-placement? state) editor/toggle-import-style editor/begin-style-edit)) true)
            (and (= key "Enter") (= :bridge (:tool state)))
            (do (swap! app-state editor/place-bridge) true)
            (and (= key "Enter") (= :template (:tool state)))
            (do (swap! app-state editor/place-template (insert-position session) (drawing-modifiers event)) true)
            (= key "Enter")
            (do (edit-at-pointer! session (.-shiftKey event)) true)
            (and (= lower "i") (.-shiftKey event) (not (.-altKey event)))
            (do (when-not (.-repeat event)
                  (let [document (editor/document state)
                        selected (m/inversion-targets document (:selection state))]
                    (if (> (count selected) 1)
                      (preview-stereocentres! session selected :invert)
                      (let [item (or (some->> (editor/pointer-position state) (editor/target state))
                                     (item-menu/keyboard-target state))]
                        (if-let [center (or (editor/stereocentre-target document item) (first selected))]
                          (invert-pointed-stereocentre! session center)
                          (message! session "Choose a stereocentre with a wedge or hashed wedge"))))))
                true)
            (and alt? (not (.-shiftKey event)) (or (= lower "s") (= "KeyS" (.-code event))))
            (do (swap! app-state editor/stereo-group-shortcut) true)
            (and (= lower "s") (.-shiftKey event)) (do (swap! app-state editor/begin-stereo-edit) true)
            (and (= lower "e") (.-shiftKey event)) (do (swap! app-state editor/begin-condensation) true)
            (and (= lower "p") (.-shiftKey event)) (do (swap! app-state editor/begin-repeat) true)
            (and (= lower "d") (.-shiftKey event)) (do (swap! app-state editor/begin-transform-edit) true)
            (= lower "e") (do (when-not (.-repeat event)
                                (swap! app-state editor/expand-abbreviation-at-pointer)) true)
            charge
            (do (swap! app-state #(editor/adjust-charge (use-pointed-item %) charge true
                                                      (editor/bracket-shortcut-item %))) true)
            (or (= key "‡") (and (= lower "g") (.-shiftKey event) (not (.-altKey event))))
            (do (when-not (.-repeat event)
                  (swap! app-state editor/toggle-transition-state (editor/bracket-shortcut-item state))) true)
            (= key ".") (do (when-not (.-repeat event) (swap! app-state #(editor/cycle-radical (use-pointed-item %)))) true)
            (and (= lower "v") (.-shiftKey event))
            (do (when-not (.-repeat event)
                  (swap! app-state editor/select-molecule (item-menu/keyboard-target state) false)) true)
            (= lower "v") (do (swap! app-state editor/activate-tool :select) true)
            (= lower "u") (do (swap! app-state editor/activate-tool :lasso) true)
            (and (= lower "b") (.-shiftKey event)) (do (swap! app-state editor/arm-bridge) true)
            (= lower "b") (do (swap! app-state #(assoc (editor/activate-tool % :bond) :bond-properties {:order 1 :display :solid})) true)
            (= lower "j") (do (swap! app-state editor/arm-chain) true)
            (= lower "a") (do (swap! app-state editor/arm-arrow (cond (.-shiftKey event) :equilibrium
                                                                     (.-altKey event) :wavy :else :normal) nil) true)
            (= lower "q") (do (swap! app-state editor/arm-arrow (if (.-shiftKey event) :fishhook :normal) :circular) true)
            (and (.-altKey event) (not (.-shiftKey event)) (or (= lower "t") (= "KeyT" (.-code event))))
            (do (when-not (.-repeat event)
                  (let [point (editor/pointer-position state)
                        id (editor/math-id (editor/document state)
                                           (or (some->> point (editor/target state)) (item-menu/keyboard-target state)))]
                    (swap! app-state
                           (if id #(editor/begin-math-edit
                                     (cond-> % (editor/import-placement? %) (editor/activate-tool :math)) point id)
                               #(editor/activate-tool % :math)))))
                true)
            (and (= lower "t") (.-shiftKey event))
            (do (template-panel/open! app-state) true)
            (= lower "t") (do (when-not (or (.-repeat event) (:gesture state))
                                (swap! app-state editor/text-shortcut)) true)
            (= lower "f") (do (if (and (.-shiftKey event) (editor/import-placement? state))
                                (swap! app-state editor/fit-import)
                                (fit! session (.-shiftKey event)))
                              true)
            (and (= lower "l") (.-shiftKey event) (not alt?)
                 (reaction-edit/selected-scheme (editor/document state) (:selection state)))
            (do (when-not (.-repeat event) (swap! app-state editor/begin-reaction-layout)) true)
            (= lower "l") (do (when-not (.-repeat event) (clean! session)) true)
            (= lower "m") (do (when-not (.-repeat event)
                                (toggle-aromatic! session state))
                              true)
            (and (.-altKey event) (or (= lower "r") (= "KeyR" (.-code event))))
            (do (swap! app-state editor/begin-extension) true)
            (and (= lower "r") (.-shiftKey event))
            (do (when-not (.-repeat event) (swap! app-state editor/link-reaction)) true)
            (= lower "r")
            (do (swap! app-state editor/repoint)
                (begin-reaction! session) true)
            (= key "[") (do (rotate! session 15) true)
            (= key "]") (do (rotate! session -15) true)
            (and (= :template (:tool state)) (= lower "x"))
            (do (when-not (.-repeat event) (swap! app-state editor/reverse-template-fusion)) true)
            (#{"x" "y"} lower)
            (do (when-not (.-repeat event) (swap! app-state editor/arrange-selection :reflect (keyword lower))) true)
            (= key "<") (do (swap! app-state editor/arrange-selection :scale (/ 1 1.1)) true)
            (= key ">") (do (swap! app-state editor/arrange-selection :scale 1.1) true)
            (= key "0") (do (when-not (.-repeat event)
                              (if (and (= 1 (count selection)) (= :nodes (ffirst selection)))
                                (swap! app-state editor/sprout-bond (second (first selection)) nil alt?)
                                (message! session "Point at an atom to add a single bond")))
                           true)
            (= key "9") (do (when-not (.-repeat event) (swap! app-state editor/branch-shortcut alt?)) true)
            bond-properties
            (do (when-not (.-repeat event)
                  (swap! app-state #(editor/bond-shortcut (use-pointed-item %) bond-properties alt?))) true)
            ring-key
            (do (when-not (.-repeat event)
                  (swap! app-state editor/graft-ring (js/parseInt ring-key) (.-shiftKey event) (.-altKey event))) true)
            (#{"c" "n" "o" "s" "p" "i"} lower)
            (let [element (if (and (= lower "c") (.-shiftKey event)) :Cl (keyword (str/upper-case lower)))]
              (swap! app-state #(editor/set-element (use-pointed-item %) element (insert-position session))) true)
            :else false)]
      (when handled?
        (track-held-preview-pan! session)
        (.preventDefault event)
        (.stopPropagation event)))))

(defn key-up! [{:keys [app-state] :as session} event]
  (update-gesture-modifiers! session event)
  (when (= (.-key event) (get-in @app-state [:nudge :key]))
    (swap! app-state editor/finish-nudge))
  (when (= " " (.-key event)) (swap! app-state editor/release-space)))

(defn- remember-canvas-release [state area-drag? & [before-selection]]
  (update state :recent-canvas-releases
          (fn [[_ previous]] [previous {:area-drag? area-drag? :before-selection before-selection}])))

(defn- previewed-area-drag? [{:keys [mode area-dragged? selection-preview role-picks]}]
  (and area-dragged? (some? (if (= :reaction-box mode) role-picks selection-preview))))

(defn- same-area-preview? [drag preview]
  (and (identical? (:start drag) (:start preview))
       (= (:selection-operation drag) (:selection-operation preview))))

(defn- record-area-preview! [rendered gesture]
  (let [preview (select-keys gesture [:start :selection-preview :selection-operation])
        previous @rendered]
    (if (and (empty? (:selection-preview preview))
             (seq (:selection-preview previous))
             (same-area-preview? gesture previous))
      (when-not (:clearing? previous)
        ;; Remember the highlights at commit time. Even a brief preview can
        ;; paint before a frame callback runs. Give the empty box its own frame.
        (let [pending (assoc previous :clearing? true)]
          (vreset! rendered pending)
          (js/requestAnimationFrame
           (fn []
             (js/requestAnimationFrame
              #(when (identical? @rendered pending) (vreset! rendered preview)))))))
      (vreset! rendered preview))))

(defn- use-visible-area-selection [{:keys [gesture] :as state} preview]
  (let [{:keys [base selection-preview]} gesture
        visible (:selection-preview preview)]
    (cond-> state
      (and (previewed-area-drag? gesture)
           (same-area-preview? gesture preview)
           (or (not (:clearing? preview)) (empty? selection-preview))
           (not-every? #(editor/in-selection? base selection-preview %) visible))
      (assoc-in [:gesture :selection-preview] visible))))

(defn- finish-area-drag [state rendered]
  (let [state (if (= :reaction-box (get-in state [:gesture :mode]))
                (editor/finish-role-box state)
                (editor/finish-area-selection (use-visible-area-selection state rendered)))]
    (remember-canvas-release state true)))

(defn interrupt-gesture [state rendered]
  (if (previewed-area-drag? (:gesture state))
    (finish-area-drag state rendered)
    (editor/cancel-gesture state)))

(defn leave-editor! [app-state focus-moved? rendered]
  (swap! app-state (fn [state]
                     (let [state (if (get-in state [:structure-preview :apply-after-on-dismiss?])
                                   (cond-> state focus-moved? editor/dismiss-structure-preview)
                                   (dissoc state :structure-preview))
                           state (cond-> (dissoc (touch/clear state) :item-menu :branch-edit)
                                   (:nudge state) editor/finish-nudge)
                           area? (previewed-area-drag? (:gesture state))]
                       (cond-> state
                         area? (finish-area-drag rendered)
                         (and (:gesture state) (not area?)) editor/cancel
                         (get-in state [:reaction-edit :destination-choice]) (editor/finish-reaction-destination nil)
                         (:space state) (dissoc :space :space-panned?))))))

(defn- scale-grip-class [{:keys [id operation opposite point]}]
  (if (= operation :resize-shape)
    (let [angle (v/angle (v/displacement opposite point))]
      (nth ["scale-ew" "scale-nesw" "scale-ns" "scale-nwse"] (mod (js/Math.round (/ angle 45)) 4)))
    (if (even? id) "scale-nwse" "scale-nesw")))

(defn transform-overlay [{:keys [corners top handles outline-only? caption? rotation-pivot]} zoom]
  (let [[x y] (:point (peek handles))
        s (/ editor/transform-grip-half-size zoom)]
    [:g {:aria-hidden true :data-transform-frame true :stroke-width (/ editor/transform-outline-width zoom)}
     [:polygon {:points (drawing/points corners)
                :class (when-not outline-only? "selection-frame-edge")
                :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}
      (when-not outline-only? [:title "Drag the frame to move the selection"])]
     (when-let [[px py] rotation-pivot]
       [:circle {:cx px :cy py :r (/ 4 zoom) :data-rotation-pivot true}])
     (when-not outline-only?
       [:<>
        (drawing/line top [x y] {})
        (for [{:keys [id operation rotation] [x y] :point :as handle} handles]
          (case operation
            :rotate
            ^{:key id} [:circle.transform-grip.rotate-grip {:cx x :cy y :r s :fill "white" :data-transform-handle "rotate"}
                         [:title (if caption? "Rotate caption · [ / ] · Alt frees the angle · Double-click for an exact angle"
                                               "Drag to rotate · Alt frees the angle · Double-click for an exact angle")]]
            :wrap
            ^{:key id} [:rect.transform-grip.wrap-grip
                        {:x (- x (/ s 2)) :y (- y (* 1.5 s)) :width s :height (* 3 s) :rx (/ s 2)
                         :fill "white" :transform (typography/caption-transform [x y] rotation)
                         :data-transform-handle "wrap"}
                        [:title "Drag to change caption wrap width"]]
            :round-shape
            ^{:key id} [:circle.transform-grip.round-grip {:cx x :cy y :r s :fill "#367d80" :stroke "white"
                                                           :data-transform-handle id}
                        [:title "Drag to round corners · Shift snaps to whole points"]]
            ^{:key id} [:rect.transform-grip.scale-grip {:x (- x s) :y (- y s) :width (* 2 s) :height (* 2 s)
                                                        :class (scale-grip-class handle)
                                                        :fill "white" :data-transform-handle id}
                         [:title (cond
                                   (= operation :stretch) "Resize brackets · Alt from centre · Shift keeps proportions"
                                   (some? (:axis-index handle)) (str "Resize " (if (zero? (:axis-index handle)) "width" "height")
                                                                     " · Alt from centre · Shift keeps proportions")
                                   (= operation :resize-shape) "Resize shape · Alt from centre · Shift keeps proportions"
                                   caption? "Resize text · Alt from centre · Shift snaps · Double-click for exact scale"
                                   :else "Drag to resize · Alt from centre · Shift snaps · Double-click for exact scale")]]))])]))

(defn alignment-overlay [{:keys [reference-box reference-bond lengths stroke-style? arrow-stroke? text-size] {[a b] :ends} :guide} zoom]
  (let [pad (/ 3 zoom)]
    [:g {:pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.25 zoom) :fill "none"}
     (when-let [[left top right bottom] reference-box]
       [:rect {:x (- left pad) :y (- top pad) :width (+ (- right left) (* 2 pad))
               :height (+ (- bottom top) (* 2 pad)) :rx pad :data-alignment-target true
               :stroke "#A86B00"
               :data-caption-size-reference (when text-size true)
               :data-bond-style-reference (when stroke-style? true)
               :data-arrow-style-reference (when arrow-stroke? true)}])
     (when-let [[from to] reference-bond]
       (drawing/line from to {:stroke-width (/ 5 zoom) :stroke-linecap "round" :opacity 0.45
                              :stroke "#A86B00"
                              :data-orientation-reference (when-not lengths true)
                              :data-bond-length-reference (when lengths true)}))
     (when (and a b)
       (drawing/line a b {:stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom)) :data-alignment-guide true}))]))

(defn spacing-overlay [{:keys [axis guides]} zoom]
  (let [tick (assoc [0 0] (if (= :x axis) 1 0) (/ 4 zoom))]
    [:g {:aria-hidden true :pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.25 zoom)}
     (for [[a b] guides]
       ^{:key (str a b)} [:g {:data-spacing-guide (name axis)}
                         (drawing/line a b {:data-gap-line true})
                         (drawing/line (v/displacement tick a) (v/translate a tick) {})
                         (drawing/line (v/displacement tick b) (v/translate b tick) {})])]))

(defn bond-end-labels [document id fixed zoom]
  (let [ends (m/ends (get-in document [:bonds id]))
        [a b] (map #(get-in document [:nodes % :pos]) ends)
        [dx dy] (v/displacement a b)
        offset (v/normalize [dy (- dx)] (/ 12 zoom))]
    [:g {:pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.5 zoom)}
     (for [[i position] (map-indexed vector [a b])
           :let [[x y] (v/translate position offset)
                 fixed? (= fixed (get ends i))]]
       ^{:key i}
       [:g {:data-bond-end (inc i) :data-fixed-bond-end (when fixed? true)}
        [:circle {:cx x :cy y :r (/ 7 zoom) :fill (if fixed? "#367d80" "white")}]
        [:text {:x x :y (+ y (/ 3.4 zoom)) :font-size (/ 10 zoom) :text-anchor "middle"
                :fill (if fixed? "white" "#345e5c") :stroke "none"} (inc i)]])]))

(defn- highlighted-bond-primitives [shape colour]
  (let [highlight (fn [paint] (if (and paint (not= paint "none")) colour "none"))]
    (for [[tag attributes :as primitive] (drawing/bond-primitives shape)]
      (with-meta [tag (-> attributes (update :stroke highlight) (update :fill highlight))]
        (meta primitive)))))

(defn bond-highlight [document id colour & [reveal?]]
  (when-let [shape (get (drawing/bond-artwork document (not reveal?)) id)]
    [:g {:data-bond-highlight id :opacity 0.85} (highlighted-bond-primitives shape colour)]))

(defn text-highlight [[left top right bottom] zoom id colour & [marker?]]
  (let [padding (/ 3 zoom)]
    [:rect {:x (- left padding) :y (- top padding) :rx (/ 2 zoom)
            :width (+ (- right left) (* 2 padding)) :height (+ (- bottom top) (* 2 padding))
            :fill colour :fill-opacity 0.08 :stroke-opacity 0.7
            (if marker? :data-stereo-highlight :data-text-highlight) id}]))

(defn- atom-label-obstruction-overlay [document labels attr zoom]
  (let [colour "#A86B00"]
    (for [id labels
          :let [[a b] (:box (drawing/label-layout document id))]]
      ^{:key id} [:g {attr id :pointer-events "none" :fill "none" :stroke colour :stroke-width (/ 1.4 zoom)}
                  (text-highlight (into a b) zoom nil colour)])))

(defn- mechanism-obstruction [document id]
  (let [arrow (get-in document [:objects id])]
    [:g {:data-stationary-mechanism-obstacle id :pointer-events "none" :aria-hidden true}
     (arrows/render arrow (assoc (drawing/style document arrow) :color "#A86B00"))]))

(defn- bond-obstruction-overlay [document bonds attr]
  (for [id bonds] ^{:key id} [:g {attr id} (bond-highlight document id "#A86B00" true)]))

(defn- unpainted-bond-overlay [document bonds zoom]
  (when (seq bonds)
    (let [labelled (into #{} (comp (mapcat #(m/ends (get-in document [:bonds %])))
                                  (filter #(seq (drawing/atom-runs document %)))) bonds)]
      [:g {:aria-hidden true :pointer-events "none"}
       (bond-obstruction-overlay document bonds :data-style-obstructed-bond)
       (atom-label-obstruction-overlay document labelled :data-style-obstructing-label zoom)])))

(defn- obstruction-overlay [document {:keys [nodes objects mechanism-arrows outline-arrows?]} label-attr artwork-attr zoom]
  [:g {:pointer-events "none"}
   (atom-label-obstruction-overlay document nodes label-attr zoom)
   (for [id mechanism-arrows] ^{:key id} (mechanism-obstruction document id))
   (for [id objects :let [object (get-in document [:objects id])]]
     ^{:key id} [:g {artwork-attr id :stroke "#A86B00" :stroke-width (/ 1.4 zoom)}
                 (if (= :arrow (:kind object))
                   [:g {:fill (if outline-arrows? "none" "#A86B00") :stroke-linejoin "round"}
                    (for [[index contour] (map-indexed vector (mapcat :contours (drawing/arrow-paint-regions document object)))]
                      ^{:key index} [:polygon {:points (drawing/points contour)}])]
                   (text-highlight (picking/object-box document id) zoom id "#A86B00"))])])

(defn- layout-overlap-overlay [base proposal {:keys [covered-labels molecule-overlap artwork-overlap atom-id]} zoom]
  (when (or (seq covered-labels) molecule-overlap artwork-overlap)
    (let [moved (into #{} cat (concat (:moved molecule-overlap) (:moved artwork-overlap)))
          atom-items (when (and base (moved atom-id))
                       (into [[:nodes atom-id]]
                             (keep (fn [[id bond]] (when (contains? (:nodes bond) atom-id) [:bonds id])))
                             (:bonds base)))
          source (when base (or atom-items (m/molecular-items base (into #{} (filter (:nodes base)) moved))))
          boxes (distinct (map (fn [atoms]
                                (if (and atom-items (contains? atoms atom-id))
                                  (arrange/arrangement-bounds proposal atom-items base)
                                  (drawing/bounds proposal atoms [])))
                               (concat (:molecules molecule-overlap) (:molecules artwork-overlap))))]
      [:g {:pointer-events "none" :aria-hidden true
           :data-layout-molecule-overlap (when molecule-overlap true)}
       (atom-label-obstruction-overlay proposal covered-labels :data-layout-covered-label zoom)
       (for [box boxes]
         ^{:key box}
         [:g {:stroke "#A86B00" :stroke-width (/ 1.5 zoom)}
          (text-highlight box zoom nil "#A86B00")])
       (when artwork-overlap
         [obstruction-overlay proposal artwork-overlap nil :data-layout-artwork-overlap zoom])
       (when base
         [:g {:opacity 0.5 :data-layout-original-position true}
          (for [[kind id :as item] (sort source)
                :let [shape (case kind
                              :bonds (bond-highlight base id "#367d80" true)
                              :nodes (drawing/atom-label base id))]
                :when shape]
            (with-meta shape {:key item}))
          (for [id (:moved-objects artwork-overlap) :when (contains? (:objects base) id)]
            ^{:key id}
            [:g {:stroke "#367d80" :stroke-width (/ 1.5 zoom) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}
             (text-highlight (picking/object-box base id) zoom id "#367d80")])])])))

(defn bridge-overlay [document state zoom]
  (let [{:keys [start end]} (:bridge state)
        start (or (get-in state [:gesture :bridge-start]) start)
        {preview :document {:keys [ends]} :options :keys [atoms bonds bridge-collision]} (editor/bridge-preview state)
        document (or preview document)
        colour "#367d80"
        index (:bridge-index state)]
    [:g {:aria-hidden true}
     (when preview
       [:g {:data-bridge-preview true}
        (for [id bonds]
          (with-meta (bond-highlight preview id colour) {:key id}))])
     (when-let [id (get atoms index)]
       (let [[x y] (get-in document [:nodes id :pos])
             {:keys [runs box]} (drawing/label-layout document id)]
         [:g {:data-bridge-atom (inc index)}
          (if (seq runs)
            (text-highlight (apply into box) zoom id colour)
            [:circle {:cx x :cy y :r (/ 7 zoom) :fill "none" :stroke colour
                      :stroke-width (/ 1.4 zoom)}])]))
     (when-let [{:keys [marks artwork]} bridge-collision]
       (let [amber "#A86B00"
             dash (str (/ 4 zoom) " " (/ 3 zoom))]
         [:g {:data-bridge-preview "blocked" :stroke amber}
          (for [[i {:keys [axis box]}] (map-indexed vector marks)]
            ^{:key i}
            (if-let [[from to] axis]
              (drawing/line from to {:stroke-dasharray dash})
              (text-highlight box zoom nil amber)))
          (for [id artwork
                :let [box (or (:box (picking/painted-artwork-outline (get-in document [:objects id])))
                              (picking/object-box document id))]]
            ^{:key id}
            [:g {:data-bridge-artwork id} (text-highlight box zoom id amber)])]))
     (for [[label id] [["start" start] ["end" (or end (second ends))]]
           :let [[x y] (get-in document [:nodes id :pos])] :when x
           :let [{:keys [runs box]} (drawing/label-layout document id)]]
       ^{:key label}
       [:g {:data-bridgehead label}
        (if (seq runs)
          (text-highlight (into (first box) (second box)) zoom id colour)
          [:circle {:cx x :cy y :r (/ 6 zoom)}])])]))

(defn item-highlight [document [kind id] zoom & [{:keys [erase? painted? colour scope-preview?]}]]
  (let [colour (or colour (if erase? "#B53D36" "#367d80"))]
    (case kind
      :nodes (when-let [[x y] (get-in document [:nodes id :pos])]
               (let [{:keys [runs box]} (drawing/label-layout document id)
                     atom (if (seq runs) (text-highlight (into (first box) (second box)) zoom id colour)
                            [:circle {:cx x :cy y :r 4.5 :opacity 0.65 :data-atom-highlight id}])]
                 (if-let [[a b] (get-in (drawing/stereo-label-layouts document) [id :box])]
                   [:g atom (text-highlight (into a b) zoom id colour true)]
                   atom)))
      :bonds (bond-highlight document id colour)
      :objects (let [object (get-in document [:objects id])]
                 (case (:kind object)
                   (:text :plus) (if-let [definition (m/alternative-definition document [:objects id])]
                                   (when-let [frame (drawing/alternative-frame document definition {:color colour :line-width (/ 2 zoom)})]
                                     (assoc frame 1 {:data-alternative-highlight id}))
                                   (if-let [transform (typography/caption-transform (:pos object) (:rotation object 0))]
                                     (let [[a b] (or (typography/bounds (drawing/style document object) object
                                                                        (captions/runs object) (:pos object))
                                                     (repeat 2 (:pos object)))]
                                       (assoc-in (text-highlight (into a b) zoom id colour) [1 :transform] transform))
                                     (text-highlight (picking/object-box document id) zoom id colour)))
                   :arrow (when (or erase? scope-preview?)
                            [:g {:data-arrow-highlight id}
                             (arrows/render object (assoc (drawing/style document object) :color colour))])
                   :bracket (if (and erase? (seq (:bracket-peers object)))
                              (let [mark (assoc-in object [:style :color] colour)]
                                (assoc (drawing/bracket-artwork document id mark (drawing/style document mark))
                                       1 {:data-bracket-highlight id}))
                              (text-highlight (picking/object-box document id) zoom id colour))
                   (:svg-artwork :raster-artwork :math-formula)
                   (let [attrs {:stroke colour :stroke-opacity 0.7 :data-artwork-highlight id}]
                     (if-let [contours (when painted? (:contours (picking/painted-artwork-outline object)))]
                       [:path (assoc attrs :d (str/join " " (map #(str "M" (drawing/points %) "Z") contours)))]
                       [:polygon (assoc attrs :points (drawing/points (shapes/corners object)))]))
                   :shape (let [[tag attrs] (shapes/artwork object (drawing/style document object))]
                            [tag (cond-> (assoc attrs :fill "none" :stroke colour :data-shape-highlight id
                                                :stroke-width (if erase? (max (/ 2 zoom) (:stroke-width attrs)) (/ 2 zoom)))
                                   (not erase?) (dissoc :stroke-dasharray))])
                   nil))
      nil)))

(defn- import-drop-overlay [document {:keys [point target]} zoom]
  (let [[kind info] target
        contact (:contact info)
        dash (str (/ 3 zoom) " " (/ 2 zoom))]
    [:g {:data-import-drop (name (or kind :free)) :pointer-events "none" :aria-hidden true
         :stroke "#367d80" :stroke-width (/ 1.5 zoom) :fill "none"}
     (if (#{:nodes :bonds} kind)
       (item-highlight document target zoom)
       (let [[x y] (or contact point)]
         [:<>
          (when contact (drawing/line point contact {:stroke-dasharray dash}))
          [:circle {:cx x :cy y :r (/ 5 zoom) :stroke-dasharray (when-not contact dash)
                    :data-import-drop-role (some-> info :role name)}]]))]))

(defn- import-drop-hint [{:keys [preview? target]}]
  (let [[kind info] target]
    (case kind
      :nodes "Drop to preview a join at this atom"
      :bonds "Drop to preview a fusion on this bond"
      :reagent (str "Drop to preview a reagent " (name (:role info)) " the arrow")
      (if preview? "Drop to preview placement here" "Drop to insert here · Hold Shift to preview placement"))))

(defn- separator-highlights [{:keys [gap box]} zoom]
  (let [padding (/ 5 zoom)
        dash (str (/ 4 zoom) " " (/ 3 zoom))]
    (for [[i [l t r b :as neighbour]] (map-indexed vector gap) :when neighbour
          :let [new? (= box neighbour)]]
      ^{:key i}
      [:rect {:x (- l padding) :y (- t padding) :width (+ (- r l) (* 2 padding))
              :height (+ (- b t) (* 2 padding)) :rx padding
              :data-separator-participant (if new? "new" "existing")
              :stroke-dasharray dash :stroke-opacity (if new? 1 0.6)}])))

(defn- selection-region [tag geometry colour]
  (let [attrs (assoc geometry :vector-effect "non-scaling-stroke" :stroke-linejoin "round")]
    [:g {:pointer-events "none" :data-selection-region (name tag)}
     [tag (assoc attrs :fill "none" :stroke "white" :stroke-width 3 :stroke-opacity 0.85)]
     [tag (assoc attrs :stroke colour :stroke-width 1 :stroke-dasharray "4 4"
                      :fill colour :fill-opacity 0.06)]]))

(defn- rectangle-region [{[x1 y1] :start [x2 y2] :last} colour]
  (selection-region :rect {:x (min x1 x2) :y (min y1 y2) :width (abs (- x2 x1)) :height (abs (- y2 y1))}
                    colour))

(defn- selected-group-outlines [document roots]
  [:<>
   (for [[kind id :as item] roots :when (= :groups kind)
         :let [members (set (groups/leaves (:groups document) item))
               [l t r b] (arrange/bounds document members) padding 3]]
     ^{:key (str "group" id)} [:rect {:x (- l padding) :y (- t padding) :width (+ (- r l) (* 2 padding))
                                       :height (+ (- b t) (* 2 padding)) :stroke-dasharray "2 2" :data-selected-group id}])])

(defn- selected-item-outlines [document roots hover zoom painted? import-target _ink-revision & [scope-preview?]]
  ;; The trace can move without changing which artwork it encloses.
  [:<>
   (for [[kind id :as item] (conj roots hover) :when kind
         :let [shape (item-highlight document item zoom {:painted? painted? :scope-preview? scope-preview?})] :when shape]
     (with-meta (if (= item import-target)
                  [:g {:data-import-join-preview (name kind) :aria-hidden true} shape]
                  shape)
       {:key (str (name kind) id)}))])

(defn- arrow-obstruction-overlay [document obstacles zoom]
  (for [[kind id :as item] obstacles]
    (case kind
      :bonds ^{:key item} [:g {:data-curve-bond id} (bond-highlight document id "#A86B00")]
      :charges ^{:key item} [:g {:data-curve-charge id}
                             (for [mark (drawing/atom-symbols document id)
                                   :when (symbols/charge-signs (:symbol mark))]
                               ^{:key (:symbol mark)}
                               (text-highlight (apply into (symbols/bounds mark)) zoom nil "#A86B00"))]
      :lone-pairs (let [[atom index] id
                        mark (nth (drawing/atom-symbols document atom) index nil)]
                    (when mark
                      ^{:key item} [:g {:data-overlap-lone-pair true :stroke "#A86B00"}
                                    (text-highlight (apply into (symbols/bounds mark)) zoom nil "#A86B00")]))
      :nodes (let [[a b] (:box (drawing/label-layout document id))]
               ^{:key item} [:g {:data-curve-label id :stroke "#A86B00"}
                             (text-highlight (into a b) zoom nil "#A86B00")])
      :molecule ^{:key item} [:g {:data-arrow-molecule true :stroke "#A86B00"}
                              (text-highlight (drawing/bounds document id []) zoom nil "#A86B00")]
      :stationary-arrow (with-meta (mechanism-obstruction document id) {:key item})
      :objects (when-let [shape (item-highlight document item zoom {:painted? true})]
                 ^{:key item} [:g {:data-arrow-artwork id} (assoc-in shape [1 :stroke] "#A86B00")]))))

(defn- participant-outlines [highlights error zoom]
  (for [{:keys [kind item] [l t r b] :box} highlights
        :let [padding (/ 4 zoom)]]
    ^{:key [kind item]}
    [:rect {:x (- l padding) :y (- t padding) :width (+ (- r l) (* 2 padding))
            :height (+ (- b t) (* 2 padding)) :rx padding
            :data-arrow-participant (when (#{:reactant :product} kind) (name kind))
            :data-arrow-separator (when (= :separator kind) item)
            :data-arrow-condition (when (#{:above :below} kind) (name kind))
            :stroke (when error "#A86B00") :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}]))

(defn- context-highlight [document [kind id :as target] zoom preview?]
  (let [object (get-in document [:objects id])
        colour (if preview? "#A86B00" "#367d80")]
    [:g {:data-menu-target (when-not preview? (name kind)) :data-menu-item id
         :data-menu-preview (when preview? true) :stroke colour :aria-hidden true}
     (cond
       (= :bonds kind) (bond-highlight document id colour true)
       (= :ring-face kind) [:polygon {:points (drawing/points (ring-fills/points document id))
                                     :fill "none" :stroke-width (/ 1.5 zoom)}]
       (= :arrow (:kind object)) (arrows/render object (assoc (drawing/style document object) :color colour))
       :else (item-highlight document target zoom {:colour colour}))]))

(defn- atom-contact-outline [document id zoom radius marker]
  (let [{:keys [runs] [[left top] [right bottom]] :box} (drawing/label-layout document id)]
    (if (seq runs)
      (let [padding (/ 3 zoom)]
        [:rect (assoc marker :x (- left padding) :y (- top padding) :rx padding
                      :width (+ (- right left) (* 2 padding)) :height (+ (- bottom top) (* 2 padding)))])
      (let [[x y] (get-in document [:nodes id :pos])]
        [:circle (assoc marker :cx x :cy y :r (/ radius zoom))]))))

(defn- grouping-preview [document state]
  (let [{:keys [base selection items]} (:grouping-preview state)]
    (when (and (identical? base document) (identical? selection (:selection state))) items)))

(defn overlay [document state fill-target id-prefix]
  (let [bridge? (= :bridge (:tool state))
        erase? (= :erase (:tool state))
        painting-element? (= :element (get-in state [:gesture :mode]))
        moving-mark? (#{:symbol-move :lone-pair} (get-in state [:gesture :mode]))
        existing-bond (get-in state [:gesture :bond-target :bond])
        painting-bond? (or existing-bond (get-in state [:gesture :painted-bonds]))
        menu (:item-menu state)
        similar (:similar-selection state)
        inspection (or (:sdf-edit state) (:molecular-properties state))
        selection-preview (or (:selection-preview menu) (:matches similar) (grouping-preview document state)
                              (when (identical? (:base inspection) document) (:items inspection)))
        branch-preview? (:add-branches? menu)
        menu-target (:target menu)
        menu-preview (:preview menu)
        pointed-context? (or menu-target (:atom-mark menu))
        selecting-area? (#{:box :lasso} (get-in state [:gesture :mode]))
        region-colour (if (= :subtract (get-in state [:gesture :selection-operation])) "#B53D36" "#367d80")
        drop-join? (and (editor/import-placement? state) (get-in state [:template :snap-after-drop?]))
        placing-template? (and (= :template (:tool state)) (not (some (:template state) [:branch :import-source])))
        editing-bonds (or (get-in state [:bond-edit :ids]) (some-> (get-in state [:bond-edit :id]) vector))
        editing-arrows (or (get-in state [:arrow-edit :ids]) (some-> (get-in state [:arrow-edit :id]) vector))
        formatting-captions (get-in state [:caption-format :ids])
        editing-repeat (:repeat-edit state)
        transforming (when (#{:transform :artwork-size} (get-in state [:transform-edit :kind]))
                       (get-in state [:transform-edit :selection]))
        selected (cond
                   selection-preview selection-preview
                   editing-arrows (into #{} (map #(vector :objects %)) editing-arrows)
                   formatting-captions (into #{} (map #(vector :objects %)) formatting-captions)
                   (seq editing-bonds) (into #{} (map #(vector :bonds %)) editing-bonds)
                   transforming transforming
                   editing-repeat #{}
                   :else
                   (when-not (or bridge? erase? painting-element? painting-bond? moving-mark? pointed-context? branch-preview? drop-join? (:math-edit state)
                                 placing-template? (#{:ring :ring-fill} (:tool state)))
                     (or (get-in state [:gesture :selection-preview]) (:selection state))))
        following-step (when-not branch-preview? (editor/selected-following-step state))
        condition-drop (:condition-drop (or (:gesture state) (:template-preview state)))
        frame (when-not (or pointed-context? selection-preview similar (seq editing-bonds) editing-arrows formatting-captions editing-repeat
                            moving-mark? (:math-edit state) branch-preview?)
                (when-let [frame (editor/selection-frame (cond-> state transforming (assoc :selection transforming)))]
                  (cond-> frame (or condition-drop transforming) (assoc :outline-only? true))))
        [active-arrow active-grip] (when-not (or pointed-context? frame similar branch-preview? transforming)
                                     (editor/active-arrow-handle state))
        zoom (get-in state [:view :zoom])
        roots (cond
                (or selection-preview (every? #(= :bonds (first %)) selected)) selected
                (not frame) (groups/roots (:groups document) selected))
        editing? (or (:atom-edit state) (:text-edit state) (:math-edit state))
        curve-start (:curve-start state)
        pending (editor/pending-arrow state)
        pending-source (:contact pending)
        reaction-source (get-in state [:arrow-placement :reaction-source])
        reaction-link (or (get-in state [:gesture :reaction-link]) (get-in state [:arrow-placement :reaction-link]))
        curve-contacts (distinct (or (get-in state [:gesture :curve-contacts])
                                     (get-in state [:arrow-placement :contacts])))
        source-point (some-> pending-source editor/curve-contact-point)
        contact-state (if (or (get-in state [:gesture :curve-error]) (get-in state [:arrow-placement :error]))
                        "blocked" true)
        bond-preview (:bond-hover-preview state)
        hover (when-not (or selecting-area? selection-preview bridge? editing? editing-bonds editing-arrows formatting-captions
                            painting-bond? curve-start pending-source reaction-source pointed-context? (:existing? bond-preview))
                (:hover state))]
   [:g {:pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.5 zoom) :fill "none"}
   (when-not (or (:gesture state) editing?)
     (let [chosen (or (:atom-mark menu) (editor/selected-symbol state))
           hovered (when-not pointed-context? (editor/hover-symbol state))]
       (for [{[a b] :box :as mark} (distinct (remove nil? [chosen hovered]))]
         ^{:key [(:atom mark) (:index mark) (:bracket mark)]}
         [:g {:data-symbol-hover (when (= mark hovered) true)
              :data-symbol-selected (when (= mark chosen) true)
              :data-erase-target (when erase? (name (:symbol mark)))
              :stroke (when erase? "#B53D36")}
          (text-highlight (into a b) zoom nil (if erase? "#B53D36" "#367d80"))])))
   (when-not (:existing? bond-preview)
     (when-let [bonds (or (:bonds bond-preview) (some-> (:bond bond-preview) vector))]
       [:g {:data-bond-hover-preview true :opacity 0.52}
        (for [id bonds :let [[_ _ strokes] (drawing/bond (:document bond-preview) id)]]
          ^{:key id} [:g strokes])]))
   (when-let [{:keys [strokes obstacles] obstacle-source :document} (or (get-in state [:gesture :bond-collision])
                                                                       (:bond-collision bond-preview))]
     [:g {:data-bond-preview "blocked"}
      [:g {:opacity 0.65} (mapcat #(highlighted-bond-primitives % "#A86B00") strokes)]
      (obstruction-overlay obstacle-source obstacles :data-bond-label :data-bond-artwork zoom)])
   (when existing-bond
     [:g {:data-existing-bond-target existing-bond}
      (bond-highlight document existing-bond "#A86B00")])
   (let [{:keys [mode target ring-drop-target preview error]} (:gesture state)
         hover-preview (:ring-preview state)
         [kind id] (if (= :ring mode) target (when hover-preview (:target hover-preview (:hover state))))]
     (cond
       (and preview ring-drop-target)
       [:g {:data-ring-drop-target (name (first ring-drop-target)) :aria-hidden true}
        (item-highlight document ring-drop-target zoom)]
       (= :bonds kind)
       [:g {:data-ring-fusion-target id :aria-hidden true}
        (bond-highlight document id (if (or error (:error hover-preview)) "#A86B00" "#367d80"))]
       (= :nodes kind)
       [:g {:data-ring-atom-target id :aria-hidden true}
        (item-highlight document [:nodes id] zoom)]))
   (when-let [{:keys [points link new-edges double-strokes preview-bonds attachment circle]} (:ring-preview state)]
     (let [colour (editor/drawing-colour state)
           dash (str (/ 4 zoom) " " (/ 3 zoom))]
       (if (seq preview-bonds)
         [:g {:data-ring-preview true}
          (for [id preview-bonds]
            ^{:key id}
            [:g {:data-ring-link-preview (when (= id attachment) true)}
             (bond-highlight document id colour)])]
         [:g {:stroke colour}
          (when points
            [:polygon {:points (drawing/points points) :stroke (when (seq new-edges) "none") :stroke-dasharray dash
                       :fill colour :fill-opacity 0.07 :data-ring-preview true}])
          (for [[i [from to]] (map-indexed vector new-edges)]
            ^{:key i} (drawing/line from to {:stroke-dasharray dash :data-ring-new-edge true}))
          (when circle [:g {:opacity 0.56 :data-ring-circle-preview true} circle])
          (for [[i [_ attrs]] (map-indexed vector double-strokes)]
            ^{:key (str "ring-double-" i)}
            [:line (assoc (dissoc attrs :stroke :stroke-width) :data-ring-double-preview true)])
          (when-let [[from to] link]
            (drawing/line from to {:stroke-dasharray dash :data-ring-link-preview true}))])))
   (when-let [{:keys [points link crossing-bonds overlapping-artwork overlapping-labels enclosed-atoms occupied-face template-edges
                     template-artwork chain-edges colliding-atoms mechanism-arrows blocking-arrows double-strokes circle]
              collision-document :document}
              (or (get-in state [:gesture :chain-collision])
                  (get-in state [:gesture :ring-collision])
                  (get-in state [:gesture :join-preview :ring-collision])
                  (get-in state [:ring-preview :ring-collision])
                  (get-in state [:template-preview :ring-collision]))]
     (let [document (or collision-document document)
           colour "#A86B00"
           dash (str (/ 4 zoom) " " (/ 3 zoom))]
       [:g {(if chain-edges :data-chain-preview :data-ring-preview) "blocked" :stroke colour}
        (when occupied-face
          [:polygon {:points (drawing/points occupied-face) :fill colour :fill-opacity 0.14
                     :data-ring-occupied-side true}])
        (when points [:polygon {:points (drawing/points points) :stroke-dasharray dash :fill colour :fill-opacity 0.07}])
        (when-let [ink (not-empty (cond-> (vec double-strokes) circle (conj circle)))]
          [:g {:data-ring-blocked-ink true} (highlighted-bond-primitives [:g {} ink] colour)])
        (for [[i [from to]] (map-indexed vector chain-edges)]
          ^{:key i} (drawing/line from to {:stroke-dasharray dash}))
        (when template-artwork
          [:g {:data-template-blocked-artwork true :opacity 0.36 :pointer-events "none" :aria-hidden true}
           (for [id (drawing/object-paint-order template-artwork)]
             (with-meta (drawing/object template-artwork id (str id-prefix "-blocked-template")) {:key id}))])
        (for [[i [from to]] (map-indexed vector template-edges)]
          ^{:key i} (drawing/line from to {:stroke-dasharray dash :data-template-blocked-edge true}))
        (when-let [[from to] link]
          (drawing/line from to {:stroke-dasharray dash}))
        (for [id crossing-bonds]
          ^{:key id}
          [:g {(if chain-edges :data-chain-crossing :data-ring-crossing) id} (bond-highlight document id colour)])
        (for [id mechanism-arrows] ^{:key id} (mechanism-obstruction document id))
        (for [id blocking-arrows :let [arrow (get-in document [:objects id])]]
          ^{:key id} [:g {:data-template-blocking-arrow id}
                      (arrows/render arrow (assoc (drawing/style document arrow) :color colour))])
        (for [id overlapping-artwork]
          ^{:key id}
          [:g {(if chain-edges :data-chain-artwork :data-ring-artwork) id}
           (text-highlight (picking/object-box document id) zoom id colour)])
        (for [id (into (into (or enclosed-atoms #{}) colliding-atoms) overlapping-labels)
              :let [[x y] (get-in document [:nodes id :pos])
                    {:keys [runs box]} (drawing/label-layout document id)]]
          ^{:key id}
          [:g {:data-chain-collision (when chain-edges id)
               :data-ring-contact (when (and (not chain-edges) (contains? colliding-atoms id)) id)
               :data-ring-enclosure (when (contains? enclosed-atoms id) id)}
           (if (seq runs)
             (text-highlight (into (first box) (second box)) zoom id colour)
             [:circle {:cx x :cy y :r (/ 5 zoom)}])])]))
   (when-let [{:keys [mark link error]} (:plus-preview state)]
     [:g {:opacity 0.65 :data-plus-preview true :data-plus-link (some-> link :role name)}
      (drawing/plus-artwork mark (cond-> (drawing/style document mark) error (assoc :color "#A86B00")))
      (separator-highlights link zoom)])
   (when-let [link (get-in state [:gesture :plus-drop])]
     [:g {:opacity 0.65 :data-plus-drop (name (:role link))}
      (separator-highlights link zoom)])
   (when-let [points (if-let [face (get-in state [:structure-preview :ring-fill-edit :face])]
                      (ring-fills/points document face)
                      (:points fill-target))]
     [:polygon {:points (drawing/points points) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))
                :stroke-opacity 0.65 :fill "none" :data-ring-fill-target true}])
   (when-let [face (get-in state [:structure-preview :circle-edit :face])]
     [:polygon {:points (drawing/points (ring-fills/points document face))
                :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom)) :stroke-opacity 0.65 :data-circle-edit-target true}])
   (for [[_ id :as item] (:bracket-items editing-repeat)
         :let [bracket (get-in document item)] :when bracket
         :let [style (drawing/style document bracket)
               stroke (nth (drawing/bracket-artwork document id bracket style) 2)]]
     (with-meta (update stroke 1 assoc :stroke "#367d80" :opacity 0.35
                        :stroke-width (+ (:line-width style) (/ 3 zoom)))
       {:key id}))
   (when-let [points (when (and (#{:select :lasso} (:tool state)) (not (or menu editing? (:gesture state))))
                       (get-in state [:ring-interior-hover :points]))]
     [:polygon {:points (drawing/points points) :stroke-opacity 0.6 :data-ring-interior-hover true}])
   [selected-group-outlines document roots]
   (when menu-target (context-highlight document menu-target zoom false))
   (when (and menu-preview (not= menu-preview menu-target))
     (context-highlight document menu-preview zoom true))
   (if erase?
     (when hover
       (let [peers (get-in document (conj hover :bracket-peers))
             items (if (seq peers) (map #(vector :objects %) (sort peers)) [hover])]
         (into [:g {:stroke "#B53D36" :data-erase-target (name (first hover)) :aria-hidden true}]
               (keep (fn [item]
                       (when-let [shape (item-highlight document item zoom {:erase? true})]
                         (with-meta shape {:key (second item)})))) items)))
     (when-not editing?
       (if selection-preview
         [:g {:data-selection-preview true :aria-hidden true}
          [selected-item-outlines document roots nil zoom false nil nil true]]
         [selected-item-outlines document roots hover zoom selecting-area?
          (when (and drop-join? (get-in state [:template-preview :document]))
            (get-in state [:template-preview :target]))
          (when selecting-area? (raster-ink/revision))])))
   (when-let [reference (:reference similar)]
     (let [box (arrange/bounds document #{reference})
           colour "#A86B00"]
       [:g {:data-similar-reference (pr-str reference) :stroke colour}
        (text-highlight box zoom nil colour)]))
   (when (and similar (:hover state) (not= (:hover state) (:reference similar)) selection-preview)
     (item-highlight document (:hover state) zoom))
   (when frame [transform-overlay frame (get-in state [:view :zoom])])
   (when bridge? [bridge-overlay document state zoom])
   (when-let [[a b] (editor/bridge-guide state)]
     (drawing/line a b {:stroke-dasharray "2 2" :opacity 0.6 :data-bridge-guide true}))
   (when-let [{:keys [atom mark dots radius visible-point] :as contact}
              (or curve-start pending-source)]
     [:g {:data-curve-start (when curve-start (cond mark (name (:symbol mark)) atom "atom" :else "bond"))
          :data-pending-curve-source (when pending-source true)
          :data-curve-contact (when (some #{source-point} curve-contacts) contact-state)
          :stroke (when (and pending-source (= "blocked" contact-state)) "#A86B00")
          :aria-hidden true}
      (cond
        (and mark (nil? visible-point)) (text-highlight (v/segment-box [(first dots) (peek dots)] radius) zoom nil "#367d80")
        atom (item-highlight document [:nodes atom] zoom)
        :else (let [[x y] (editor/curve-contact-point contact)]
                [:circle {:cx x :cy y :r (/ 5 zoom) :stroke-width (/ 1.5 zoom)}]))])
   (for [[x y :as point] curve-contacts :when (not= point source-point)]
     ^{:key point}
     [:circle {:cx x :cy y :r (/ 5 zoom) :stroke-width (/ 1.5 zoom)
               :stroke (when (= "blocked" contact-state) "#A86B00") :data-curve-contact contact-state}])
   (when reaction-source
     [:g {:data-reaction-arrow-source (if pending "pending" "hover") :aria-hidden true}
      (when-not (seq (:highlights reaction-link))
        (participant-outlines [reaction-source] nil zoom))])
   (when-let [{:keys [highlights error]} reaction-link]
     (participant-outlines highlights error zoom))
   (arrow-obstruction-overlay document (or (get-in state [:gesture :curve-obstacles])
                                           (get-in state [:template-preview :curve-obstacles])
                                           (get-in state [:arrow-placement :obstacles])
                                           (get-in state [:arrow-edit :obstacles])
                                           (get-in state [:nudge :obstacles])
                                           (when-not (get-in state [:transform-edit :allow-overlap?])
                                             (get-in state [:transform-edit :obstacles]))
                                           (map #(vector :objects %) (get-in state [:gesture :reaction-link :artwork])))
                              zoom)
   (when-let [{[x y] :contact :keys [role]} condition-drop]
     [:circle {:cx x :cy y :r (/ 5 zoom) :data-condition-drop (name role)}])
   (when-let [[x y] (get-in state [:caption-condition :contact])]
     [:circle {:cx x :cy y :r (/ 5 zoom) :data-condition-placement (name (get-in state [:caption-condition :side]))}])
   (when-let [id (get-in state [:gesture :connect-to])]
     (atom-contact-outline document id zoom 7 {:data-connect-to id :stroke-width (/ 2 zoom)}))
   (when-let [{:keys [target error kind vertex]} (get-in state [:gesture :join-preview])]
     (let [status (if error "invalid" "ready")
           marker (cond-> {:stroke (if error "#E54438" "#367d80")}
                    error (assoc :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom))))]
       (if (= :bonds kind)
         (let [[a b] (m/ends (get-in document [:bonds target]))
               from (get-in document [:nodes a :pos]) to (get-in document [:nodes b :pos])]
           (drawing/line from to (assoc marker :stroke-width (/ 4 zoom) :opacity 0.85 :data-ring-join status)))
         (atom-contact-outline document (or vertex target) zoom 8 (assoc marker :data-atom-join status)))))
   (for [{:keys [axis ends]} (get-in state [:gesture :guides])
         :let [[a b] ends zoom (get-in state [:view :zoom])]]
     (with-meta (drawing/line a b {:stroke-width (/ 1 zoom) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))
                                   :opacity 0.8 :data-alignment-guide axis})
                {:key (str "alignment" axis)}))
   (when-let [spacing (get-in state [:gesture :spacing])]
     [spacing-overlay spacing zoom])
   (for [[kind id] (when (and (not frame) (not similar) (#{:select :lasso :arrow} (:tool state))) selected)
         :when (= kind :objects)
         :let [object (get-in document [:objects id])] :when (= :arrow (:kind object))
         {:keys [key point anchor]} (editor/arrow-handles document object zoom)
         :let [bend? (not (#{:from :to} key))
               active? (and (= id active-arrow) (= key active-grip))
               role (get (reactions/endpoint-roles object) ({:from 0 :to 1} key))
               role (when (and (= id (:id following-step)) (contains? (:roles following-step) role)) role)]]
     ^{:key (str "handle" id key)}
     (if anchor
       (let [[x y] point
             half (/ 5 zoom)]
         [:g
          (drawing/line anchor point {:stroke-width (/ 1 zoom) :opacity 0.65})
          [:polygon {:points (drawing/points [[(- x half) y] [x (- y half)] [(+ x half) y] [x (+ y half)]])
                     :fill (if active? "#255d5f" "white") :stroke-width (/ 1.25 zoom)}]
          [:circle.arrow-handle {:cx x :cy y :r half :fill "transparent" :stroke "none"
                                 :data-active-arrow-handle (when active? true)
                                 :data-arrow-id id :data-arrow-handle (pr-str key)}
           [:title (if (= key :balance-forward)
                     "Drag to adjust the forward shaft length"
                     "Drag to adjust the reverse shaft length")]]])
       [:circle {:cx (first point) :cy (second point) :r (/ (arrows/handle-radius key) zoom)
               :fill (cond active? "#255d5f" bend? "#367d80" :else "white")
               :stroke (when (or bend? active?) "white") :class "arrow-handle"
               :data-active-arrow-handle (when active? true)
               :data-arrow-id id :data-arrow-handle (pr-str key)}
      [:title (case role
                :reactants "Drag onto a molecule to replace the reactant · ⌘/Ctrl for a shared molecule"
                :products "Drag onto a molecule to replace the product · ⌘/Ctrl for a shared molecule"
                (cond
                  bend? "Drag to change the bend · Hold ⌘/Ctrl to bypass snap"
                  (and (reaction-edit/linkable-end? document id key) (reaction-edit/partial-reaction? document id))
                  "Drag the free end onto a molecule to link · Alt places it freely"
                  :else (str (if (= key :from) "Drag to move the tail" "Drag to move the head")
                             (when (reaction-edit/linkable-end? document id key) " · ⌘/Ctrl links a reaction step"))))]]))
   (when (= :box (get-in state [:gesture :mode]))
     (rectangle-region (:gesture state) region-colour))
   (when (= :lasso (get-in state [:gesture :mode]))
     (selection-region :polygon {:points (drawing/points (get-in state [:gesture :points])) :fill-rule "evenodd"}
                       region-colour))]))

(defn select-tool [state tool]
  (if (= tool :bridge)
    (editor/arm-bridge state)
    (editor/activate-tool (dissoc state :pending-arrow) tool)))

(defn adaptive-label [label compact]
  (if compact [:<> [:span.tool-label label] [:span.tool-compact {:aria-hidden true} compact]] label))

(defn open-tool-variants! [event menu & [position!]]
  (when (= "ArrowDown" (.-key event))
    (.preventDefault event)
    (.stopPropagation event)
    (set! (.-open menu) true)
    (when position! (position! menu))
    (some-> (or (.querySelector menu "button[aria-pressed='true']") (.querySelector menu "button")) .focus)))

(defn toolbar-button [{:keys [app-state svg-element]} label shortcut active? arm
                      & [{:keys [options? description icon compact title]}]]
  (let [name (or description label)]
    [:button {:type "button" :class (when active? "active")
              :title (or title (if shortcut (str name " (" shortcut ")") name))
              :aria-label name :aria-pressed (boolean active?)
              :on-key-down (when options?
                             #(open-tool-variants! % (.-nextElementSibling (.-currentTarget %))))
              :on-click #(do (swap! app-state arm) (events/focus-canvas! @svg-element))}
     (adaptive-label label (or compact (when icon [tool-icons/icon icon])))
     (when shortcut [:kbd {:aria-hidden true} shortcut])]))

(defn tool-button [{:keys [app-state] :as session} tool label shortcut]
  [toolbar-button session [tool-icons/icon tool] nil (= tool (:tool @app-state)) #(select-tool % tool)
   {:description label :title (str label " (" shortcut ")")}])

(defn atom-field [{:keys [app-state]} key label options]
  [:label [:span label]
   [:input (merge {:type "text" :value (or (when (= key :hydrogens) (get-in @app-state [:atom-edit :preview-hydrogens]))
                                          (get-in @app-state [:atom-edit :fields key]))
                   :on-change #(swap! app-state editor/change-atom-field key (.-value (.-target %)))} options)]])

(defn- label-choices [label options choices]
  [:label [:span label]
   [:select options (for [[value text] choices] ^{:key value} [:option {:value value} text])]])

(defn atom-choices [{:keys [app-state]} key label choices]
  (label-choices label {:value (get-in @app-state [:atom-edit :fields key])
                        :on-change #(swap! app-state editor/change-atom-field key (.-value (.-target %)))} choices))

(def ^:private label-fonts [["" "Keep current"] ["Helvetica" "Helvetica"] ["Arial" "Arial"]])
(def ^:private label-faces [["" "Keep current"] ["0" "Regular"] ["1" "Bold"] ["2" "Italic"] ["3" "Bold italic"]])
(def ^:private radical-choices
  [["0" "None"] ["2" "Doublet (1 electron)"] ["1" "Singlet (2 electrons)"] ["3" "Triplet (2 electrons)"]])
(def ^:private label-positions [["auto" "Automatic"] ["left" "Left aligned"] ["center" "Centred on atom"] ["right" "Right aligned"]
                               ["above" "Above atom"] ["below" "Below atom"]])

(def ^:private minimum-inline-font-size 14)
(def ^:private maximum-detached-atom-font-size 24)

(defn- entry-over-artwork? [artwork [x y] [width height]]
  (let [margin 2
        box [(- x margin) (- y margin) (+ x width margin) (+ y height margin)]]
    (some #(v/boxes-intersect? box %) artwork)))

(defn- entry-beside-ink [[canvas-width canvas-height] [left top] [width height]
                         [ink-left ink-top ink-right ink-bottom :as ink] prefer-above? control-reserve artwork]
  (let [gap 12
        above [left (- ink-top height gap) :above]
        below [left (+ ink-bottom gap) :below]
        candidates (into (if prefer-above? [above below] [below above])
                         [[(+ ink-right gap) top] [(- ink-left width gap) top]])
        fits (filter (fn [[x y]]
                       (and (<= 6 x (- canvas-width width 6))
                            (<= 6 y (- canvas-height height 6)))) candidates)
        covered? #(entry-over-artwork? artwork % [width height])
        clear (remove covered? fits)
        clear-controls? (fn [[_ y dock]]
                          (case dock
                            :above (>= (- y 14) control-reserve)
                            :below (>= (- canvas-height y height 14) control-reserve)
                            true))]
    (if (or control-reserve (covered? [left top])
            (v/boxes-intersect? [left top (+ left width) (+ top height)] ink))
      (or (when control-reserve (first (filter clear-controls? clear))) (first clear) (first fits) [left top])
      [left top])))

(defn- caption-control-reserve [width height preferred]
  (let [minimum (if (< width 224) 66 40)
        available (min (- height 46) (max minimum (* 0.45 height)))]
    (max 0 (min (max minimum preferred) available))))

(defn- inline-control-position [canvas-height top height dock
                                {:keys [control-height prefer-above? reserve]}]
  (let [below (- canvas-height top height 14)
        above (- top 14)
        dock-room (or reserve 46)
        below? (cond
                 (and (= :below dock) (>= below dock-room)) true
                 (and (= :above dock) (>= above dock-room)) false
                 :else (and (not (and prefer-above? (>= above control-height)))
                            (or (>= below control-height) (>= below above))))
        room (if below? below above)
        shift (if reserve (max 0 (- reserve room)) 0)
        top (+ top (if below? (- shift) shift))]
    {:top top
     :controls {:top (if below? (+ top height 6) "auto")
                :bottom (when-not below? (+ (- canvas-height top) 6))
                :max-height (if reserve (+ room shift) (max 46 room))}}))

(defn- clear-rows [occupied ceiling floor]
  (let [[end rooms] (reduce (fn [[end rooms] [top bottom]]
                              (let [top (min top floor)]
                                [(max end (min floor bottom))
                                 (cond-> rooms (< end top) (conj [end top]))]))
                            [ceiling []] occupied)]
    (cond-> rooms (< end floor) (conj [end floor]))))

(defn- clear-inline-controls [[canvas-width canvas-height] controls [width height] field artwork
                              {:keys [compact-widths minimum-height maximum-separation proximity-point placement-cost
                                      allow-field-overlap? gap top-positioned? search-gaps? nearby-gaps]
                               :or {minimum-height 76 gap 6}}]
  (let [widths (distinct (map #(min % (- canvas-width (* 2 gap))) (cons width compact-widths)))
        height (min (:max-height controls) (if (< canvas-width 224) (max height 66) height))
        bottom-limit (- canvas-height gap)
        [left top right bottom] field
        x (:left controls)
        y (if (number? (:top controls))
            (:top controls)
            (- canvas-height (:bottom controls) height))
        padded (->> (cond-> artwork (not allow-field-overlap?) (conj field))
                    (map #(mapv + % [(- gap) (- gap) gap gap]))
                    (sort-by second))
        gap-boxes (cond search-gaps? padded
                        nearby-gaps (let [centre (v/box-center field)]
                                      ;; A clear column can also begin at the edge of a dense drawing.
                                      (cons (v/points-box (mapcat v/box-corners padded))
                                            (take nearby-gaps (sort-by #(picking/box-distance % centre) padded)))))
        field-gap (fn [column row width height]
                    (if proximity-point
                      (picking/box-distance [column row (+ column width) (+ row height)] proximity-point)
                      (let [horizontal-gap (max 0 (- left column width) (- column right))
                            vertical-gap (max 0 (- top row height) (- row bottom))]
                        (js/Math.hypot horizontal-gap vertical-gap))))
        ;; A full-height panel takes priority. A short clear interval can keep
        ;; the action row and scroll the remaining controls.
        slots (for [width widths
                    :let [left-limit (- canvas-width width gap)
                          anchors [x (- left width gap) (+ right gap) gap left-limit]
                          edges (mapcat (fn [[l _ r]] [(- l width) r]) gap-boxes)
                          columns (distinct (map #(max gap (min left-limit %)) (into anchors edges)))]
                    column columns
                    :let [occupied (keep (fn [[l t r b]]
                                           (when (< (max column l) (min (+ column width) r)) [t b])) padded)]
                    [ceiling floor :as room] (clear-rows occupied gap bottom-limit)
                    :let [available (min height (- floor ceiling))
                          row (max ceiling (min y (- floor available)))
                          separation (field-gap column row width available)]
                    :when (and (>= available (min height minimum-height))
                               (or (nil? maximum-separation) (<= separation maximum-separation))
                               (or search-gaps? (< separation (+ available 48))))]
                {:pos [column row] :clear room :height available :width width :separation separation
                 :cost (when placement-cost (placement-cost [column row (+ column width) (+ row available)]))})
        closest (first (sort-by (fn [{:keys [pos width height separation cost]}]
                                  [(or cost 0) (- width) (- height) separation (v/distance-squared [x y] pos)])
                                slots))]
    (if closest
      (let [[column row] (:pos closest)
            [ceiling floor] (:clear closest)
            bottom (+ row (:height closest))
            above? (<= bottom (second field))]
        (assoc controls :left column :max-width (:width closest)
               :top (if (and above? (not top-positioned?)) "auto" row)
               :bottom (when (and above? (not top-positioned?)) (- canvas-height bottom))
               :max-height (if above? (- bottom ceiling) (- floor row))))
      controls)))

(defn- clear-inline-entry [size [x y :as position] [width height :as bounds] ink artwork allow-ink-overlap?]
  (when (entry-over-artwork? artwork position bounds)
    (let [{:keys [left top bottom max-width]}
          (clear-inline-controls size {:left x :top y :max-height height} [width height] ink artwork
                                 {:minimum-height height :allow-field-overlap? allow-ink-overlap?})]
      (when max-width
        [left (if (number? top) top (- (second size) bottom height))]))))

(defn inline-text-layout [{:keys [view size]} [anchor-x anchor-y] style content alignment min-width
                          {:keys [prefer-above? control-height control-width minimum-control-height rotated-caption
                                  avoid-ink wrapped-ink compact? text-zoom reserve-controls? caption wrap-to-view?
                                  control-obstacles compact-control-widths entry-clears-artwork? caption-ink fixed-left?
                                  control-reserve-height]}]
  (let [[canvas-width canvas-height] size
        zoom (:zoom view)
        text-zoom (or text-zoom zoom)
        control-height (or control-height 165)
        reserve (when reserve-controls?
                  (caption-control-reserve canvas-width canvas-height (or control-reserve-height control-height)))
        canvas-room (max 26 (- canvas-width 12))
        height-limit (max 26 (- canvas-height (if reserve (+ 20 reserve) 12)))
        font-size (* text-zoom (:font-size style))
        screen-point #(v/scale (v/displacement [(:x view) (:y view)] %) zoom)
        [screen-x screen-y] (screen-point [anchor-x anchor-y])
        ;; Reserve the field's full starting footprint when it has to move away from the edge.
        room (min canvas-room (max min-width (min (* 10 font-size) (* 0.75 canvas-room))))
        fixed-left (when fixed-left? (max 6 (min (- screen-x 5) (- canvas-width room 6))))
        min-width (if (and fixed-left (< fixed-left (- screen-x 5))) room min-width)
        width-limit (if fixed-left (max 26 (- canvas-width fixed-left 6)) canvas-room)
        runs (if (string? content) [{:text content}] content)
        natural (typography/layout style runs caption)
        [[ink-left _] [ink-right _]] (:box natural [[0 0] [0 0]])
        text-width (* text-zoom (+ (:width natural) (max 0 (- ink-left)) (max 0 (- ink-right (:width natural)))))
        wrap-width (or (:wrap-width caption) (when (seq (:wrap-breaks caption)) (:width natural)))
        desired-width (if wrap-width (+ 12 (* text-zoom wrap-width))
                          (max min-width (+ (if compact? 10 18) text-width)))
        width (min width-limit desired-width)
        fit-width (when (and wrap-to-view? (or (< width desired-width) (< width (+ text-width 12))))
                    (min captions/max-wrap-width (max 1 (js/Math.floor (/ (- width 12) text-zoom)))))
        ;; A temporary wrap uses a uniform caret grid for variable-spacing drafts.
        style (cond-> style (and fit-width (= :variable (:line-spacing style))) (dissoc :line-spacing))
        layout (if fit-width (typography/layout style runs (captions/with-wrap-width caption fit-width)) natural)
        line-count (if fit-width
                     (reduce-kv (fn [total line width]
                                  ;; The browser can break a word which is wider than the field.
                                  (+ total (max 1 (js/Math.ceil (/ (get (:aligned-widths layout) line width) fit-width)))))
                                0 (:line-widths layout))
                     (count (:baselines layout)))
        line-height (* text-zoom (:line-height layout))
        [[_ ink-top] [_ ink-bottom]] (:box layout [[0 0] [0 0]])
        normal-top (* -0.95 font-size)
        normal-bottom (+ (* line-height (dec line-count)) (* 0.3 font-size))
        [full-top full-bottom] (reduce (fn [[top bottom] {:keys [y size]}]
                                          [(min top (* text-zoom (- y (* 0.95 size))))
                                           (max bottom (* text-zoom (+ y (* 0.3 size))))])
                                        [normal-top normal-bottom] (:runs layout))
        extra-top (- normal-top full-top)
        ;; Captions grow with their line boxes and styled runs. An ordinary
        ;; descender should leave the field and the toolbar at the same height.
        text-height (max (+ (* line-height line-count) extra-top (- full-bottom normal-bottom))
                         (if caption (- full-bottom full-top)
                           (+ (* text-zoom (- ink-bottom ink-top)) (* 0.4 font-size))))
        desired-height (if compact? (max 30 (+ 10 (* text-zoom (- ink-bottom ink-top)))) (+ 10 text-height))
        height (min height-limit desired-height)
        caption-box (when caption-ink (into [] (mapcat screen-point) caption-ink))
        align-offset (case alignment :center (/ width 2) :right (- width 5) 5)
        left (or fixed-left (- screen-x align-offset))
        top (- screen-y (if compact? (/ height 2) (+ 4 extra-top)))
        box [left top (+ left width) (+ top height)]
        angle (:rotation rotated-caption)
        pivot (when angle (v/scale (v/displacement [(:x view) (:y view)] (:pos rotated-caption)) zoom))
        rotated-box (when pivot
                      (let [[left top right bottom :as candidate]
                            (v/points-box (map (partial typography/caption-point pivot angle) (v/box-corners box)))]
                        (when (and (<= (- right left) width-limit) (<= (- bottom top) height-limit))
                          candidate)))
        [box-left box-top box-right box-bottom] (or rotated-box box)
        visible-width (- box-right box-left)
        visible-height (- box-bottom box-top)
        visible-left (max 6 (min box-left (- canvas-width visible-width 6)))
        visible-top (max 6 (min box-top (- canvas-height visible-height 6)))
        obstacles (when control-obstacles
                    (mapv #(into [] (mapcat screen-point) (partition 2 %)) control-obstacles))
        avoid-ink (or (when (and fit-width wrapped-ink) @wrapped-ink) avoid-ink)
        ink (when avoid-ink (into [] (mapcat screen-point) avoid-ink))
        [visible-left visible-top dock] (if (and avoid-ink (not rotated-box))
                                         (entry-beside-ink size [visible-left visible-top] [width height]
                                                           ink prefer-above?
                                                           (when (and fit-width wrapped-ink) reserve)
                                                           (when entry-clears-artwork? obstacles))
                                         [visible-left visible-top])
        control-options {:control-height control-height :prefer-above? prefer-above? :reserve reserve}
        {top-with-reserve :top controls :controls}
        (inline-control-position canvas-height visible-top visible-height dock control-options)
        clear-entry (when entry-clears-artwork?
                      (clear-inline-entry size [visible-left top-with-reserve] [visible-width visible-height]
                                          (or ink caption-box [screen-x screen-y screen-x screen-y])
                                          obstacles (and caption-box (nil? ink))))
        [visible-left visible-top] (or clear-entry [visible-left top-with-reserve])
        entry-box [visible-left visible-top (+ visible-left visible-width) (+ visible-top visible-height)]
        controls (if clear-entry
                   (:controls (inline-control-position canvas-height visible-top visible-height nil
                                                       (dissoc control-options :reserve)))
                   controls)
        control-width (or control-width 336)
        controls (assoc controls :left (max 6 (min visible-left (- canvas-width control-width))))
        controls (if obstacles
                   (let [dimensions [(min 330 control-width) control-height]
                         options {:compact-widths compact-control-widths}
                         nearby (clear-inline-controls size controls dimensions entry-box obstacles options)]
                     (if (and minimum-control-height (< (:max-height nearby) minimum-control-height))
                       ;; A short lane can fit the buttons while clipping every field.
                       (let [roomier (clear-inline-controls size (assoc controls :max-height control-height)
                                       dimensions entry-box obstacles (assoc options :minimum-height minimum-control-height))]
                         (if (:max-width roomier) roomier nearby))
                       nearby))
                   controls)]
    {:fit-wrap? (some? fit-width)
     :show-caption-guide? (and caption-box (not (v/boxes-intersect? entry-box caption-box)))
     :text-style style
     :entry {:left (+ left (- visible-left box-left)) :top (+ top (- visible-top box-top))
             :width width :height height :line-height (str line-height "px")
             :font-size font-size :font-family (typography/css-family (:font style))
             :text-align (name alignment) :padding-top (+ 3 extra-top)
             :transform (when rotated-box (str "rotate(" angle "deg)"))
             :transform-origin (when rotated-box (let [[dx dy] (v/displacement [left top] pivot)] (str dx "px " dy "px")))}
     :controls controls}))

(defonce ^:private inline-clearance-cache (js/WeakMap.))

(defn- inline-control-boxes [document edited]
  (let [[molecules objects]
        (or (.get inline-clearance-cache document)
            (let [molecules (vec (vals (reaction-geometry/participant-boxes document)))
                  objects (into {} (for [id (keys (:objects document))
                                         :when (not (m/background-artwork? document id))]
                                     [id (vec (drawing/object-ink-boxes document id))]))
                  boxes [molecules objects]]
              (.set inline-clearance-cache document boxes)
              boxes))]
    (into molecules cat (vals (dissoc objects edited)))))

(defonce ^:private formatting-ink-cache (js/WeakMap.))

(defn- formatting-ink [document]
  (or (.get formatting-ink-cache document)
      (let [strokes (keep #(drawing/bond-ink-box (drawing/bond document %)) (keys (:bonds document)))
            labels (map #(drawing/bounds document [%] []) (keys (:nodes document)))
            objects (mapcat #(drawing/object-ink-boxes document %)
                            (remove #(m/background-artwork? document %) (keys (:objects document))))
            boxes (into [] cat [strokes labels objects])]
        (.set formatting-ink-cache document boxes)
        boxes)))

(defn- condensation-input-layout [state {:keys [base preview placement label error]}]
  (let [{[x y] :pos :keys [box anchor style runs]} placement
        [[_ top] [_ bottom]] box
        y (if box (/ (+ top bottom) 2) y)
        zoom (get-in state [:view :zoom])
        document (or preview base)
        text-zoom (max zoom (/ minimum-inline-font-size (:font-size style)))
        alignment (case anchor "middle" :center "end" :right :left)]
    (-> (inline-text-layout state [x y] style (if (str/blank? label) "Name" label) alignment 58
                            {:compact? true :text-zoom text-zoom :control-width (if error 250 68)
                             :control-height (if error 80 40) :compact-control-widths [190 150 110]
                             :control-obstacles (inline-control-boxes document nil)})
        (assoc-in [:entry :color] (or (:color (first runs)) (:color style))))))

(defn- finish-condensation! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-condensation) (swap! app-state dissoc :condense-edit))
  (when-not (:condense-edit @app-state) (events/focus-canvas! @svg-element)))

(defn condensation-editor [{:keys [app-state id-prefix] :as session} {:keys [label preview error]} {:keys [entry controls]}]
  (let [description (str id-prefix "-condensation-error")]
    [:form.inline-text-editor {:role "dialog" :aria-label "Condense fragment"
                              :on-submit #(do (.preventDefault %) (finish-condensation! session true))
                              :on-key-down #(do (.stopPropagation %)
                                                (when (= "Escape" (.-key %))
                                                  (.preventDefault %) (finish-condensation! session false)))}
     [:input.inline-entry {:type "text" :aria-label "Abbreviation" :style entry :value label :auto-focus true
                           :on-focus #(.select (.-target %)) :max-length 40 :placeholder "Name"
                           :aria-invalid (boolean error) :aria-describedby (when error description)
                           :spell-check false :auto-complete "off"
                           :on-key-down (fn [^js event]
                                          (when (and (= "Enter" (.-key event)) (not (.. event -nativeEvent -isComposing)))
                                            (.preventDefault event)
                                            (finish-condensation! session true)))
                           :on-change #(swap! app-state editor/preview-condensation (.-value (.-target %)))}]
     [:div.inline-text-tools.atom-label-tools {:style controls}
      [:div.caption-controls
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc"
                 :on-click #(finish-condensation! session false)} [:span {:aria-hidden true} "×"]]
       [:button {:type "submit" :aria-label "Condense" :title "Condense · Enter"
                 :disabled (or (nil? preview) (str/blank? label))} [:span {:aria-hidden true} "✓"]]]
      (when error [:p.atom-error {:id description :role "alert"} error])]]))

(defn- math-input-layout [state {:keys [center id base preview tex]} compact?]
  (let [formula-box (when (get-in preview [:objects id]) (picking/object-box preview id))
        obstacles (cond-> (inline-control-boxes base id) formula-box (conj formula-box))
        layout (inline-text-layout state center {:font "Helvetica" :font-size minimum-inline-font-size}
                                   (if (empty? tex) "LaTeX" tex) :center 214
                                   {:avoid-ink (when formula-box (mapv vec (partition 2 formula-box)))
                                    :reserve-controls? true :wrap-to-view? true :text-zoom 1
                                    :control-obstacles obstacles
                                    :entry-clears-artwork? true
                                    :control-height (if compact? 40 78)
                                    :control-width (if compact? 186 170)})]
    (assoc layout :drawer-up? (and (not compact?) (get-in layout [:controls :bottom])))))

(defn- atom-input-layout [state]
  (let [{:keys [id result-id position base preview fields settings? error]} (:atom-edit state)
        document (or preview base)
        atom (if preview result-id id)
        {:keys [runs box style anchor pos]} (when atom (drawing/label-layout document atom))
        [run] runs
        [x y] (or (get-in document [:nodes atom :pos]) position)
        style (or style (drawing/style document {}))
        value (editor/atom-input-value (:atom-edit state) (get-in document [:nodes atom]))
        minimum-size (/ minimum-inline-font-size (get-in state [:view :zoom]))
        in-place? (and (= 1 (count runs)) (= value (:text run)) (not (#{32 64} (bit-and 96 (:face run 0))))
                       (>= (typography/run-size style run) minimum-size))
        font (when in-place? (typography/font style run))
        box (when (seq runs) (or (typography/bounds style {:text-anchor anchor} runs pos) box))
        entry-style (if in-place?
                      (assoc (dissoc style :line-height) :font (:family font) :font-size (typography/run-size style run))
                      (update (drawing/style document {}) :font-size max minimum-size))
        anchor (if (seq runs)
                 (let [[[left top] [_ bottom]] box]
                   [left (if in-place? (* 0.5 (+ top bottom)) top)])
                 [x (- y (/ (:font-size style) 2))])
        content (if in-place? runs value)
        layout (inline-text-layout state anchor entry-style content :left (if in-place? 30 65)
                                   {:compact? in-place?
                                    :text-zoom (when-not in-place?
                                                 (min (get-in state [:view :zoom])
                                                      (/ maximum-detached-atom-font-size (:font-size entry-style))))
                                    :control-height (cond settings? 235 error 99 :else 40)
                                    :minimum-control-height (when settings? 104)
                                    :control-width (cond settings? 336 error 222 (contains? fields :mol-alias) 128 :else 98)
                                    :compact-control-widths (when settings? [240 180 124])
                                    :control-obstacles (inline-control-boxes document nil)
                                    :entry-clears-artwork? (not in-place?)
                                    :avoid-ink (when-not in-place? box)})]
    (cond-> (assoc layout :value value)
      in-place? (assoc :editing-label atom)
      in-place? (update :entry merge {:font-weight (if (:bold? font) "bold" "normal")
                                      :font-style (if (:italic? font) "italic" "normal")
                                      :text-decoration (when (pos? (bit-and 4 (:face run 0))) "underline")
                                      :color (or (:color run) (:color style))}))))

(defn- atom-query-settings [session]
  [:details.atom-query-settings
   [:summary "Query"]
   [:div.atom-properties
    [atom-choices session :ring-bond-count "Ring bonds (query)"
     (into [["" "Any"]] (map (fn [[mode {:keys [label]}]] [(name mode) label])) atom-query/ring-bond-counts)]
    [atom-choices session :unsaturation "Unsaturation (query)"
     (into [["" "Any"]] (map (fn [[mode {:keys [label]}]] [(name mode) label])) atom-query/unsaturation-modes)]
    [atom-field session :substitution-count "Substituents (query)"
     {:placeholder "Any" :title "Non-hydrogen neighbours. Enter an exact count, ≤2, 6+, or * (as drawn)"}]
    [atom-choices session :hydrogen-query "Additional hydrogens (query)"
     (into [["" "Any"] ["0" "None (H0)"]]
           (map (fn [n] [(str n) (str "At least " n " (H" n ")")])) (range 1 5))]]])

(defn- atom-element-field [{:keys [app-state]} atom]
  (let [element (when (and atom (atoms/simple-label? atom)) (:elem atom :C))
        current (some-> element name)
        options (into [["" "Choose element"]]
                      (map (fn [[symbol label]] [(name symbol) label])) item-menu/elements)
        options (cond-> options
                  (and current (not-any? #(= current (first %)) options)) (conj [current current]))]
    (label-choices "Element"
                   {:aria-label "Element" :value (or current "")
                    :on-change #(when-let [element (not-empty (.. % -target -value))]
                                  (swap! app-state editor/change-atom-field :label element))}
                   options)))

(defn atom-editor [{:keys [app-state] :as session} {:keys [entry controls value]}]
  (let [{:keys [error fields id base preview result-id abbreviation? replacement? formula-linker? edited-fields settings?]}
        (:atom-edit @app-state)
        alias? (contains? fields :mol-alias)
        label-field (if alias? :mol-alias :label)
        settings-label (if abbreviation? "Label typography" "Atom properties")
        apply-label (if id "Apply" "Place")]
    [:form.inline-text-editor {:role "dialog" :aria-label (cond formula-linker? "Edit linker"
                                                               replacement? "Replace group" abbreviation? "Edit abbreviation"
                                                               id "Edit atom" :else "Place atom")
                        :on-submit #(do (.preventDefault %) (finish-atom-edit! session true))
                        :on-key-down #(do (.stopPropagation %)
                                          (when (= "Escape" (.-key %)) (.preventDefault %) (finish-atom-edit! session false)))}
     [:input.inline-entry {:type "text" :aria-label (cond formula-linker? "Linker formula"
                                                        replacement? "New group" abbreviation? "Abbreviation name"
                                                        alias? "Atom alias" :else "Atom or label") :style entry
                           :value value :auto-focus true :on-focus #(.select (.-target %))
                           :title (cond formula-linker? "Linker formula such as O[CH₂]₂NH, CONH or CO₂"
                                        alias? "Delete the alias text to show the source atom."
                                        (not (or abbreviation? replacement?)) "Element, formula such as 18OH, or atom list such as [F,Cl] or NOT [F,X]")
                           :placeholder (cond formula-linker? "Linker formula" abbreviation? "Abbreviation"
                                              alias? "Atom alias" :else "Atom label")
                           :on-key-down (fn [^js event]
                                          (when (and (= "Enter" (.-key event)) (not (.. event -nativeEvent -isComposing)))
                                            (.preventDefault event)
                                            (finish-atom-edit! session true)))
                           :on-change #(swap! app-state editor/change-atom-field label-field (.-value (.-target %)))}]
     [:div.inline-text-tools.atom-label-tools {:style controls}
      [:div.atom-label-toolbar
       [:div.caption-controls
        (when alias?
          [:button {:type "button" :aria-label "Interpret as chemistry" :title "Interpret as chemistry"
                    :disabled (str/blank? (:mol-alias fields))
                    :on-click #(swap! app-state editor/interpret-atom-alias)} "ƒx"])
        (when-not replacement?
          [:button {:type "button" :aria-label settings-label :title settings-label :aria-expanded (boolean settings?)
                    :on-click #(swap! app-state update-in [:atom-edit :settings?] not)} "⋯"])
        [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc"
                  :on-click #(finish-atom-edit! session false)} [:span {:aria-hidden true} "×"]]
        [:button {:type "submit" :aria-label apply-label :title (str apply-label " · Enter")
                  :disabled (or (boolean error) (and replacement? (not (contains? edited-fields :label))))}
         [:span {:aria-hidden true} "✓"]]]
       (when error [:p.atom-error {:role "alert"} error])]
      (when settings?
        [:div.atom-label-settings
         (when-not abbreviation?
           [:div.atom-properties.atom-chemistry-fields
            (when-not (or alias? replacement?)
              [atom-element-field session (if preview (get-in preview [:nodes result-id]) (get-in base [:nodes id]))])
            [atom-field session :charge "Charge" {:input-mode "numeric"}]
            [atom-field session :isotope "Isotope mass" {:input-mode "numeric" :placeholder "Natural"}]
            [atom-choices session :radical "Radical" radical-choices]
            [atom-field session :hydrogens "Hydrogen count" {:input-mode "numeric" :placeholder "Auto"}]
            [atom-choices session :alignment "Label position" label-positions]])
         (let [typography [[atom-choices session :label-font "Label font" label-fonts]
                           [atom-field session :label-size "Label size (pt)" {:input-mode "decimal" :placeholder "Keep current"}]
                           [atom-choices session :typeface "Typeface" label-faces]]]
           (if abbreviation?
             (into [:div.atom-properties] typography)
             [:<>
              [:details.atom-typography
               [:summary "Label appearance"]
               (into [:div.atom-properties
                      [atom-choices session :visibility "Carbon label" [["auto" "Automatic"] ["show" "Show carbon and H"]]]]
                     typography)
               [:button.atom-hydrogens {:type "button" :role "switch" :aria-checked (:show-hydrogens fields)
                                        :aria-label "Show attached hydrogens"
                                        :on-click #(swap! app-state editor/change-atom-field :show-hydrogens (not (:show-hydrogens fields)))}
                "Show attached hydrogens"]]
              [:details.atom-number-settings
               [:summary "Atom number"]
               [:div.atom-properties [atom-field session :atom-number "Atom number" {:placeholder "None"}]]
               (when-not (str/blank? (:atom-number fields))
                 [:button.atom-hydrogens {:type "button" :role "switch" :aria-checked (:show-atom-number fields)
                                          :aria-label "Show atom number"
                                          :on-click #(swap! app-state editor/change-atom-field :show-atom-number (not (:show-atom-number fields)))}
                  "Show atom number"])]
              [atom-query-settings session]]))])]]))

(defn number-editor [{:keys [app-state] :as session} {:keys [start order error]}]
  [:form.atom-editor
   {:role "dialog" :aria-label "Number atoms"
    :on-submit #(do (.preventDefault %) (finish-numbering! session true))
    :on-key-down #(when (= "Escape" (.-key %))
                    (.preventDefault %) (.stopPropagation %) (finish-numbering! session false))}
   [:div.atom-editor-heading [:strong "Number atoms"] [:span "Enter to apply · Esc to cancel"]]
   [:div.atom-properties
    [:label [:span "Start at"]
     [:input {:type "number" :min 1 :step 1 :value start :aria-invalid (boolean error)
              :on-change #(swap! app-state editor/change-number-start (.. % -target -value))}]]]
   [:p.dimension-help "Click atoms in order. Click again to remove one from the sequence."]
   (when error [:p.atom-error {:role "alert"} error])
   [:div.atom-actions
    [:button {:type "button" :on-click #(finish-numbering! session false)} "Cancel"]
    [:button {:type "submit" :disabled (or (empty? order) (boolean error))} "Apply"]]])

(defn- screen-ink-box [{:keys [x y zoom]} box]
  (into [] (mapcat #(v/scale (v/displacement [x y] %) zoom)) (partition 2 box)))

(defn- caption-input-layout [state {:keys [runs initial-runs caption anchor existing? positioned condition condition-caption?
                                          base id preview remove?]}
                             compact?]
  (let [value (captions/text runs)
        display-runs (if (= value (:text positioned)) (captions/editing-runs positioned) runs)
        run-size (some :size display-runs)
        style (let [style (drawing/style base positioned)]
                (if (and run-size (every? #(= run-size (:size %)) display-runs))
                  (assoc style :font-size run-size)
                  style))
        [x y] (:pos positioned)
        zoom (get-in state [:view :zoom])
        text-zoom (cond-> (max zoom (/ minimum-inline-font-size (:font-size style)))
                    compact? (min (/ 18 (:font-size style))))
        rescaled? (not= text-zoom zoom)
        rotated-caption (when-not (zero? (:rotation positioned 0)) positioned)
        caption-points (drawing/caption-corners base positioned)
        caption-ink (mapv vec (partition 2 (v/points-box caption-points)))
        ink (when (or rescaled? rotated-caption)
              (let [arrow-points (when-let [arrow (:arrow condition)]
                                   (v/box-corners (picking/object-box base arrow)))]
                (mapv vec (partition 2 (v/points-box (into caption-points arrow-points))))))
        top (cond
              ;; Draft glyphs change their ink bounds as the user types.
              ;; Keep the field on its opening line.
              rotated-caption (or (get-in (typography/bounds style caption initial-runs [x y]) [0 1])
                                  (- y (:font-size style)))
              (and condition preview (not remove?)) (second (picking/object-box preview id))
              existing? (second (picking/object-box base id))
              :else (- y (:font-size style)))
        alignment ({"start" :left "middle" :center "end" :right} anchor :left)
        layout (inline-text-layout state [x top] style (if (empty? value) "Text" display-runs) alignment 72
                                   {:prefer-above? (= :above (:side condition))
                                    ;; Place the row once. Leave room for the first setting below
                                    ;; one or two rows of actions when the entry fills the pane.
                                    :control-reserve-height (if (< (first (:size state)) 400) 96 70)
                                    :control-height 196
                                    :control-width 336
                                    :control-obstacles (inline-control-boxes base id)
                                    ;; Keep the eight fixed actions within two rows
                                    ;; so settings can scroll beneath them.
                                    :compact-control-widths [246 218 172 132]
                                    :entry-clears-artwork? true
                                    :fixed-left? (and (= alignment :left) (not condition-caption?) (not rotated-caption)
                                                      (not (or (:wrap-width positioned) (seq (:wrap-breaks positioned)))))
                                    :caption-ink caption-ink
                                    :reserve-controls? true
                                    :wrap-to-view? true
                                    :wrapped-ink (when condition
                                                   (delay (let [step (if-let [reaction (:reaction-edit state)]
                                                                      (get (:steps reaction) (get-in condition [:step 2] (:active reaction)))
                                                                      (get-in base (:step condition)))]
                                                            (mapv vec (partition 2
                                                              (drawing/bounds base (distinct (m/step-atoms step))
                                                                              (remove #{id} (m/step-objects step))))))))
                                    :rotated-caption (when-not rescaled? rotated-caption)
                                    :text-zoom text-zoom :avoid-ink ink :caption positioned})]
    (assoc layout
           :value value :display-runs display-runs :run-size run-size :style (:text-style layout) :text-zoom text-zoom
           :caption-placement (when (and (not remove?) (not (str/blank? value)))
                                caption-ink))))

(defn- caption-style-value [runs [anchor focus :as range] typing-style property]
  (if (and (= anchor focus) (contains? typing-style property))
    (get typing-style property)
    (let [values (set (map property (captions/runs-at runs range)))]
      (if (< 1 (count values)) :mixed (first values)))))

(defn- caption-type-controls [session {:keys [runs range typing-style]} style]
  (let [font (caption-style-value runs range typing-style :font)
        colour (caption-style-value runs range typing-style :color)
        fonts (distinct (cond-> ["Helvetica" "Arial" "Times New Roman"] (string? font) (conj font)))
        update! (fn [property value]
                  (edit-caption-range! session #(editor/style-caption %1 %2 {property value})))]
    [:div.caption-type-controls
     [:select {:aria-label "Caption font" :title "Font of selected text or new typing"
               :value (case font :mixed "__mixed" nil "" font)
               :on-change #(update! :font (not-empty (.. % -target -value)))}
      (when (= font :mixed) [:option {:value "__mixed" :disabled true} "Mixed fonts"])
      [:option {:value ""} (str "Drawing font · " (:font style))]
      (for [name fonts] ^{:key name} [:option {:value name} name])]
     [:div.caption-colour
      [:input {:type "color" :aria-label "Caption text colour"
               :title (if (= colour :mixed) "Mixed colours · Choose a text colour" "Caption text colour")
               :value (str/lower-case (or (when (string? colour) (ring-fills/hex-colour colour))
                                          (some-> (:color style) ring-fills/hex-colour)
                                          "#000000"))
               :on-change #(update! :color (ring-fills/hex-colour (.. % -target -value)))}]
      [:button {:type "button" :title "Use the drawing colour" :aria-label "Reset caption text colour"
                :disabled (nil? colour) :on-click #(update! :color nil)}
       (tool-icons/icon :reset)]]]))

(defn caption-editor [{:keys [app-state caption-element] :as session}
                      {:keys [runs anchor existing? positioned condition condition-caption? error base id remove?
                              formula? range restore-range typing-style settings? drag] :as draft}
                      {:keys [entry controls value display-runs run-size style text-zoom fit-wrap?]}]
  (let [atom-size (:font-size (drawing/style base {}))
        size-input (:size-input draft (str (or run-size (:font-size style))))
        spacing (:spacing-input draft (get-in positioned [:style :line-spacing]))
        wrap-input (:wrap-input draft (when-not (:auto-wrap? positioned) (some-> (:wrap-width positioned) str)))
        spacing-mode (cond (nil? spacing) "default" (keyword? spacing) (name spacing) :else "fixed")
        fixed? (= "fixed" spacing-mode)
        definition (m/alternative-definition base [:objects id])
        submit-on-enter? (caption-enter-applies? draft)
        face-bits (:face typing-style (apply captions/face-at runs (sort range)))
        change! (fn [action & args]
                  (apply swap! app-state action args)
                  ;; The browser inserts text immediately. Resize and format the
                  ;; condition field before the next paint can clip the draft.
                  (when condition-caption? (flushSync r/flush)))
        entry-style #js {:left (:left entry) :top (:top entry) :width (:width entry) :height (:height entry)
                         :lineHeight (:line-height entry) :fontSize (:font-size entry) :paddingTop (:padding-top entry)
                         :fontFamily (:font-family entry) :textAlign (:text-align entry)
                         :whiteSpace (when (or fit-wrap? (:wrap-width positioned) (seq (:wrap-breaks positioned))) "pre-wrap")
                         :overflowWrap (when fit-wrap? "anywhere")
                         :transform (:transform entry) :transformOrigin (:transform-origin entry)}
        label (cond definition "R-group name"
                    (and condition (not existing?)) "Reaction condition"
                    :else "Caption")]
    [:form.inline-text-editor.caption-editor
     {:role "dialog" :aria-label (cond definition "Edit R-group name" existing? "Edit caption"
                                      condition "Add reaction condition" :else "Place caption")
      :on-submit #(do (.preventDefault %) (finish-caption! session true))
      :on-key-down #(caption-key! session %)}
     (r/create-element caption-input/field
                       #js {:element caption-element :runs display-runs :textStyle style :zoom text-zoom
                            :protectTemperatures (boolean (or fit-wrap? (:auto-wrap? positioned)))
                            :entryStyle entry-style :label label :restoreRange restore-range
                            :submitOnEnter #(caption-enter-applies? (:text-edit @app-state))
                            :onChange #(change! editor/change-caption-text %1 %2)
                            :onReplace #(change! editor/replace-caption-range %1 %2)
                            :onMoveText #(change! editor/drag-caption-range %1 %2 %3)
                            :onRangeDrag #(swap! app-state editor/track-caption-drag %)
                            :onNavigate (fn [_] (swap! app-state editor/reset-caption-typing))
                            :onSelection #(swap! app-state editor/change-caption-range %)})
     [:div.inline-text-tools.caption-tools {:style (cond-> controls drag (assoc :visibility "hidden"))
                                            :data-drawer-up (when (:bottom controls) true)
                                            :data-narrow (when (< (:max-width controls 330) 172) true)}
      [:div.caption-controls {:role "group" :aria-label "Text formatting"}
       (for [[face label shortcut example] [[1 "Bold" "⌘/Ctrl+B" [:strong "B"]] [2 "Italic" "⌘/Ctrl+I" [:em "I"]]
                                           [4 "Underline" "⌘/Ctrl+U" [:u "U"]]
                                           [32 "Subscript" "⌘/Ctrl+=" [:<> "x" [:sub "2"]]]
                                           [64 "Superscript" "⌘/Ctrl+Shift+=" [:<> "x" [:sup "2"]]]]]
         ^{:key face}
         [:button {:type "button" :aria-label label :title (str label " · " shortcut)
                   :aria-pressed (= face (bit-and (captions/face-mask face) face-bits))
                   :on-mouse-down #(.preventDefault %) :on-click #(format-caption! session face)} example])
       [:button {:type "button" :aria-label "Format chemical formulas" :aria-pressed formula?
                 :title "Format chemical formulas as you type" :on-mouse-down #(.preventDefault %)
                 :on-click #(do (swap! app-state editor/toggle-caption-formulas)
                                (some-> @caption-element (.focus #js {:preventScroll true})))}
        [:span {:aria-hidden true} "ƒₓ"]]
       [:button {:type "button" :aria-label "Text settings" :aria-expanded (boolean settings?) :title "Text settings"
                 :on-mouse-down #(.preventDefault %)
                 :on-click #(swap! app-state update-in [:text-edit :settings?] not)} "⋯"]
       (let [action (cond remove? "Remove" existing? "Apply" :else "Place")]
         [:button {:type "submit" :aria-label action :title (str action (if submit-on-enter? " · Enter" " · ⌘/Ctrl+Enter"))
                   :disabled (or (and (not remove?) (str/blank? value)) (boolean error))}
          [:span {:aria-hidden true} (if remove? "×" "✓")]])]
      (when settings?
        [:div.caption-settings
         (when condition
           [:select {:aria-label "Condition position" :value (name (:side condition))
                     :on-change #(swap! app-state editor/change-condition-side (keyword (.-value (.-target %))))}
            [:option {:value "above"} "Above arrow"]
            [:option {:value "below"} "Below arrow"]])
         (when (or existing? (not condition))
           [:select {:aria-label "Caption alignment" :value anchor
                     :on-change #(swap! app-state editor/change-caption-anchor (.-value (.-target %)))}
            [:option {:value "start"} "Left"]
            [:option {:value "middle"} "Centre"]
            [:option {:value "end"} "Right"]])
         [caption-type-controls session draft style]
         [:label.caption-size "Size (pt)"
          [:input {:type "number" :min "1" :step "any" :aria-label "Caption size in points" :value (or size-input "")
                   :placeholder (str atom-size)
                   :title (str "Atom label size is " atom-size " pt")
                   :on-change #(let [field (.-target %)]
                                 (swap! app-state editor/change-caption-size
                                        (when-not (.. field -validity -badInput) (.-value field))))}]]
         (when (or run-size (get-in positioned [:style :font-size]))
           [:button {:type "button" :aria-label "Match atom label size"
                     :title (str "Use the drawing’s atom label size (" atom-size " pt)")
                     :on-click #(do (swap! app-state editor/change-caption-size "")
                                    (some-> @caption-element .focus))}
            "Match labels"])
         [:div.caption-size
          [:label.caption-size "Line spacing"
           [:select {:value spacing-mode :aria-label "Caption line spacing"
                     :on-change #(let [mode (.-value (.-target %))
                                       spacing (when-not (= mode "default") (keyword mode))]
                                   (swap! app-state editor/change-caption-spacing spacing))}
            [:option {:value "default"} "Default"]
            [:option {:value "auto"} "Automatic"]
            [:option {:value "variable"} "Variable"]
            [:option {:value "fixed"} "Fixed (pt)"]]]
          (when fixed?
            [:input {:type "number" :step "any" :aria-label "Caption line spacing in points"
                     :min captions/min-fixed-spacing :max captions/max-fixed-spacing :value (str spacing)
                     :on-change #(swap! app-state editor/change-caption-spacing (.-value (.-target %)))}])]
         [:label.caption-size "Wrap width (pt)"
          [:input {:type "number" :min 1 :max captions/max-wrap-width :step 1
                   :aria-label "Caption wrap width in points" :placeholder (if condition "Auto" "None")
                   :value (or wrap-input "")
                   :on-change #(let [field (.-target %)]
                                 (swap! app-state editor/change-caption-wrap
                                        (when-not (.. field -validity -badInput) (.-value field))))}]]
         (when-not (or condition-caption? definition)
           (let [chemical-label (editor/interpretable-caption draft)]
             [:button {:type "button" :disabled (nil? chemical-label)
                       :title (if chemical-label "Turn this caption into an editable chemical label"
                                  "Enter an atom, ion or known chemical group")
                       :on-click #(do (swap! app-state editor/interpret-caption)
                                      (when-not (:text-edit @app-state) (events/focus-canvas! @(:svg-element session))))}
              "Interpret chemically"]))])
      (when error [:p.atom-error {:role "alert"} error])]]))

(def bond-display-options
  [[:solid "Solid"] [:bold "Bold"] [:dash "Dashed"]
   [:wedge "Wedge from 1"] [:wedge-end "Wedge from 2"] [:hash "Hashed wedge from 1"] [:hash-end "Hashed wedge from 2"]
   [:wavy "Wavy"] [:hollow "Hollow wedge from 1"] [:hollow-end "Hollow wedge from 2"]
   [:dative "Coordinate 1 → 2"] [:dative-end "Coordinate 2 → 1"]])

(defn bond-choice [{:keys [app-state]} field label value options & [{:keys [preview! focus?]
                                                                   :or {focus? (= field :order)}}]]
  [:label [:span label]
   [:select {:value (str value) :auto-focus focus? :aria-label label
             :on-change #(let [choice (.-value (.-target %))
                               value (ffirst (filter (fn [[key]] (= choice (str key))) options))]
                           (if preview! (preview! value)
                             (swap! app-state editor/preview-bond field value)))}
    (for [[key text disabled?] options] ^{:key (str key)} [:option {:value (str key) :disabled disabled?} text])]])

(def ^:private bond-order-options
  [[1 "Single"] [1.5 "Aromatic (1.5)"] [2 "Double"] [3 "Triple"]
   [:single-or-double "Single or double"] [:single-or-aromatic "Single or aromatic"]
   [:double-or-aromatic "Double or aromatic"] [:any "Any bond order"]])

(defn finish-bond! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-bond-edit) (swap! app-state dissoc :bond-edit))
  (when-not (:bond-edit @app-state) (events/focus-canvas! @svg-element)))

(defn dimension-inputs [dimensions fields {:keys [defaults error-field help-id focus change! labels]}]
  [:div.atom-properties
   (for [[field label] dimensions]
     ^{:key field}
     [:label [:span (get labels field label)]
      [:input {:type "text" :auto-complete "off" :spell-check false
               :auto-focus (= field focus)
               :aria-label (when (contains? labels field) label)
               :input-mode (when-not (= field :spacing) "decimal")
               :value (fields field) :placeholder (defaults field)
               :aria-describedby help-id :aria-invalid (= field error-field)
               :on-change #(change! field (.-value (.-target %)))}]])])

(defn- visible-bond-dimensions [hashed?]
  (cond->> editor/bond-dimensions (not hashed?) (remove #(= :hash-spacing (first %)))))

(defn bond-dimension-controls [{:keys [app-state id-prefix]} base fields error-field hashed?]
  (let [defaults (editor/dimension-fields editor/bond-dimensions (drawing/style base {}))]
    [:details.bond-dimensions
     [:summary "Dimensions"]
     [:p {:id (str id-prefix "-bond-dimensions-help")} "Blank fields inherit their values."]
     [dimension-inputs (visible-bond-dimensions hashed?) fields
      {:defaults (assoc defaults :margin "Inherited") :error-field error-field :help-id (str id-prefix "-bond-dimensions-help")
       :change! #(swap! app-state editor/preview-bond-dimension %1 %2)}]]))

(defn finish-style! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-style-edit) (swap! app-state dissoc :style-edit))
  (when-not (:style-edit @app-state) (events/focus-canvas! @svg-element)))

(defn finish-repeat! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/apply-repeat editor/cancel))
  (when-not (:repeat-edit @app-state) (events/focus-canvas! @svg-element)))

(defn update-transform! [{:keys [app-state svg-element]} step]
  (let [before @app-state
        {:keys [frame-bounds framed-view]} (:transform-edit before)
        after (step before)
        reveal? (and (not (identical? (:history before) (:history after)))
                     (nil? (:transform-edit after)) frame-bounds
                     (= (:view before) framed-view) (get-in before [:canvas-layout :compact?]))]
    (if reveal?
      (do
        ;; The toolbar returns after a compact edit. Paint the reframed
        ;; drawing in the same event as the restored toolbar.
        (flushSync (fn [] (reset! app-state after) (r/flush)))
        (flushSync
         (fn []
           (swap! app-state (fn [state]
                              (let [svg @svg-element
                                    {:keys [view size] :as measured} (measure-viewport state svg)]
                                (update-viewport measured svg (editor/reveal-bounds view size frame-bounds) size))))
           (r/flush))))
      (reset! app-state after))))

(defn finish-transform! [{:keys [app-state svg-element] :as session} apply?]
  (update-transform! session (if apply? editor/apply-transform-edit editor/cancel))
  (when-not (:transform-edit @app-state) (events/focus-canvas! @svg-element)))

(defn- reflection-controls [{:keys [app-state] :as session} {:keys [size view]}
                            {:keys [axis base arrow error preview allow-overlap?]}]
  (let [[width height] size
        screen-box (partial screen-ink-box view)
        [left _ _ bottom :as target] (screen-box (picking/object-box base arrow))
        panel-width (max 0 (min 246 (- width 12)))
        panel-height (max 0 (min 118 (- height 12)))
        preferred {:left (max 6 (min left (- width panel-width 6)))
                   :top (max 6 (min (+ bottom 6) (- height panel-height 6))) :max-height panel-height}
        controls (clear-inline-controls size preferred
                   [panel-width panel-height] target (mapv screen-box (inline-control-boxes base nil)) {})]
    [:form.inline-text-editor {:role "dialog" :aria-label (if (= axis :x) "Flip horizontally" "Flip vertically")
                               :on-submit #(do (.preventDefault %) (finish-transform! session true))
                               :on-key-down #(when (= "Escape" (.-key %))
                                               (.preventDefault %) (.stopPropagation %) (finish-transform! session false))}
     [:div.inline-text-tools.reflection-tools {:style (assoc controls :width panel-width)}
      [:p.atom-error {:role "alert"} error]
      [:label.transform-overlap
       [:input {:type "checkbox" :auto-focus true :checked (boolean allow-overlap?)
                :on-change #(swap! app-state editor/allow-transform-overlap (.. % -target -checked))}]
       "Allow arrow overlap"]
      [:div.atom-actions
       [:button {:type "button" :title "Esc" :on-click #(finish-transform! session false)} "Cancel"]
       [:button {:type "submit" :disabled (nil? preview)} "Flip"]]]]))

(defn drawing-style-editor [{:keys [app-state id-prefix] :as session}
                            {:keys [fields error error-field unpainted-bonds]}]
  [:form.atom-editor.drawing-style-editor
   {:role "dialog" :aria-label "Drawing style"
    :on-submit #(do (.preventDefault %) (finish-style! session true))
    :on-key-down #(when (= "Escape" (.-key %))
                    (.preventDefault %) (.stopPropagation %) (finish-style! session false))}
   [:div.atom-editor-heading [:strong "Drawing style"] [:span "Enter to apply · Esc to cancel"]]
   [dimension-inputs editor/drawing-dimensions fields
    {:defaults (editor/dimension-fields editor/drawing-dimensions m/reference-style)
     :error-field error-field :help-id (str id-prefix "-drawing-dimensions-help") :focus :bond-length
     :change! #(swap! app-state editor/preview-style-dimension %1 %2)}]
   [:p.dimension-help {:id (str id-prefix "-drawing-dimensions-help")} "Clear a field to restore its reference value."]
   (when error [:p.atom-error {:role "alert"} error])
   [:div.atom-actions
    (when (seq unpainted-bonds)
      [:button {:type "button"
                :on-click #(fit-items! session @app-state (mapv (fn [id] [:bonds id]) unpainted-bonds) ".drawing-style-editor")}
       (if (next unpainted-bonds) "Show bonds" "Show bond")])
    [:button {:type "button" :on-click #(finish-style! session false)} "Cancel"]
    [:button {:type "submit" :disabled (boolean error)} "Apply"]]])

(defn- artwork-formatting-style [{:keys [view size]} document items width height minimum-height
                                 & [{:keys [gap avoid ink top-positioned? comparison]}]]
  (let [[canvas-width canvas-height] size
        screen (partial screen-ink-box view)
        [left _ right bottom :as target] (screen (arrange/bounds document items))
        gap (or gap 6)
        width (min width (max 0 (- canvas-width (* 2 gap))))
        height (min height (max 0 (- canvas-height (* 2 gap))))
        preferred {:left (max gap (min (/ (- (+ left right) width) 2) (- canvas-width width gap)))
                   :top (max gap (min (+ bottom (inc gap)) (- canvas-height height gap)))
                   :max-height height}
        artwork (into (mapv screen (inline-control-boxes document nil)) (map screen)
                      (when comparison (inline-control-boxes comparison nil)))
        fit (fn [boxes]
              (let [layout (clear-inline-controls size preferred [width height] target boxes
                                                  {:minimum-height minimum-height :gap gap
                                                   :top-positioned? top-positioned?})]
                (when (:max-width layout) layout)))
        layout (or (when avoid (fit (conj artwork avoid)))
                   (fit artwork)
                   (when ink
                     (let [boxes (mapv screen @ink)]
                       (or (when avoid (fit (conj boxes avoid))) (fit boxes))))
                   preferred)]
    (assoc layout :width (:max-width layout width))))

(defn- item-menu-target-boxes [document targets]
  (into []
        (mapcat (fn [[kind id]]
                  (case kind
                    :nodes [(drawing/bounds document [id] [])]
                    :bonds (when-let [box (drawing/bond-ink-box (drawing/bond document id))] [box])
                    :ring-face [(v/points-box (ring-fills/points document id))]
                    :objects (drawing/object-ink-boxes document id))))
        targets))

(defn- ink-coverage [[left top right bottom] boxes]
  (reduce (fn [area [l t r b]]
            (+ area (* (max 0 (- (min right r) (max left l)))
                       (max 0 (- (min bottom b) (max top t))))))
          0 boxes))

(defn- item-menu-style [{:keys [view size]} document {:keys [anchor target targets branch-preview-box reaction-caption atom-mark]}
                        [width content-height]]
  (let [[canvas-width canvas-height] size
        gap 4
        height (max 0 (min content-height (cond reaction-caption 45 atom-mark 76 :else 240)
                           (- canvas-height (* 2 gap))))
        screen (partial screen-ink-box view)
        [x y] (mapv (fn [value dimension] (max gap (min (- dimension gap) value)))
                    (screen (into anchor anchor)) size)
        point [x y]
        mark-box (when-let [[a b] (:box atom-mark)] (into a b))
        [_ top _ bottom :as ink] (if-let [box (or branch-preview-box mark-box)]
                                   (v/points-box (conj (v/box-corners (screen box)) point))
                                   (into point point))
        above (- top (* 2 gap))
        below (- canvas-height bottom (* 2 gap))
        [top bottom] (if (< (max above below) 45) [y y] [top bottom])
        above? (> top (- canvas-height bottom))
        edge (if above? (- canvas-height top) bottom)
        room (max 0 (- canvas-height edge (* 2 gap)))
        compact-ring-pair? (and (< canvas-height 150) (item-menu/ring-overlap-pair? targets))
        first-actions (cond
                        compact-ring-pair? 67
                        (= :bonds (first target)) 46)
        inset (max 0 (- (min height (or first-actions 0)) room))
        preferred {:left (max gap (min (+ x gap) (- canvas-width width gap)))
                   (if above? :bottom :top) (- (+ edge gap) inset)
                   :max-height height}
        viewport [0 0 canvas-width canvas-height]
        screen-boxes (fn [boxes]
                       (into [] (comp (map screen) (filter #(v/boxes-intersect? viewport %))) boxes))
        artwork (screen-boxes (inline-control-boxes document nil))
        details (delay (screen-boxes (formatting-ink document)))
        near-distance 40
        fit (fn [boxes nearby-gaps maximum-separation & [limit cost]]
              (let [height (min height (or limit height))
                    layout (clear-inline-controls size (assoc preferred :max-height height) [width height] ink boxes
                                                  {:gap gap :nearby-gaps nearby-gaps
                                                   :maximum-separation maximum-separation
                                                   :proximity-point (when maximum-separation point)
                                                   :placement-cost cost
                                                   :minimum-height (if (and (next targets) (not compact-ring-pair?))
                                                                     105 (or first-actions 45))})]
                (when (:max-width layout) (update layout :max-height min height))))
        clear-layout (or (fit artwork 6 nil)
                         (fit @details nil nil)
                         (assoc preferred :max-height (min height (+ room inset) 140)))
        {menu-left :left menu-top :top menu-bottom :bottom menu-height :max-height} clear-layout
        menu-top (if (number? menu-top) menu-top (- canvas-height menu-bottom menu-height))
        gap-from-point (picking/box-distance [menu-left menu-top (+ menu-left width) (+ menu-top menu-height)] point)]
    (if (<= gap-from-point near-distance)
      clear-layout
      (or (fit artwork 6 near-distance)
          (fit @details 8 near-distance)
          (when target
            ;; Keep the pointed candidates visible while allowing a short
            ;; menu to cover some unrelated ink on very dense drawings.
            (fit (screen-boxes (item-menu-target-boxes document (or (seq targets) [target])))
                 6 near-distance (if (next targets) 132 118)
                 #(ink-coverage % @details)))
          clear-layout))))

(defn- position-item-menu! [state document menu ^js element]
  (let [style (.-style element)
        width (.-offsetWidth element)
        ;; Include the hidden rows when a short pane has clipped the menu.
        height (+ (.-scrollHeight element) (- (.-offsetHeight element) (.-clientHeight element)))
        {:keys [left top bottom max-height]} (item-menu-style state document menu [width height])]
    (set! (.-left style) (str left "px"))
    (set! (.-top style) (if (number? top) (str top "px") "auto"))
    (set! (.-bottom style) (if bottom (str bottom "px") ""))
    (set! (.-maxHeight style) (str max-height "px"))))

(defn- focus-inline-button! [app-state edit-key event]
  ;; WebKit can leave focus outside the form after a button click.
  (when (edit-key @app-state)
    (when-let [button (.closest (.-target event) "button")]
      (.focus button #js {:preventScroll true}))))

(defn- focus-pressed-button! [event]
  ;; WebKit can blur the editor before a click unless its button takes focus first.
  (when-let [button (.closest (.-target event) "button")]
    (.preventDefault event)
    (when-not (.-disabled button) (.focus button #js {:preventScroll true}))))

(defn- focus-checkbox! [event]
  (some-> (.-currentTarget event) (.querySelector "input[type=checkbox]") (.focus #js {:preventScroll true})))

(defn- inline-toolbar-navigation! [event]
  (when-let [step ({"ArrowLeft" -1 "ArrowRight" 1} (.-key event))]
    (let [target (.-target event)]
      (when-let [toolbar (.closest target "[role=toolbar], [data-format-options]")]
        (let [buttons (into [] (filter #(pos? (.. % getClientRects -length)))
                            (array-seq (.querySelectorAll toolbar "button:not([disabled]), summary")))
              index (first (keep-indexed #(when (identical? %2 target) %1) buttons))]
          (when (some? index)
            (.preventDefault event)
            (.focus (buttons (mod (+ index step) (count buttons))))))))))

(defn- caption-format-editor [{:keys [app-state svg-element]}
                             {:keys [base ids preview settings? size-input error] :as draft}]
  (let [state @app-state
        {:keys [font size text-anchor] :as fields} (editor/caption-format-values (or preview base) ids)
        initial-size (:size (editor/caption-format-values base ids))
        fonts (cond-> ["Helvetica" "Arial" "Times New Roman"] (string? font) (conj font))
        size-value (if (contains? draft :size-input) (or size-input "") (if (= :mixed size) "" (str size)))
        width (if settings? 268 200)
        height (+ (if settings? 122 38) (if error 38 0))
        layout (artwork-formatting-style state base (mapv #(vector :objects %) ids) width height 38
                                         {:comparison preview :gap 4})
        change! #(swap! app-state editor/preview-caption-format %1 %2)
        emphasis! #(change! % (not (true? (fields %))))
        finish! (fn [apply?]
                  (if apply? (swap! app-state editor/apply-caption-format) (swap! app-state dissoc :caption-format))
                  (when-not (:caption-format @app-state) (events/focus-canvas! @svg-element)))]
    [:form.inline-text-editor
     {:role "dialog" :aria-label "Format selected captions" :aria-description (str (count ids) " captions")
      :on-submit #(do (.preventDefault %) (finish! true))
      :on-key-down (fn [event]
                     (.stopPropagation event)
                     (let [key (.-key event)
                           emphasis (when (or (.-metaKey event) (.-ctrlKey event))
                                      ({"b" :bold "i" :italic "u" :underline} (str/lower-case key)))]
                       (cond
                         (= key "Escape") (do (.preventDefault event) (finish! false))
                         (= key "Enter") (do (.preventDefault event) (finish! true))
                         emphasis (do (.preventDefault event) (emphasis! emphasis))
                         :else (inline-toolbar-navigation! event))))}
     [:div.inline-text-tools.caption-tools.caption-format-tools
      {:style layout :data-narrow (when (< (:width layout) 180) true)
       :on-click #(focus-inline-button! app-state :caption-format %)}
      [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label "Caption formatting"}
       (for [[field label shortcut icon] [[:bold "Bold" "B" [:strong "B"]]
                                          [:italic "Italic" "I" [:em "I"]]
                                          [:underline "Underline" "U" [:u "U"]]]]
         ^{:key field}
         [:button {:type "button" :aria-label label :title (str label " · ⌘/Ctrl+" shortcut)
                   :auto-focus (= field :bold)
                   :aria-pressed (if (= :mixed (fields field)) "mixed" (fields field))
                   :on-click #(emphasis! field)} icon])
       [:button {:type "button" :aria-label "Text settings" :title "Text settings"
                 :aria-expanded (boolean settings?) :on-click #(swap! app-state update-in [:caption-format :settings?] not)}
        (tool-icons/icon :more)]
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter" :disabled (boolean error)}
        (tool-icons/icon :apply)]]
      (when settings?
        [:div.caption-settings
         [:select {:aria-label "Caption font" :value (case font :mixed "__mixed" nil "" font)
                   :on-change #(change! :font (not-empty (.. % -target -value)))}
          (when (= font :mixed) [:option {:value "__mixed" :disabled true} "Mixed fonts"])
          [:option {:value ""} "Drawing font"]
          (for [font (distinct fonts)] ^{:key font} [:option {:value font} font])]
         [:label.caption-size "Size (pt)"
          [:input {:type "number" :step "any" :min 1 :max captions/max-point-size :aria-label "Caption size in points"
                   :aria-invalid (boolean error) :value size-value
                   :placeholder (when (= :mixed initial-size) "Mixed")
                   :on-change #(let [input (.-target %)]
                                 (change! :size (when-not (.. input -validity -badInput) (.-value input))))}]]
         [:button {:type "button" :title "Use the drawing’s atom label size" :aria-label "Match atom label size"
                   :on-click #(change! :size (str (:font-size (drawing/style base {}))))} "Match labels"]
         [:select {:aria-label "Caption alignment" :value (if (= :mixed text-anchor) "__mixed" text-anchor)
                   :on-change #(change! :text-anchor (.. % -target -value))}
          (when (= :mixed text-anchor) [:option {:value "__mixed" :disabled true} "Mixed alignment"])
          [:option {:value "start"} "Left"]
          [:option {:value "middle"} "Centre"]
          [:option {:value "end"} "Right"]]])
      (when error [:p.atom-error {:role "alert"} error])]]))

(defn- selected-bond-settings [{:keys [app-state id-prefix] :as session}
                               {:keys [ids base fields error-field order focus-drawer?]}]
  (let [help-id (str id-prefix "-selected-bond-dimensions-help")
        defaults (editor/dimension-fields editor/bond-dimensions (drawing/style base {})
                                         #(str (js/Number (.toPrecision % 4))))
        defaults (into defaults (keep (fn [[key value]] (when (= :mixed value) [key "Mixed"]))) fields)
        values (update-vals fields #(if (= :mixed %) "" %))
        hashed? (some #(#{:hash :hash-end} (get-in base [:bonds % :display])) ids)
        dimensions (sort-by (comp {:line-width 0 :spacing 1 :bold-width 2 :margin 3 :hash-spacing 4} first)
                            (visible-bond-dimensions hashed?))
        regular-orders #{1 2 3}
        order-options (into [[nil "Original orders"]] (remove (comp regular-orders first)) bond-order-options)]
    [:div.atom-label-settings.bond-settings.selected-bond-settings
      [dimension-inputs dimensions values
       {:defaults defaults :error-field error-field :help-id help-id :focus (when focus-drawer? :line-width)
        :labels {:spacing "Spacing (pt / %)"}
        :change! #(swap! app-state editor/preview-selected-bonds {:dimensions {%1 %2}})}]
      [:p.dimension-help {:id help-id} "Clear an edited field to inherit its drawing default."]
      [:button {:type "button"
                :on-click #(swap! app-state editor/preview-selected-bonds {:dimensions (zipmap (keys fields) (repeat ""))})}
       "Use drawing defaults"]
      [bond-choice session :order "Aromatic or query order" order
       (cond-> order-options (regular-orders order) (conj [order "Standard order chosen above" true]))
       {:focus? false :preview! #(swap! app-state editor/preview-selected-bonds {:order %})}]]))

(defn- bond-preview-icon [properties]
  (let [document (assoc m/blank :nodes {1 {:pos [2 6]} 2 {:pos [20 6]}}
                        :bonds {3 (assoc properties :nodes #{1 2} :ends [1 2] :style {:color "currentColor"})})]
    [:svg.brush-preview {:viewBox "0 0 22 12" :aria-hidden true} (drawing/bond document 3)]))

(defn- bond-toolbar-style [{:keys [size view] :as state} {:keys [id ids anchor base]} button-count]
  (let [bond (or id anchor)
        targets (map #(vector :bonds %) (if bond [bond] ids))
        shallow? (< (second size) 200)
        ;; Match the caption buttons: 27 px, with a 2 px gap and 8 px of outer padding and border.
        button-pitch 29
        toolbar-width (+ 6 (* button-pitch button-count))
        available-width (min toolbar-width (- (first size) 12))
        buttons-per-row (max 1 (quot (- available-width 6) button-pitch))
        toolbar-height (+ 8 (* button-pitch (js/Math.ceil (/ button-count buttons-per-row))))
        ;; Let any drawer use the clear space behind the same action row.
        panel-height (+ toolbar-height 78)
        minimum-height (+ toolbar-height 38)
        options (when shallow?
                  {:avoid (when bond (some->> (drawing/bond base bond) drawing/bond-ink-box
                                              (screen-ink-box view)))
                   :ink (delay (formatting-ink base))})
        layout (artwork-formatting-style state base targets toolbar-width panel-height minimum-height options)]
    (or (when (:max-width layout) layout)
        (when shallow?
          ;; Three 26 px controls per row let the panel fit beside a ring
          ;; when the full-width row would leave the drawer no room.
          (let [stacked-height (+ 6 (* 28 (js/Math.ceil (/ button-count 3))))
                stacked (artwork-formatting-style state base targets 90 (+ stacked-height 78)
                                                   (+ stacked-height 38) options)]
            (when (:max-width stacked) (assoc stacked :stacked? true))))
        (artwork-formatting-style state base targets toolbar-width panel-height toolbar-height options))))

(defn- toggle-format-drawer! [app-state edit-key drawer & [focus?]]
  (swap! app-state update edit-key
         #(assoc % :panel (when (or focus? (not= (:panel %) drawer)) drawer) :focus-drawer? focus?)))

(defn- inline-drawer-navigation! [event open!]
  (let [key (.-key event)
        target (.-target event)
        form (.-currentTarget event)]
    (case key
      "ArrowDown"
      (when-let [drawer (.getAttribute target "data-format-drawer")]
        (.preventDefault event)
        (if-let [options (.querySelector form (str "[data-format-options=" drawer "]"))]
          (some-> (or (.querySelector options "button[aria-pressed=true]:not([disabled])")
                      (.querySelector options "input:not([disabled]), button:not([disabled])"))
                  .focus)
          (open! (keyword drawer) true))
        true)
      "ArrowUp"
      (when-let [options (.closest target "[data-format-options]")]
        (.preventDefault event)
        (some-> (.querySelector form (str "[data-format-drawer=" (.getAttribute options "data-format-options") "]")) .focus)
        true)
      nil)))

(defn- bond-editor-keys! [session change! choose-order! side? toggle-drawer! event]
  (let [key (.-key event)
        target (.-target event)
        typing? (#{"INPUT" "SELECT"} (.-tagName target))
        command? (or (.-ctrlKey event) (.-metaKey event) (.-altKey event))]
    (.stopPropagation event)
    (cond
      (= key "Escape") (do (.preventDefault event) (finish-bond! session false))
      (= key "Enter") (do (.preventDefault event) (finish-bond! session true))
      (and (not typing?) (not command?))
      (cond
        (#{"1" "2" "3"} key)
        (do (.preventDefault event)
            (choose-order! (js/Number key))
            (some-> (.-currentTarget event)
                    (.querySelector (str ".bond-toolbar button[aria-keyshortcuts='" key "']"))
                    (.focus #js {:preventScroll true})))

        (= "b" (str/lower-case key))
        (do (.preventDefault event)
            (when-not (.-repeat event)
              (some-> (.-currentTarget event)
                      (.querySelector ".bond-toolbar button[aria-keyshortcuts=B]:enabled")
                      .click)))

        (and side? (#{"l" "c" "r"} (str/lower-case key)))
        (do (.preventDefault event)
            (change! :double-side ({"l" -1 "c" 0 "r" 1} (str/lower-case key))))

        :else (or (inline-drawer-navigation! event toggle-drawer!)
                  (inline-toolbar-navigation! event))))))

(defn- sampling-controls [{:keys [app-state svg-element]} {:keys [base preview styled error]} item options]
  (let [pending? (or error (not= base (or preview styled base)))]
    [:<>
     [:div.caption-controls {:role "group" :aria-label "Sample from drawing"
                             :on-key-down #(when (= "Enter" (.-key %)) (.stopPropagation %))}
      (for [[label title start] options]
        ^{:key label}
        [:button {:type "button" :title title :disabled (boolean pending?)
                  :on-click #(do (swap! app-state start)
                                 (events/focus-canvas! @svg-element))}
         label])]
     (when pending? [:p.dimension-help (str "Apply or cancel current " item " edits before sampling.")])]))

(defn- bond-editor-settings [{:keys [app-state id-prefix] :as session} {:keys [id base fields error-field] :as edit} displays]
  (let [{:keys [order query-order display display2 double-side topology reaction-center reaction-center-hidden?
                dimensions length fixed]} fields
        [a-id b-id] (m/ends (get-in base [:bonds id]))
        ring-length-help (str id-prefix "-ring-length-help")
        crossed? (m/crossed-double? fields)]
    [:div.atom-label-settings.bond-settings
     [sampling-controls session edit "bond"
      [["Sample length…" "Scale the molecule around this bond to match a reference length"
        #(editor/begin-bond-alignment % id :length)]
       ["Sample stroke…" "Copy a reference bond’s ink, widths, and spacing"
        #(editor/begin-bond-alignment % id :stroke-style)]]]
     [:div.atom-properties
      [bond-choice session :order "Order" (or query-order order) bond-order-options]
      [bond-choice session :display "Stroke" display displays]
      [bond-choice session :topology "Query topology" topology
       [[nil "Unspecified"] [:ring "Ring"] [:chain "Chain"] [:ring-or-chain "Ring or chain"]]]
      [bond-choice session :reaction-center "Reacting centre" reaction-center
       [[nil "Unmarked"] [:centre "Centre"] [:made-or-broken "Made or broken"] [:order-changed "Order changes"]
        [:made-or-changed "Made, broken, or changes order"] [:not-centre "Outside centre"]
        [:unchanged "Unchanged"] [:unmapped "Unmapped"]]]
      (when (m/marked-reacting-centres reaction-center)
        [:label
         [:span "Show reacting-centre mark"]
         [:input {:type "checkbox" :checked (not reaction-center-hidden?)
                  :on-change #(swap! app-state editor/preview-bond :reaction-center-hidden? (not (.. % -target -checked)))}]])
      (when (and (#{1.5 2} order) (not crossed?))
        [bond-choice session :double-side "Second stroke position" double-side
         [[nil "Automatic"] [-1 "Left of 1 → 2"] [0 "Centred"] [1 "Right of 1 → 2"]]])
      (when (and (= 2 order) (not crossed?))
        [bond-choice session :display2 "Second stroke" display2 [[nil "Inherit"] [:solid "Solid"] [:dash "Dashed"]]])
      (when (some? length)
        [:<>
         [:label [:span "Length (pt)"]
          [:input {:type "text" :auto-complete "off" :input-mode "decimal" :value length
                   :aria-invalid (= :length error-field) :aria-describedby (when-not fixed ring-length-help)
                   :on-change #(swap! app-state editor/preview-bond :length (.-value (.-target %)))}]]
         (if fixed
           [bond-choice session :fixed "Keep fixed" fixed [[a-id "End 1"] [b-id "End 2"]]]
           [:small.dimension-help {:id ring-length-help} "Scales the whole molecule around this bond."])])]
     [bond-dimension-controls session base dimensions error-field (#{:hash :hash-end} display)]]))

(defn- bond-editor-positions [angle side initial-side change! focus-drawer?]
  [:div.caption-controls.bond-strokes {:role "group" :aria-label "Second stroke position" :data-format-options "positions"}
   (for [[value label shortcut] (cond-> [[nil "Automatic placement" nil] [-1 "Left of bond" "L"]
                                       [0 "Centred on bond" "C"] [1 "Right of bond" "R"]]
                                 (= :mixed initial-side) (conj [:mixed "Restore original positions" nil]))]
     ^{:key (str value)}
     [:button {:type "button" :aria-label label :title (cond-> label shortcut (str " · " shortcut))
               :aria-keyshortcuts shortcut :aria-pressed (= side value)
               :auto-focus (and focus-drawer? (= side value))
               :on-click #(change! :double-side value)}
      (case value
        nil (tool-icons/icon :reset)
        :mixed (tool-icons/icon :parallel)
        (item-menu/second-stroke-icon angle value))])])

(defn bond-editor [{:keys [app-state] :as session}
                   {:keys [id ids base preview double-ids initial-side shown-side fields panel error focus-drawer?] :as edit}]
  (let [document (or preview base)
        {:keys [order query-order]} fields
        display (drawing/stroke-display fields 0)
        {:keys [shown-order bold-enabled? bold-state outline-enabled? outline-state]}
        (if ids (editor/selected-bond-format document ids)
          {:shown-order (or query-order order) :bold-enabled? (editor/bold-stroke? fields) :bold-state (= display :bold)})
        side? (if ids (seq double-ids) (m/positionable-double? fields))
        bond (when (and id side?) (get-in document [:bonds id]))
        angle (if bond (item-menu/bond-screen-angle document bond) 0)
        outline-control? (and ids (or outline-enabled?
                                      (and preview (:outline-enabled? (editor/selected-bond-format base ids)))))
        button-count (if (or id outline-control?) 9 8)
        displays (cond query-order (filter (comp m/query-bond-displays first) bond-display-options)
                       (= 1 order) bond-display-options
                       :else
                   (for [[type label] bond-display-options
                         :when (or (= display type) ((construction/multiple-bond-displays order) type))]
                     [type (if (and (= 2 order) (= type :wavy)) "Crossed (unknown E/Z)" label)]))
        change! (if ids #(swap! app-state editor/preview-selected-bonds {%1 %2})
                    #(swap! app-state editor/preview-bond %1 %2))
        toggle! (partial toggle-format-drawer! app-state :bond-edit)
        choose-order! (fn [order]
                        (change! :order order)
                        (when (and (= panel :positions) (not= 2 order)) (toggle! :positions)))
        side (if ids shown-side (:double-side fields))
        shown-side (when side? (if bond (drawing/double-side document bond) side))
        side-scope (when (and ids side?) (str (count double-ids) " of " (count ids) " selected bonds"))
        style (bond-toolbar-style @app-state edit button-count)]
    [:form.inline-text-editor.bond-editor
     {:role "dialog" :aria-label (if ids "Edit selected bonds" "Edit bond")
      :aria-description (when ids (str (count ids) " bonds"))
      :on-submit #(do (.preventDefault %) (finish-bond! session true))
      :on-key-down #(bond-editor-keys! session change! choose-order! side? toggle! %)}
     [:div.inline-text-tools.bond-tools
      {:style (dissoc style :stacked?) :data-drawer-above (when (number? (:bottom style)) true)
       :data-stacked (:stacked? style)
       :on-click #(focus-inline-button! app-state :bond-edit %)}
      [:div.caption-controls.floating-formatting-toolbar.bond-toolbar {:role "toolbar" :aria-label "Bond formatting"}
       (for [[n label] [[1 "Single bond"] [2 "Double bond"] [3 "Triple bond"]]]
         ^{:key n}
         [:button {:type "button" :aria-label label :title (str label " · " n)
                   :aria-keyshortcuts (str n)
                   :aria-pressed (= n shown-order) :auto-focus (= n (if (#{2 3} shown-order) shown-order 1))
                   :on-click #(choose-order! n)}
          (bond-preview-icon {:order n :display :solid})])
       [:button {:type "button" :aria-label "Bold" :title "Bold stroke on regular bonds · B" :aria-keyshortcuts "B"
                 :aria-pressed bold-state :disabled (not bold-enabled?)
                 :on-click #(if ids
                              (change! :bold? (not (true? bold-state)))
                              (change! :display (if (= display :bold) :solid :bold)))}
        (bond-preview-icon {:order 1 :display :bold})]
       (if ids
         (when outline-control?
           [:button {:type "button" :aria-label "Hollow wedges"
                     :title (if (true? outline-state) "Fill the selected wedges" "Outline the selected filled wedges")
                     :aria-pressed outline-state :disabled (not outline-enabled?)
                     :on-click #(change! :wedge-outline? (not (true? outline-state)))}
            (bond-preview-icon {:order 1 :display :hollow})])
         [:button {:type "button" :aria-label "Stroke styles" :title "Stroke styles"
                   :data-format-drawer "strokes" :aria-expanded (= panel :strokes) :on-click #(toggle! :strokes)}
          (if (#{:solid :bold} display) (tool-icons/icon :wedge)
            (bond-preview-icon {:order order :display display}))])
       [:button {:type "button" :aria-label "Second stroke position"
                 :title (str "Second stroke position" (when (and side? (nil? side)) " (automatic)")
                             (when side-scope (str " · " side-scope)) " · L / C / R")
                 :aria-description side-scope
                 :aria-keyshortcuts "L C R"
                 :data-format-drawer "positions" :aria-expanded (and (boolean side?) (= panel :positions))
                 :disabled (not side?) :on-click #(toggle! :positions)}
        (case shown-side
          nil (tool-icons/icon :double)
          :mixed (tool-icons/icon :parallel)
          (item-menu/second-stroke-icon angle shown-side))]
       [:button {:type "button" :aria-label "Bond settings" :title "Bond settings" :aria-expanded (= panel :settings)
                 :data-format-drawer (when ids "settings")
                 :on-click #(toggle! :settings)}
        (tool-icons/icon :more)]
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc" :on-click #(finish-bond! session false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter" :disabled (or (boolean error) (and ids (nil? preview)))}
        (tool-icons/icon :apply)]]
      (when error [:p.atom-error.bond-error {:role "alert"} error])
      (when (= panel :strokes)
        [:div.caption-controls.bond-strokes {:role "group" :aria-label "Stroke styles" :data-format-options "strokes"}
         (for [[value label] displays]
           ^{:key value}
           [:button {:type "button" :aria-label label :title label :aria-pressed (= display value)
                     :auto-focus (and focus-drawer? (= value display))
                     :on-click #(change! :display value)}
            (bond-preview-icon {:order order :display value})])])
      (when (and side? (= panel :positions))
        [bond-editor-positions angle side initial-side change! focus-drawer?])
      (when (= panel :settings)
        [:div.bond-settings-drawer {:data-format-options (when ids "settings")}
         (if ids [selected-bond-settings session edit] [bond-editor-settings session edit displays])])]]))

(defn finish-arrow! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-arrow) (swap! app-state dissoc :arrow-edit))
  (when-not (:arrow-edit @app-state) (events/focus-canvas! @svg-element)))

(def arrowheads [[:none "None"] [:full "Full"] [:half-left "Half left"] [:half-right "Half right"]])
(def ^:private tail-arrowheads [[:none "No tail head"] [:full "Full tail head"]
                                [:half-left "Left tail barb"] [:half-right "Right tail barb"]])

(def arrow-type-labels
  [[:normal "Reaction arrow"] [:equilibrium "Equilibrium"] [:both "Resonance"]
   [:retrosynthetic "Retrosynthesis"] [:fishhook "Fishhook"] [:no-go "No reaction"]
   [:none "Line"] [:wavy "Wavy line"]])

(def ^:private arrow-icon-style
  (assoc m/reference-style :color "currentColor" :line-width 1.3
         :head-width 4.6 :head-length 8.2 :head-center 7.1))

(def ^:private arrow-shaft-styles [[:solid "Solid"] [:dash "Dashed"] [:bold "Bold"] [:wavy "Wavy"]])
(def ^:private arrow-head-fills [[:solid "Solid"] [:hollow "Hollow"] [:open "Open"]])

(defn- arrow-appearance-icon [type properties]
  (let [shape (when (= :fishhook type) :circular)]
    [:svg.arrow-preview {:viewBox "0 -5 52 28" :aria-hidden true :focusable "false"}
     (arrows/render (merge (editor/arrow-sample type shape nil) properties) arrow-icon-style)]))

(defn arrow-choice [{:keys [app-state]} field label value options]
  [:label [:span label]
   [:select {:aria-label label :value (name value)
             :on-change #(swap! app-state editor/preview-arrow field (keyword (.-value (.-target %))))}
    (when (= value :mixed) [:option {:value "mixed" :disabled true} "Mixed"])
    (for [[choice label] options] ^{:key choice} [:option {:value (name choice)} label])]])

(defn arrow-dimension [{:keys [app-state]} field label value & [focus?]]
  (let [{:keys [ids initial]} (:arrow-edit @app-state)]
    [:label [:span label]
     [:input {:type "number" :step "any" :required (nil? ids)
              :auto-focus focus?
              :value (if (= value :mixed) "" value) :placeholder (when (= :mixed (initial field)) "Mixed")
              :on-change #(swap! app-state editor/preview-arrow field (.-value (.-target %)))}]]))

(defn- arrow-editor-settings [session {:keys [base fields focus-drawer?] :as edit} clearance]
  [:div.atom-label-settings.arrow-settings {:data-format-options "settings"}
   [:div.atom-properties
    [arrow-dimension session :line-width (if (= :bold (:line-type fields)) "Head scale (pt)" "Line width (pt)")
     (:line-width fields) focus-drawer?]
    (when (:shaft-spacing fields) [arrow-dimension session :shaft-spacing "Shaft gap (pt)" (:shaft-spacing fields)])]
   clearance
   [:div.atom-properties.arrow-additional-settings
    (when (:equilibrium-ratio fields) [arrow-dimension session :equilibrium-ratio "Forward to reverse ratio" (:equilibrium-ratio fields)])
    [arrow-choice session :no-go "No-reaction mark" (:no-go fields) [[:none "None"] [:cross "Cross"] [:hash "Double slash"]]]
    (when (:path-kind fields)
      [arrow-choice session :path-kind "Curve controls" (:path-kind fields)
       [[:bend "Bend handle"] [:bezier "Bézier handles"]]])]
   (when (next (filter #(= :arrow (:kind %)) (vals (:objects base))))
     [sampling-controls session edit "arrow"
      [["Sample stroke…" "Copy a reference arrow’s ink, widths, and shaft pattern" editor/begin-arrow-stroke-match]]])
   (when (:head-length fields)
     [:details.arrow-dimensions
      [:summary "Arrowhead dimensions"]
      [:div.atom-properties
       [arrow-dimension session :head-length "Head length (pt)" (:head-length fields)]
       (when (:head-center fields) [arrow-dimension session :head-center "Head inset (pt)" (:head-center fields)])
       (when (:head-width fields) [arrow-dimension session :head-width "Head half-width (pt)" (:head-width fields)])]])])

(defn- arrow-toolbar-style [{:keys [size] :as state} base ids button-count]
  (let [pitch 32
        width (+ 8 (* pitch button-count))
        available (min width (- (first size) 8))
        columns (max 1 (quot (- available 6) pitch))
        row-height (+ 6 (* pitch (js/Math.ceil (/ button-count columns))))
        items (mapv #(vector :objects %) ids)
        options {:gap 4 :ink (delay (formatting-ink base))}
        place (fn [room] (artwork-formatting-style state base items width (+ row-height 186)
                                                    (+ row-height room) options))
        layout (place 40)]
    (if (:max-width layout) layout
      (place 28))))

(defn- format-drawer-options [drawer label options current preview-icon change! focus?]
  (let [focused (when focus? (if (some #(= current (first %)) options) current (ffirst options)))]
    [:div.caption-controls.format-drawer-options {:key label :role "group" :aria-label label :data-format-options (some-> drawer name)}
     (for [[choice text] options]
       ^{:key choice}
       [:button {:type "button" :aria-label text :title text :aria-pressed (= current choice)
                 :auto-focus (= focused choice) :on-click #(change! choice)}
        (preview-icon choice)])]))

(def ^:private stereo-group-options
  [[:keep "Keep current groups"] [:none "No group"] [:absolute "Absolute (abs)"]
   [:or "Relative (or)"] [:and "Mixture (&)"]])

(def ^:private stereo-marker-options
  [[:keep "Keep marker visibility"] [:show "Show group marker"] [:hide "Hide group marker"]])

(defn- stereo-group-icon [kind]
  (case kind
    :keep (tool-icons/icon :reset)
    :none (tool-icons/icon :ungroup-stereo)
    (tool-icons/element-icon ({:absolute "abs" :or "or" :and "&"} kind))))

(defn- stereo-marker-icon [choice]
  (tool-icons/icon (case choice :keep :reset :show :compare :hide :hide-label)))

(defn- stereo-editor [{:keys [app-state] :as session}
                      {:keys [base ids kind number visibility preview pending error panel focus-drawer?]}]
  (let [state @app-state
        row-height (if (< (first (:size state)) 208) 70 38)
        drawer-height (if panel 34 0)
        controls (artwork-formatting-style state (or preview base) (map #(vector :nodes %) ids)
                                           198 (+ row-height drawer-height (cond error 52 pending 30 :else 0))
                                           (+ row-height drawer-height) {:comparison base :gap 4})
        toggle! (partial toggle-format-drawer! app-state :stereo-edit)
        count-label (str (count ids) (if (= 1 (count ids)) " centre" " centres"))]
    [:form.inline-text-editor
     {:role "dialog" :aria-label "Stereo groups"
      :on-submit #(do (.preventDefault %) (apply-stereo! session))
      :on-key-down (fn [^js event]
                     (.stopPropagation event)
                     (case (.-key event)
                       "Escape" (do (.preventDefault event) (close-stereo! session))
                       "Enter" (when-not (.. event -nativeEvent -isComposing)
                                 (.preventDefault event) (apply-stereo! session))
                       (when (= "BUTTON" (.. event -target -tagName))
                         (or (inline-drawer-navigation! event toggle!) (inline-toolbar-navigation! event)))))}
     [:div.inline-text-tools.stereo-tools
      {:style controls :on-click #(focus-inline-button! app-state :stereo-edit %)}
      [:div.caption-controls.floating-formatting-toolbar
       {:role "toolbar" :aria-label "Stereo group formatting" :aria-description count-label}
       [:button {:type "button" :aria-label "Group type"
                 :title (str (get (into {} stereo-group-options) kind) " · " count-label)
                 :data-format-drawer "groups" :aria-expanded (= panel :groups) :auto-focus true
                 :on-click #(toggle! :groups)}
        (stereo-group-icon kind)]
       (when (#{:or :and} kind)
         [:input.stereo-group-number {:type "text" :input-mode "numeric" :aria-label "Group number"
                                      :title "Group number · Clear for automatic" :value number :placeholder "Auto"
                                      :auto-complete "off" :spell-check false :aria-invalid (boolean error)
                                      :on-change #(change-stereo! session assoc-in [:stereo-edit :number] (.. % -target -value))}])
       [:button {:type "button" :aria-label "Group marker visibility"
                 :title (get (into {} stereo-marker-options) visibility)
                 :data-format-drawer "visibility" :aria-expanded (= panel :visibility)
                 :on-click #(toggle! :visibility)}
        (stereo-marker-icon (if (= visibility :keep) :show visibility))]
       [:button.stereo-cancel {:type "button" :aria-label "Cancel" :title "Cancel · Esc"
                              :on-click #(close-stereo! session)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter"
                 :disabled (and (nil? preview) (not pending))}
        (tool-icons/icon :apply)]]
      (case panel
        :groups [format-drawer-options :groups "Stereo group types" stereo-group-options kind stereo-group-icon
                 #(when (not= kind %) (change-stereo! session editor/change-stereo-kind %)) focus-drawer?]
        :visibility [format-drawer-options :visibility "Group marker visibility" stereo-marker-options visibility stereo-marker-icon
                     #(when (not= visibility %) (change-stereo! session assoc-in [:stereo-edit :visibility] %)) focus-drawer?]
        nil)
      (when pending [:p {:role "status"} "Checking stereochemistry…"])
      (when error [:p.atom-error {:role "alert"} error])]]))

(defn arrow-editor [{:keys [app-state] :as session}
                    {:keys [id ids base styled preview fields panel error obstacles allow-overlap? type-options focus-drawer?]
                     :as edit}]
  (let [state @app-state
        document (or preview styled base)
        arrow-type (get-in document [:objects id :arrow-type] :normal)
        {:keys [head tail head-type line-type]} fields
        head-control? (or head (not ids))
        tail-drawer? (and tail (not= :retrosynthetic arrow-type))
        barb? (and (not ids) (not (#{:equilibrium :retrosynthetic} arrow-type)) (#{:half-left :half-right} head))
        button-count (+ 4 (if ids 0 1) (if head-control? 1 0) (if barb? 1 0))
        layout (arrow-toolbar-style state base (or ids [id]) button-count)
        toggle! (partial toggle-format-drawer! app-state :arrow-edit)
        change! #(swap! app-state editor/preview-arrow %1 %2)
        shaft-icon #(arrow-appearance-icon :none {:line-type %})
        head-icon #(arrow-appearance-icon :normal {:head (if (= :mixed %) :full %)
                                                   :head-type (if (= :mixed head-type) :solid head-type)})
        fill-icon #(arrow-appearance-icon :normal {:head-type %})
        tail-icon #(arrow-appearance-icon :normal {:head :none :tail %
                                                   :head-type (if (= :mixed head-type) :solid head-type)})
        clearance (when (or error allow-overlap?)
                    [:div.caption-controls.arrow-clearance
                     (when error [:p.atom-error {:role "alert"} error])
                     (when (or allow-overlap? (seq obstacles))
                       [:button {:type "button" :aria-label "Allow overlap"
                                 :title (if ids "Allow overlap on selected arrows" "Allow nearby artwork to overlap this arrow")
                                 :aria-pressed (boolean allow-overlap?) :on-click #(swap! app-state editor/toggle-arrow-overlap)}
                        (tool-icons/icon :overlap)])])]
    [:form.inline-text-editor.arrow-editor
     {:role "dialog" :aria-label (if ids "Edit selected arrows" "Edit arrow")
      :aria-description (when ids (str (count ids) " arrows"))
      :on-submit #(do (.preventDefault %) (finish-arrow! session true))
      :on-key-down (fn [event]
                     (.stopPropagation event)
                     (case (.-key event)
                       "Escape" (do (.preventDefault event) (finish-arrow! session false))
                       "Enter" (do (.preventDefault event) (finish-arrow! session true))
                       (when (= "BUTTON" (.. event -target -tagName))
                         (or (inline-drawer-navigation! event toggle!)
                             (inline-toolbar-navigation! event)))))}
     [:div.inline-text-tools.arrow-edit-tools
      {:style layout :data-drawer-above (when (number? (:bottom layout)) true)
       :on-click #(focus-inline-button! app-state :arrow-edit %)}
      [:div.caption-controls.floating-formatting-toolbar.arrow-edit-toolbar {:role "toolbar" :aria-label "Arrow formatting"}
       (when-not ids
         [:button {:type "button" :aria-label "Arrow style" :title "Arrow style" :aria-expanded (= panel :types)
                   :data-format-drawer "types"
                   :disabled (not (next type-options)) :auto-focus (boolean (next type-options))
                   :on-click #(toggle! :types)}
          (arrow-appearance-icon arrow-type {})])
       [:button {:type "button" :aria-label "Shaft style" :title (if (= line-type :mixed) "Mixed shaft styles" "Shaft style")
                 :aria-expanded (= panel :shafts)
                 :data-format-drawer "shafts"
                 :auto-focus (not (next type-options)) :on-click #(toggle! :shafts)}
        (if (= line-type :mixed) (tool-icons/icon :stroke-width) (shaft-icon line-type))]
       (when head-control?
         [:button {:type "button" :aria-label "Arrowhead options"
                   :title (if (or (= :mixed head) (= :mixed head-type)) "Mixed arrowheads" "Arrowhead options")
                   :aria-expanded (= panel :heads) :data-format-drawer "heads"
                   :disabled (= :retrosynthetic arrow-type) :on-click #(toggle! :heads)}
          (head-icon head)])
       (when barb?
         [:button {:type "button" :aria-label "Flip fishhook barb" :title "Flip fishhook barb"
                   :on-click #(change! :head (if (= :half-right head) :half-left :half-right))}
          (tool-icons/icon :flip-barb)])
       [:button {:type "button" :aria-label "Arrow settings" :title "Arrow settings" :aria-expanded (= panel :settings)
                 :data-format-drawer "settings"
                 :on-click #(toggle! :settings)}
        (tool-icons/icon :more)]
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc" :on-click #(finish-arrow! session false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter" :disabled (boolean error)}
        (tool-icons/icon :apply)]]
      (when (or panel clearance)
        [:div.arrow-edit-drawer
         (when-not (= panel :settings) clearance)
         (case panel
           :types [format-drawer-options :types "Arrow types" (filter (comp type-options first) arrow-type-labels) arrow-type
                   #(arrow-appearance-icon % {}) #(swap! app-state editor/preview-arrow-type %) focus-drawer?]
           :shafts [format-drawer-options :shafts "Shaft styles" arrow-shaft-styles line-type shaft-icon
                    #(change! :line-type %) focus-drawer?]
           :heads [:div.arrow-edit-head-options {:data-format-options "heads"}
                   [format-drawer-options nil "Arrowhead shapes" arrowheads head head-icon #(change! :head %) focus-drawer?]
                   [format-drawer-options nil "Arrowhead fills" arrow-head-fills head-type fill-icon #(change! :head-type %) false]
                   (when tail-drawer?
                     [:div.arrow-edit-tail-options
                      [format-drawer-options nil "Tail arrowhead shapes" tail-arrowheads tail tail-icon #(change! :tail %) false]])]
           :settings [arrow-editor-settings session edit clearance]
           nil)])]]))

(defn- selection-colour-items [document selection]
  (let [items (into #{} (remove #(artwork/graphic? (get-in document %))) selection)
        atoms (into #{} (keep (fn [[kind id]] (when (= kind :nodes) id))) items)]
    (if (seq atoms) (into items (m/molecular-items document atoms)) items)))

(defn- preview-selection-colour! [{:keys [app-state]} colour]
  (swap! app-state
         (fn [{:keys [history selection] :as state}]
           (let [base (:present history)
                 items (when colour (seq (selection-colour-items base (m/expand-selection base selection))))]
             (if items
               (assoc state :selection-colour-preview
                      {:history history :selection selection :document (m/style-items base items {:color colour})})
               (dissoc state :selection-colour-preview))))))

(defn- previewed-colour-document [{:keys [history selection selection-colour-preview]} document]
  (when (and (identical? history (:history selection-colour-preview))
             (identical? document (:present history))
             (= selection (:selection selection-colour-preview)))
    (:document selection-colour-preview)))

(defn- apply-selection-colour [state selected colour]
  (let [document (editor/document state)
        items (when (= selected (:selection state))
                (seq (selection-colour-items document (m/expand-selection document selected))))]
    (if items
      (-> state (editor/commit (m/style-items document items {:color colour}))
          (assoc :message "Colour applied to selection"))
      state)))

(defn- remember-colour [state colour custom?]
  (cond-> state custom? (assoc :custom-drawing-colour colour)))

(defn toolbox-menu [label class content & [summary-attrs details-attrs]]
  [:details.toolbox-menu (merge {:class class
                                 :on-key-down (fn [event]
                                                (when (= "Escape" (.-key event))
                                                  (.preventDefault event)
                                                  (.stopPropagation event)
                                                  (command-menu/close! (.-currentTarget event))))}
                                details-attrs)
   [:summary summary-attrs label] content])

(defn dismiss-menus! [editor target & [pointer-down?]]
  (doseq [menu (array-seq (.querySelectorAll editor "details.toolbox-menu[open]"))]
    (when-not (and target
                   (or (.contains menu target)
                       (and pointer-down? (.matches menu ".selection-arrange-menu")
                            (.contains (.closest menu ".selection-toolbar") target)
                            (.closest target "button, summary"))))
      (set! (.-open menu) false))))

(defn menu-action [{:keys [svg-element]} label run & [{:keys [disabled title dialog? pressed aria-label shortcut drag-start drag-end note]}]]
  [:button {:type "button" :disabled (boolean disabled) :title title :aria-label aria-label :aria-pressed pressed
            :aria-description note
            :draggable (when drag-start true) :on-drag-start drag-start :on-drag-end drag-end
            :on-click (fn [event]
                        (command-menu/close! (.closest (.-currentTarget event) "details.toolbox-menu"))
                        (run)
                        (when-not dialog? (events/focus-canvas! @svg-element)))}
   label (when note [:span.file-transfer-effect {:aria-hidden true} note])
   (when shortcut [:kbd.toolbox-narrowcut {:aria-hidden true} shortcut])])

(defn menu-choice [label value choices change!]
  [:label.toolbox-choice [:span label]
   [:select {:aria-label label :value (str value) :on-change #(change! (.-value (.-target %)))}
    (for [[id label] choices]
      ^{:key (str id)} [:option {:value (str id)} label])]])

(defn colour-chip [colour class]
  [:span.colour-chip {:aria-hidden true :class class :style {:background-color colour}}])

(defn- floating-edit-form [label finish! & [open-drawer!]]
  {:role "dialog" :aria-label label :no-validate true
   :on-submit #(do (.preventDefault %) (finish! true))
   :on-mouse-down focus-pressed-button!
   :on-key-down (fn [event]
                  (.stopPropagation event)
                  (case (.-key event)
                    "Enter" (do (.preventDefault event) (finish! true))
                    "Escape" (do (.preventDefault event) (finish! false))
                    (or (when open-drawer! (inline-drawer-navigation! event open-drawer!))
                        (inline-toolbar-navigation! event))))})

(defn- sample-ring-fill! [app-state source colour active?]
  (let [path [:structure-preview :ring-fill-edit]
        sample {:source source :colour colour}]
    (swap! app-state
           (fn [state]
             (if-let [edit (get-in state path)]
               (cond
                 active? (assoc-in state (conj path :sample) sample)
                 (= sample (:sample edit)) (update-in state path dissoc :sample)
                 :else state)
               state)))))

(defn- ring-fill-editor [{:keys [app-state] :as session}
                         {:keys [base preview error] {:keys [face colour hex custom?]} :ring-fill-edit}]
  (let [state @app-state
        [canvas-width canvas-height] (:size state)
        swatches (mapv second ring-fills/palette)
        compact? (or (< canvas-width 310) (and (< canvas-width 400) (< canvas-height 132)))
        columns (min (cond (>= canvas-height 92) 4 (>= canvas-height 66) 5 :else 10)
                     (max 1 (js/Math.floor (/ (- canvas-width 14) 26))))
        custom-fields? (and compact? custom?)
        back-label (if custom-fields? "Back to swatches" "Custom colour")
        palette-height (if compact? (+ 2 (* 26 (js/Math.ceil (/ (+ (count swatches) 4) columns)))) 38)
        tools-width (if compact? (+ 2 (* 26 columns)) 298)
        custom-colour? (and colour (not (some #{colour} swatches)))
        finish! (partial finish-structure-preview! session)
        change! #(swap! app-state editor/preview-ring-fill %)
        sample! (partial sample-ring-fill! app-state)
        tools-height (cond custom-fields? (if error 88 64)
                           custom? (if error 97 77)
                           :else palette-height)
        minimum-height (if custom-fields? 64 palette-height)
        style (artwork-formatting-style state base (map #(vector :nodes %) face)
                                        tools-width tools-height minimum-height)]
    [:form.inline-text-editor (floating-edit-form "Edit ring fill" finish!)
     [:div.inline-text-tools.ring-fill-edit-tools
      {:class (when compact? "compact-ring-fill-editor")
       :style style :on-click #(focus-inline-button! app-state :structure-preview %)}
      [:div.caption-controls.floating-formatting-toolbar.ring-fill-edit-toolbar
       {:role "toolbar" :aria-label "Ring fill"
        :style (when compact? {:grid-template-columns (str "repeat(" columns ", 24px)")})}
       (for [swatch (when-not custom-fields? (conj swatches nil))
             :let [label (or swatch "Clear fill")]]
         ^{:key label}
         [:button {:type "button" :aria-label label :title label :aria-pressed (= colour swatch)
                   :auto-focus (= colour swatch)
                   :on-pointer-enter #(sample! :pointer swatch true)
                   :on-pointer-leave #(sample! :pointer swatch false)
                   :on-focus #(sample! :focus swatch true)
                   :on-blur #(sample! :focus swatch false)
                   :on-click #(change! swatch)
                   :on-key-down (fn [event]
                                  (when (= "Enter" (.-key event))
                                    (.preventDefault event)
                                    (.stopPropagation event)
                                    (when-not (.-repeat event)
                                      (change! swatch)
                                      (finish! true))))}
          [colour-chip swatch (when-not swatch "clear-colour")]])
       [:button {:type "button" :aria-label back-label :title back-label :aria-expanded (boolean custom?)
                 :auto-focus (boolean custom-colour?)
                 :on-click #(swap! app-state
                                   (fn [state]
                                     (cond-> (update-in state [:structure-preview :ring-fill-edit :custom?] not)
                                       (and custom? error) (editor/preview-ring-fill colour))))}
        (cond custom-fields? (tool-icons/icon :previous)
              custom-colour? [colour-chip colour nil]
              :else (tool-icons/icon :more))]
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter" :disabled (or (nil? preview) (boolean error))}
        (tool-icons/icon :apply)]]
      (when custom?
        [:div.custom-colour.ring-fill-custom
         [:input {:type "color" :aria-label "Colour picker" :title "Choose a custom colour"
                  :value (or colour (first swatches)) :on-input #(change! (.. % -currentTarget -value))}]
         [:input {:type "text" :aria-label "Hex colour" :placeholder "#RRGGBB" :value (or hex "")
                  :auto-capitalize "none" :auto-complete "off" :spell-check false :aria-invalid (boolean error)
                  :on-change #(change! (.. % -currentTarget -value))}]
         (when error [:small.atom-error {:role "alert"} error])])]]))

(defn colour-menu [{:keys [svg-element]}
                   {:keys [label trigger class colours current mixed? recent clear? scope apply! preview! panel-style position!]}]
  (r/with-let [draft (r/atom nil)
               shown (volatile! nil)]
    (let [value (or @draft (when-not mixed? (or (when (ring-fills/colour? current) current) recent (first colours))) "")
          hex (ring-fills/hex-colour value)
          swatches (distinct (cond-> (vec colours)
                               (ring-fills/colour? current) (conj current)
                               recent (conj recent)
                               clear? (conj nil)))
          show! (fn [colour]
                  (when (and preview! (not= @shown colour))
                    (vreset! shown colour)
                    (preview! colour)))
          hover! (fn [event colour]
                   (let [panel (.closest (.-currentTarget event) ".colour-popover")]
                     ;; Scrolling can move a different swatch under the pointer while typing.
                     (when-not (.querySelector panel ".custom-colour input:focus")
                       (show! colour))))
          restore! (fn [_] (show! (some-> @draft ring-fills/hex-colour)))
          leave! (fn [event]
                   (let [panel (.closest (.-currentTarget event) ".colour-popover")
                         focused (.querySelector panel ".colour-swatch:focus")]
                     (if focused
                       (show! (.getAttribute focused "data-colour"))
                       (restore! event))))
          clear! (fn []
                   (reset! draft nil)
                   (show! nil))
          change! (fn [value]
                    (reset! draft value)
                    (show! (ring-fills/hex-colour value)))
          choose! (fn [event colour custom?]
                    (clear!)
                    (command-menu/close! (.closest (.-currentTarget event) "details"))
                    (apply! colour custom?)
                    (events/focus-canvas! @svg-element))
          submit! (fn [event]
                    (.preventDefault event)
                    (when-let [colour (ring-fills/hex-colour (or @draft value))]
                      (choose! event colour true)))]
      [toolbox-menu trigger class
       [:div.toolbox-popover.colour-popover {:role "group" :aria-label label :style panel-style
                                             :on-key-down #(when-not (= "Escape" (.-key %)) (.stopPropagation %))}
        (when scope [:div.colour-scope scope])
        [:div.colour-swatches
         (for [colour swatches]
           ^{:key (or colour "clear")}
           [:button.colour-swatch {:type "button" :aria-label (or colour "Clear fill") :data-colour colour
                                   :aria-pressed (= colour current) :title (or colour "Clear fill")
                                   :on-pointer-move (when preview! #(hover! % colour))
                                   :on-pointer-leave (when preview! leave!)
                                   :on-focus (when preview! #(show! colour))
                                   :on-blur (when preview! restore!)
                                   :on-click #(choose! % colour false)}
            [colour-chip colour (when-not colour "clear-colour")]])]
        [:form.custom-colour {:on-submit submit!}
         [:input {:type "color" :aria-label "Custom colour" :title "Choose a custom colour"
                  :value (or hex (first colours))
                  :on-input #(change! (.-value (.-currentTarget %)))}]
         [:input {:type "text" :aria-label "Hex colour" :placeholder "#RRGGBB" :spell-check false
                  :auto-capitalize "none" :auto-complete "off" :value value
                  :on-change #(change! (.-value (.-currentTarget %)))
                  :on-key-down #(when (= "Enter" (.-key %)) (submit! %))}]
         [:button {:type "submit" :aria-label "Apply" :title "Apply custom colour · Enter" :disabled (nil? hex)}
          (tool-icons/icon :apply)]]]
       {:aria-label label :aria-description (when mixed? "Mixed colours")
        :title (if mixed? (str label " · Mixed colours") label)
        :on-click (when position!
                    (fn [event]
                      (.preventDefault event)
                      (let [menu (.-parentElement (.-currentTarget event))]
                        (set! (.-open menu) (not (.-open menu)))
                        (when (.-open menu) (position! menu)))))
        :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)) position!)}
       {:ref (when position! #(command-menu/position-after-layout! position! %))
        :on-key-down-capture #(when (= "Escape" (.-key %)) (clear!))
        :on-toggle (fn [event]
                     (let [menu (.-currentTarget event)]
                       (if (.-open menu)
                         (when position! (position! menu))
                         (clear!))))}])
    (finally (when preview! (preview! nil)))))

(defn- artwork-colours [document]
  (cons (str/upper-case (:color (drawing/style document {}))) (map second m/drawing-colours)))

(defn- drawing-colour-menu [{:keys [app-state] :as session} state document]
  (let [ink (str/upper-case (editor/drawing-colour state))]
    [colour-menu session {:label "Drawing colour" :class "drawing-colour-menu" :scope "New artwork"
                          :trigger (colour-chip ink nil) :colours (artwork-colours document) :current ink
                          :recent (:custom-drawing-colour state)
                          :apply! (fn [colour custom?]
                                    (swap! app-state #(-> % (editor/set-drawing-colour colour)
                                                          (remember-colour colour custom?))))}]))

(defn- side-of-face [canvas-width width face-centre]
  (when face-centre
    (let [[left _ right] face-centre
          left-room (- left 12)
          right-room (- canvas-width right 12)]
      (when (<= width (max left-room right-room))
        (if (> left-room right-room) 6 (- canvas-width width 6))))))

(defn- selection-popover-style [[canvas-width canvas-height :as size] [left top right bottom :as toolbar]
                                artwork ink selection protected-point width preferred-height dock?
                                & [minimum-width anchor {:keys [minimum-height leave-trigger?]}]]
  (let [width (max 0 (min width (- canvas-width 12)))
        height (max 0 (min preferred-height (- canvas-height 12)))
        room-below (- canvas-height bottom 11)
        room-above (- top 11)
        below? (or (>= room-below height) (>= room-below room-above))
        anchor-centre (when anchor (v/box-center anchor))
        left-edge (max 6 (min (if anchor-centre (- (first anchor-centre) (/ width 2)) left)
                              (- canvas-width width 6)))
        preferred-top (if below? (+ bottom 5) (- top height 5))
        preferred {:left left-edge :top (max 6 (min preferred-top (- canvas-height height 6))) :max-height height}
        ;; A short action menu can fit where a longer list would show only one command.
        readable-height (or minimum-height (if (<= preferred-height 80) 46 72))
        obstacle (if leave-trigger? anchor toolbar)
        compact-gap 4
        locate (fn [boxes minimum-height & [compact-widths]]
                 (let [boxes (cond-> boxes (and protected-point (not leave-trigger?)) (conj protected-point))
                       position (clear-inline-controls size preferred [width height] obstacle boxes
                                                       (cond-> {:minimum-height minimum-height :top-positioned? true}
                                                         anchor-centre (assoc :proximity-point anchor-centre
                                                                             :maximum-separation (if (< canvas-height 132) 86 54)
                                                                             :nearby-gaps 8)
                                                         leave-trigger? (assoc :gap 2)
                                                         compact-widths
                                                         (assoc :compact-widths compact-widths :gap compact-gap)))]
                   (when (:max-width position) position)))
        compact-widths (when (and minimum-width (< canvas-height 132))
                         (filter #(<= minimum-width % width)
                                 [(- left (* 2 compact-gap)) (- canvas-width right (* 2 compact-gap))]))
        clear (locate @artwork readable-height)
        position (if (and clear (>= (:max-height clear) height))
                   clear
                   (or (locate @ink readable-height) clear
                       ;; Keep the selected item and the menu trigger visible when space is tight.
                       (locate @selection readable-height)
                       (locate [] readable-height)
                       (when-not minimum-height (locate [] 46))
                       ;; Let labels wrap in a short pane before covering the
                       ;; toolbar that opens and dismisses the menu.
                       (when compact-widths
                         (let [minimum (or minimum-height 38)]
                           (or (locate @ink minimum compact-widths)
                               (locate @selection minimum compact-widths)
                               (locate [] minimum compact-widths))))
                       (when-let [left (when-not (or minimum-height anchor)
                                         (side-of-face canvas-width width protected-point))]
                         (assoc preferred :left left))))]
    (when (or position (not (or minimum-height anchor)))
      (merge {:width (:max-width position width)
              :left (- (if position (:left position) left-edge) left) :right "auto"}
             (if position
               {:top (- (:top position) top) :max-height (min height (:max-height position))}
               (cond
                 (or dock? (< (max room-above room-below) 85))
                 {:top (- 6 top) :max-height height}
                 below? {:max-height (min height room-below)}
                 :else {:top "auto" :bottom "calc(100% + 5px)" :max-height (min height room-above)}))))))

(defonce ^:private selection-popover-cache (js/WeakMap.))

(defn- selection-popover-styles [{:keys [size view]} document toolbar bounds obstacles grips face-centre]
  ;; Hover changes neither the placement nor the artwork the menus need to clear.
  (let [layout [size view toolbar bounds grips face-centre]
        [previous styles] (.get selection-popover-cache document)]
    (if (= layout previous)
      styles
      (let [screen (partial screen-ink-box view)
            artwork (delay (mapv screen obstacles))
            ink (delay (let [fills (map (comp v/points-box :points) (ring-fills/layers document))]
                         (mapv screen (concat (formatting-ink document) fills grips))))
            selection (delay (mapv screen (conj grips bounds)))
            selected-centre (when bounds (let [[x y] (v/box-center bounds)] [x y x y]))
            styles (memoize
                    (fn [width height dock? & [minimum-width measured-toolbar anchor rules]]
                      (selection-popover-style size (or measured-toolbar toolbar) artwork ink selection
                                               (some-> (or face-centre (when anchor selected-centre)) screen)
                                               width height dock? minimum-width anchor rules)))]
        (.set selection-popover-cache document [layout styles])
        styles))))

(defn- position-selection-popup! [layout width height compact? minimum-width menu & [minimum-height]]
  (let [bar (.closest menu ".selection-toolbar")
        ;; Opening a sibling drawer changes the toolbar box before placement.
        _ (when-let [options (.querySelector bar ".selection-arrange-menu[open]")]
            (set! (.-open options) false))
        pane (.getBoundingClientRect (.closest bar ".canvas-wrap"))
        screen-box (fn [element]
                     (let [box (.getBoundingClientRect element)]
                       [(- (.-left box) (.-left pane)) (- (.-top box) (.-top pane))
                        (- (.-right box) (.-left pane)) (- (.-bottom box) (.-top pane))]))
        toolbar (screen-box bar)
        anchor (screen-box (.-firstElementChild menu))
        style (.-style (.-lastElementChild menu))
        fit (when minimum-height {:minimum-height minimum-height})
        beside-trigger (min width (- (max (first anchor) (- (.-width pane) (nth anchor 2))) 4))
        placement (or (when fit
                        (or (layout width height compact? minimum-width toolbar anchor fit)
                            (layout width height compact? minimum-width toolbar nil fit)
                            ;; When the whole bar cannot be spared, keep its toggle accessible.
                            (layout beside-trigger height compact? minimum-width toolbar anchor (assoc fit :leave-trigger? true))))
                      (layout width height compact? minimum-width toolbar anchor)
                      (layout width height compact? minimum-width toolbar))]
    (doseq [key [:left :right :top :bottom :width :max-height]]
      (if-let [value (placement key)]
        (.setProperty style (name key) (if (number? value) (str value "px") value))
        (.removeProperty style (name key))))))

(defn- selection-colour-menu [{:keys [app-state] :as session} state document items partial? layout compact?]
  (r/with-let [cache (volatile! nil)]
    (let [[prior previous colours] @cache
          colours (if (and (identical? prior document) (= previous items))
                    colours
                    (let [colours (drawing/selection-ink-colours document items)]
                      (vreset! cache [document items colours])
                      colours))
          selected (:selection state)
          palette (artwork-colours document)
          current (when (= 1 (count colours)) (first colours))
          mixed? (> (count colours) 1)
          chip (colour-chip (or current (first palette)) (when mixed? "mixed-colour"))
          compact? (or compact? (< (first (:size state)) 400))
          width (if compact? 112 224)
          height (if (and compact? partial?) 154 137)
          minimum (cond (not compact?) 90 partial? 82 :else 70)]
      [colour-menu session {:label "Selection colour"
                            :class (cond-> "selection-colour-menu"
                                     partial? (str " ink-colour-menu")
                                     compact? (str " compact-colour-menu"))
                            :scope (if partial? "Drawing ink" "Selected artwork")
                            :trigger [:<> chip [:span.selection-action-label "Colour"]]
                            :colours palette :current current :mixed? mixed?
                            :panel-style (layout width height compact?)
                            :position! #(position-selection-popup! layout width height compact? nil % minimum)
                            :preview! #(preview-selection-colour! session %)
                            :recent (:custom-drawing-colour state)
                            :apply! (fn [colour custom?]
                                      (swap! app-state #(-> % (apply-selection-colour selected colour)
                                                            (remember-colour colour custom?))))}])))

(defn ring-fill-tool [{:keys [app-state] :as session} state]
  (let [current (editor/ring-fill-colour state)
        chip (colour-chip current (when-not current "clear-colour"))]
    [:div.toolbox-split.ring-fill-tool
     [toolbar-button session chip nil (= :ring-fill (:tool state))
      #(editor/arm-ring-fill % (editor/ring-fill-colour %))
      {:description "Ring fill" :options? true :title "Ring fill · Alt-click a filled ring to pick its colour"}]
     [colour-menu session {:label "Ring fill colours" :class "tool-variants ring-fill-menu" :trigger ""
                           :colours (map second ring-fills/palette) :current current :recent (:custom-fill-colour state)
                           :clear? true
                           :apply! (fn [colour custom?]
                                     (swap! app-state (fn [state]
                                                        (cond-> (editor/arm-ring-fill state colour)
                                                          custom? (assoc :custom-fill-colour colour)))))}]]))

(defn- choose-drawing-files! [event import?]
  (let [input (some-> (.closest (.-currentTarget event) "details") (.querySelector "input[type=file]"))]
    (set! (.-multiple input) import?)
    (.click input)))

(defn- inline-file-actions? [actions]
  (not= "absolute" (.-position (js/getComputedStyle actions))))

(defn- open-file-submenu! [menu]
  (let [panel (.-parentElement menu)
        actions (.-lastElementChild menu)]
    (doseq [branch (array-seq (.querySelectorAll panel ".file-submenu[open]"))
            :when (not= branch menu)]
      (set! (.-open branch) false))
    (set! (.-open menu) true)
    (when (inline-file-actions? actions)
      (let [bounds (.getBoundingClientRect panel)
            first-row (.getBoundingClientRect (.-firstElementChild actions))]
        (when (> (.-bottom first-row) (.-bottom bounds))
          (set! (.-scrollTop panel) (+ (.-scrollTop panel)
                                     (- (.-top (.getBoundingClientRect menu)) (.-top bounds) (.-clientTop panel)))))))))

(defn- clear-file-hover! [hover]
  (when-let [timer (:timer @hover)] (js/clearTimeout timer))
  (vreset! hover nil))

(defn- aiming-at-file-actions? [panel previous [x y]]
  (when-let [[px py] previous]
    (when (> x px)
      (when-let [actions (.querySelector panel ".file-submenu[open] .file-submenu-actions")]
        (let [bounds (.getBoundingClientRect actions)
              edge (.-left bounds)
              panel-edge (.-right (.getBoundingClientRect panel))
              slope (/ (- y py) (- x px))
              near-y (+ y (* (- edge x) slope))
              far-y (+ y (* (- (.-right bounds) x) slope))]
          (and (>= edge (- panel-edge 2)) (< x edge)
               (<= (min near-y far-y) (+ (.-bottom bounds) 6))
               (>= (max near-y far-y) (- (.-top bounds) 6))))))))

(defn- hover-file-submenu! [hover event]
  (when (= "mouse" (.-pointerType event))
    (let [previous (:point @hover)
          point [(.-clientX event) (.-clientY event)]
          panel (.-currentTarget event)
          summary (.closest (.-target event) ".file-submenu > summary")
          branch (some-> summary .-parentElement)]
      (clear-file-hover! hover)
      (vreset! hover {:point point})
      (when (and branch (not (.-open branch)))
        (if (or (aiming-at-file-actions? panel previous point)
                (and (< (.-clientHeight panel) (.-scrollHeight panel))
                     (inline-file-actions? (.-lastElementChild branch))))
          ;; Let the pointer pass sibling rows without shifting a scrolled
          ;; inline menu or closing a side panel en route to its actions.
          (vswap! hover assoc :timer
                  (js/setTimeout #(when (and (.matches summary ":hover")
                                             (.closest branch "details.file-menu[open]"))
                                    (open-file-submenu! branch))
                                 240))
          (open-file-submenu! branch))))))

(defn- navigate-file-menu! [selector ^js event]
  (let [key (.-key event)]
    (when (command-menu/navigation-keys key)
      (.preventDefault event)
      (.stopPropagation event)
      (let [items (vec (array-seq (.querySelectorAll (.-currentTarget event) selector)))]
        (command-menu/move-focus! items (.-target event) key)))))

(defn- file-submenu [label content]
  [:details.file-submenu
   {:on-key-down (fn [event]
                   (let [menu (.-currentTarget event)
                         key (.-key event)]
                     (when (and (.-open menu) (#{"Escape" "ArrowLeft"} key))
                       (.preventDefault event)
                       (.stopPropagation event)
                       (command-menu/close! menu))))}
   [:summary {:aria-label label
              :on-click (fn [event]
                          (.preventDefault event)
                          (open-file-submenu! (.-parentElement (.-currentTarget event))))
              :on-key-down (fn [event]
                             (when (#{"ArrowRight" "Enter" " "} (.-key event))
                               (.preventDefault event)
                               (.stopPropagation event)
                               (let [menu (.-parentElement (.-currentTarget event))]
                                 (open-file-submenu! menu)
                                 (some-> (.querySelector menu ".file-submenu-actions :is(button, input):not(:disabled)") .focus))))}
    label]
   [:div.file-submenu-actions
    {:on-key-down #(navigate-file-menu! "button:not(:disabled), input:not(:disabled)" %)}
    content]])

(defn- copy-submenu [session selection? artwork-note]
  [file-submenu (if selection? "Copy selection" "Copy")
   (for [[format label] [[:svg "Vector artwork"] [:picture "Picture"] [:cdxml "ChemDraw"] [:drawio "draw.io"] [:smiles "SMILES"]]]
     ^{:key format}
     [menu-action session label #(copy! session format selection?)
      {:note (when (= format :cdxml) artwork-note)}])])

(defn- svg-drag-action [{:keys [app-state] :as session} selection? action save]
  (r/with-let [prepared (volatile! nil)]
    (let [matches? (fn [{:keys [base selected]}]
                     (let [state @app-state]
                       (and (identical? base (editor/document state))
                            (= selected (when selection? (:selection state))))))
          start! (fn [event]
                   (let [state @app-state
                         base (editor/document state)
                         selected (when selection? (:selection state))
                         scoped (when-not (and selection? (empty? selected))
                                  (if selection? (m/copy-document base selected) base))
                         prepare #(svg/prepare-drawing % (drawing/export-frame %))]
                     (try
                       (if-let [data (and scoped (.-dataTransfer event))]
                         (let [cached (when (and @prepared (matches? @prepared)) @prepared)
                               result (or (:result cached)
                                          (if (analysis/pending? scoped)
                                            (.then (analysis/await-pending scoped) prepare)
                                            (prepare scoped)))]
                           (if (map? result)
                             (do (transfer/drag-svg! data (:source result))
                                 (when-let [warning (first (:warnings result))] (message! session warning)))
                             (do (.preventDefault event)
                                 (when-not cached
                                   (let [request {:base base :selected selected :result result}]
                                     (vreset! prepared request)
                                     (message! session "Preparing SVG for dragging…")
                                     (.then result
                                            #(when (identical? request @prepared)
                                               (vreset! prepared (assoc request :result %))
                                               (when (matches? request) (message! session "SVG ready. Drag it again.")))
                                            #(when (identical? request @prepared)
                                               (vreset! prepared nil)
                                               (when (matches? request)
                                                 (transfer-failed! session base "SVG drag failed: " %)))))))))
                         (.preventDefault event))
                       (catch :default error
                         (.preventDefault event)
                         (transfer-failed! session base "SVG drag failed: " error)))))]
      [menu-action session "SVG" save
       {:aria-label action :title "Click to save SVG · Drag to a browser editor"
        :drag-start start!
        :drag-end (fn [event]
                    (when-let [menu (.closest (.-currentTarget event) "details.file-menu")]
                      (set! (.-open menu) false)))}])
    (finally (vreset! prepared nil))))

(defn- save-submenu [{:keys [app-state] :as session} selection? artwork-note]
  (let [chemdraw-stereobonds? (:chemdraw-stereobonds? @app-state)
        save (fn [format]
               (if (= :pdf format) (print! session selection?)
                   (save! session format selection? chemdraw-stereobonds?)))]
    [file-submenu (if selection? "Save selection" "Save")
     (for [[format label] save-formats
           :let [action (case format
                          :native (if selection? "Save selection as editable drawing" "Save editable drawing")
                          :pdf (if selection? "Print selection / PDF" "Print / PDF")
                          (str (if selection? "Save selection as " "Save ") label))]]
       ^{:key format}
       (if (= format :svg)
         [svg-drag-action session selection? action #(save :svg)]
         [menu-action session label #(save format)
          {:aria-label action :note (when (#{:cdx :cdxml} format) artwork-note)
           :title (when (and (= :native format) (not selection?)) "Save editable drawing (⌘/Ctrl-S)")}]))]))

(defn- file-transfer-actions [session state document open?]
  (let [selection (not-empty (:selection state))
        artwork-note (when (and open? (seq (drawing/embedded-artwork-items document)))
                       "Artwork as frames")
        selected-note (when (and artwork-note selection
                                 (seq (drawing/embedded-artwork-items (m/copy-document document selection))))
                        artwork-note)]
    [:<>
     [copy-submenu session false artwork-note]
     (when selection
       [:<>
        [copy-submenu session true selected-note]
        [menu-action session "Cut selection" #(cut! session)
         {:disabled (not (editor/cut-ready? state)) :title "⌘/Ctrl-X"}]])
     [save-submenu session false artwork-note]
     (when selection [save-submenu session true selected-note])]))

(defn- chemdraw-save-options [{:keys [app-state]} state document]
  (let [stereo? (some :tetrahedral-order (vals (:nodes document)))
        circles? (some (complement :hidden?) (mapcat :systems (m/current-aromatic document)))]
    (when (or stereo? circles?)
      [file-submenu "ChemDraw save options"
       [:<>
        (when stereo?
          [:label.toolbox-check {:title "Draw stored stereochemistry as wedges or hashes when saving CDX or CDXML"}
           [:input {:type "checkbox" :checked (boolean (:chemdraw-stereobonds? state))
                    :on-change #(swap! app-state assoc :chemdraw-stereobonds? (.. % -target -checked))}]
           "Add stereobonds for ChemDraw"])
        (when circles?
          [:label.toolbox-check {:title "Save CDX and CDXML with grouped aromatic circle artwork"}
           [:input {:type "checkbox" :checked (boolean (:chemdraw-circles? state))
                    :on-change #(swap! app-state assoc :chemdraw-circles? (.. % -target -checked))}]
           "Keep circles in ChemDraw saves"])]])))

(defn file-menu [{:keys [app-state svg-element] :as session} state document]
  (r/with-let [hover (volatile! nil)
               open? (r/atom false)]
    [toolbox-menu [tool-icons/icon :file] "file-menu"
     [:div.toolbox-popover.file-popover
      {:on-pointer-move #(hover-file-submenu! hover %)
       :on-pointer-leave #(clear-file-hover! hover)
       :on-key-down #(navigate-file-menu! ":scope > button:not(:disabled), :scope > .file-submenu > summary" %)}
      (when (transfer-details state)
        [menu-action session "Transfer details…"
         #(swap! app-state assoc-in (conj (transfer-details-path state) :open?) true) {:dialog? true}])
      [menu-action session "New drawing" #(new-drawing! session)]
      [:button {:type "button" :title "Replace the current drawing" :aria-description "Replace the current drawing"
                :on-click #(choose-drawing-files! % false)} "Open drawing…"]
      [:button {:type "button" :title "Add files to the current drawing" :aria-description "Add files to the current drawing"
                :on-click #(choose-drawing-files! % true)} "Import into drawing…"]
      [menu-action session "Insert structure…" #(begin-structure-input! session)
       {:title "⌘/Ctrl-K" :dialog? true}]
      [menu-action session "Paste and place…" #(paste-and-place! session) {:title "⌘/Ctrl-Shift-V"}]
      [:input {:type "file" :hidden true
               :accept (str ".cdx,.cdxml,.molsketch,.edn,.svg,.pdf,.drawio,.ket,.mol,.sdf,.rxn,.smi,.smiles," raster-artwork/accept)
               :on-change (fn [event]
                            (let [input (.-target event)
                                  files (vec (array-seq (.-files input)))
                                  import? (.-multiple input)]
                              (set! (.-value input) "")
                              (set! (.-multiple input) false)
                              (when (seq files)
                                (command-menu/close! (.closest input "details"))
                                (if import?
                                  (do (events/focus-canvas! @svg-element)
                                      (receive-import! session (transfer/read-files files (:style (current session)))
                                                       {:pos (insert-position session true) :preview? true}
                                                       "Could not import: "))
                                  (load-file! session (first files))))))}]
      [:div.toolbox-rule]
      [file-transfer-actions session state document @open?]
      [chemdraw-save-options session state document]]
     {:aria-label "File" :title "File"
      :data-transfer-notice (when (transfer-details state) true)
      :aria-description (when (transfer-details state) "Transfer details available")
      :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}
     {:on-pointer-down-capture #(clear-file-hover! hover)
      :on-key-down-capture #(clear-file-hover! hover)
      :on-toggle (fn [event]
                   (let [menu (.-currentTarget event)]
                     (when (= menu (.-target event))
                       (reset! open? (.-open menu)))
                     (when-not (.-open menu)
                       (clear-file-hover! hover)
                       (doseq [branch (array-seq (.querySelectorAll menu ".file-submenu[open]"))]
                         (set! (.-open branch) false)))))}]
    (finally (clear-file-hover! hover))))

(def ^:private selection-options
  [["Edit"
    [["Duplicate" :duplicate nil "⌘/Ctrl-D"] ["Delete selection" :delete nil "Delete"]]]
   ["Transform"
    [["Flip branch" :flip-branch nil] ["Transform…" :transform nil "Shift-D"]
     ["Flip horizontally" :reflect :x "X"] ["Flip vertically" :reflect :y "Y"]]]
   ["Align & space"
    [["Align to artwork…" :align-to nil]
     ["Align left" :align :left] ["Align top" :align :top]
     ["Align centres" :align :center] ["Align middles" :align :middle]
     ["Align right" :align :right] ["Align bottom" :align :bottom]
     ["Space horizontally" :distribute :x] ["Space vertically" :distribute :y]]]
   ["Grouping"
    [["Group" :group nil "⌘/Ctrl-G"] ["Ungroup" :ungroup nil "⌘/Ctrl-Shift-G"]]]
   ["Layer order" [["Bring to front" :layer :front] ["Send to back" :layer :back]]]])

(defn- molecule-commands [{:keys [app-state] :as session} document selection atoms]
  (let [record-atom (sdf-data/selected-record-atom document atoms)]
    (cond-> [["Molecular properties…" #(show-molecular-properties! session selection)
              "Complete molecules touched by the selection"]]
      record-atom (conj ["SDF data…" #(swap! app-state editor/begin-sdf-edit [:nodes record-atom])]))))

(defn- typography-options [{:keys [app-state]} types]
  (let [scope (keep (fn [[kind singular plural]]
                     (when-let [n (types kind)] (str n " " (if (= 1 n) singular plural))))
                   [[:nodes "atom label" "atom labels"] [:objects "caption" "captions"]])]
    [["Sample size from drawing…" #(swap! app-state editor/begin-text-size-match)
      (str "Copy the point size of a reference to " (str/join " and " scope))]]))

(defn- selection-menu-actions [{:keys [svg-element]} options]
  (for [[name apply! shortcut glyph] options]
    ^{:key name}
    [:button {:type "button" :role "menuitem" :aria-label name :tab-index -1
              :title (if shortcut (str name " · " shortcut) name)
              :on-click (fn [event]
                          (command-menu/close! (.closest (.-currentTarget event) "details"))
                          (apply!)
                          (events/focus-canvas! @svg-element))}
     (if glyph (tool-icons/icon glyph) name)]))

(defn- sync-selection-scroll! [^js panel]
  (let [viewport (.-clientHeight panel)
        hidden-scrollbar? (= (.-clientWidth panel) (.-offsetWidth panel))]
    (when (.toggleAttribute panel "data-scroll-indicator"
                           (and hidden-scrollbar? (> (.-scrollHeight panel) viewport)))
      (let [content (.-scrollHeight panel)
            thumb (max 10 (* viewport (/ viewport content)))
            travel (max 0 (- viewport thumb))
            fraction (min 1 (max 0 (/ (.-scrollTop panel) (- content viewport))))
            offset (* travel fraction)
            style (.-style panel)]
        (.setProperty style "--selection-scroll-thumb" (str thumb "px"))
        (.setProperty style "--selection-scroll-offset" (str offset "px"))))))

(defn- expand-selection-toolbar! [^js menu]
  (let [bar (.closest menu ".selection-toolbar")
        _ (when-let [drawer (.querySelector bar ".selection-ring-menu[open]")]
            (set! (.-open drawer) false))
        pane (.getBoundingClientRect (.closest bar ".canvas-wrap"))
        panel (.-lastElementChild menu)
        style (.-style bar)
        inset 6
        width (min (if (.contains (.-classList bar) "compact-selection-toolbar") 200 286)
                   (- (.-width pane) (* 2 inset)))
        limit (if (< (.-height pane) 280) 144 312)
        ceiling (+ (.-top pane) inset)
        floor (- (.-bottom pane) inset)]
    (.removeAttribute bar "data-options-up")
    (.setProperty style "--selection-expanded-width" (str width "px"))
    (.setProperty style "--selection-expanded-shift-x" "0px")
    (.setProperty style "--selection-expanded-shift-y" "0px")
    (.setProperty style "--selection-expanded-room" (str limit "px"))
    (let [box (.getBoundingClientRect bar)
          commands (.getBoundingClientRect panel)
          header (- (.-top commands) (.-top box))
          above (- (.-top box) ceiling)
          below (- floor (.-top box) header 4)
          wanted (.-offsetHeight panel)
          up? (and (< below wanted) (> above below))
          capacity (max 24 (- floor ceiling header 4))
          minimum (min capacity 64)
          room (min capacity (max minimum (min wanted (if up? above below))))
          shift-x (min 0 (- (.-right pane) inset (.-right box)))
          _ (when up? (.setAttribute bar "data-options-up" "true"))
          _ (.setProperty style "--selection-expanded-room" (str room "px"))
          panel-height (.-offsetHeight panel)
          desired-top (- (.-top box) (if up? (+ panel-height 2) 0))
          top (max ceiling (min desired-top (- floor (.-offsetHeight bar))))]
      (.setProperty style "--selection-expanded-shift-x" (str shift-x "px"))
      (.setProperty style "--selection-expanded-shift-y" (str (- top (.-top box)) "px"))
      (sync-selection-scroll! panel))))

(defn- selection-command-section [title controls]
  [:div.selection-command-section {:role "group" :aria-label title}
   [:div.selection-command-heading {:aria-hidden true} title]
   [:div.arrange-command-group controls]])

(defn- grouping-command-label [document selection group-items]
  (let [atoms (m/selection-nodes document selection)
        extends-chemistry? (or (some #(not (atoms %)) (m/selection-nodes document group-items))
                               (let [bonds (m/bonds-in-selection document selection)]
                                 (some (fn [[kind id]] (and (= :bonds kind) (not (bonds id)))) group-items)))
        extends-artwork? (some (fn [[kind :as item]] (and (= :objects kind) (not (selection item)))) group-items)]
    (cond
      (and extends-chemistry? extends-artwork?) "Group with whole molecules and enclosing groups"
      extends-chemistry? "Group with whole molecules"
      extends-artwork? "Group with enclosing groups"
      :else "Group")))

(defn- selection-options-menu [{:keys [app-state svg-element] :as session} document selection
                               {:keys [inspection-atoms text-counts]}]
  (let [expanded (m/expand-selection document selection)
        layout? (arrange/spacing-available? document selection)
        branch (arrange/selected-branch document expanded)
        {:keys [attachment fixed]} branch
        flip? (and attachment (some #(= fixed (:fixed %)) (arrange/branch-reflection-sides document attachment)))
        whole? (arrange/complete-molecule-selection? document inspection-atoms)
        outer-groups (filter #(= :groups (first %)) (groups/roots (:groups document) selection))
        faded? (some #(contains? (:group-opacity document) (second %)) outer-groups)
        group-roots (m/group-members document selection)
        group-members (when (next group-roots) (m/expand-selection document group-roots))
        group-label (when group-members (grouping-command-label document expanded group-members))
        clear-preview! #(swap! app-state dissoc :grouping-preview)
        preview! #(swap! app-state assoc :grouping-preview {:base document :selection selection :items group-members})
        eligible? (fn [[_ operation]]
                    (case operation
                      :align-to (arrange/alignment-reference-available? document selection)
                      (:align :distribute) layout?
                      :group group-members
                      :ungroup (seq outer-groups)
                      :reflect whole?
                      :flip-branch flip?
                      :layer (m/artwork-layer-items document selection)
                      true))]
    [command-menu/menu
     {:class "toolbox-menu selection-arrange-menu"
      :label "Selection options"
      :trigger [:<> (tool-icons/icon :more) [:span.selection-action-label "Options"]]
      :nested? true
      :position! expand-selection-toolbar!
      :focus-scope ".selection-toolbar"
      :on-close! clear-preview!
      :panel {:class "arrange-commands" :on-mouse-down focus-pressed-button!
              :on-scroll #(sync-selection-scroll! (.-currentTarget %))}}
     (for [[title options] selection-options]
       (when-let [available (seq (filter eligible? options))]
         ^{:key title}
         [selection-command-section title
           (for [[label operation argument shortcut] available
                 :let [label (cond
                               (= :group operation) group-label
                               (and (= :ungroup operation) faded?) "Ungroup and remove fade"
                               :else label)
                       text (if (= :delete operation) "Delete" label)
                       preview? (and (= :group operation) (not= "Group" label))]]
             ^{:key label}
             [:button {:type "button" :role "menuitem" :tab-index -1
                       :aria-label (when (not= text label) label)
                       :class (when (= :align-to operation) "reference-alignment-command")
                       :title (if (= :layer operation)
                                (if (= :front argument)
                                  "Place the selected artwork above chemistry and other artwork"
                                  "Place the selected artwork behind chemistry and other artwork")
                                (when shortcut (str label " · " shortcut)))
                       :on-pointer-enter (when preview? preview!)
                       :on-focus (when preview? preview!)
                       :on-pointer-leave (when preview? clear-preview!)
                       :on-blur (when preview? clear-preview!)
                       :on-click (fn [event]
                                   (clear-preview!)
                                   (command-menu/close! (.closest (.-currentTarget event) "details"))
                                   (case operation
                                     :delete (swap! app-state editor/delete-items selection)
                                     :flip-branch (begin-branch-preview! session attachment :reflect fixed)
                                     (arrange! session operation argument))
                                   (when-not (:transform-edit @app-state) (events/focus-canvas! @svg-element)))}
              text])]))
     (when (seq text-counts)
       [selection-command-section "Text size" (selection-menu-actions session (typography-options session text-counts))])
     [selection-command-section "View"
      (selection-menu-actions session [["Fit selection" #(fit! session true) "Shift-F"]])]
     (when inspection-atoms
       [selection-command-section "Molecule data"
        (selection-menu-actions session (molecule-commands session document expanded inspection-atoms))])]))

(defn- open-tools-menu! [event]
  (when (= "ArrowDown" (.-key event))
    (.preventDefault event)
    (let [menu (.-parentElement (.-currentTarget event))]
      (set! (.-open menu) true)
      (some-> (.querySelector menu ".toolbox-popover :is(summary:not([aria-disabled='true']), button:not(:disabled))")
              .focus))))

(def brush-options
  [["Single" {:order 1 :display :solid} "1"]
   ["Double" {:order 2 :display :solid} "2"]
   ["Triple" {:order 3 :display :solid} "3"]
   ["Bold" {:order 1 :display :bold} nil]
   ["Wedge" {:order 1 :display :wedge} "W"]
   ["Hashed wedge" {:order 1 :display :hash} "H"]
   ["Reverse wedge" {:order 1 :display :wedge-end} "Shift+W"]
   ["Reverse hashed wedge" {:order 1 :display :hash-end} "Shift+H"]
   ["Hollow wedge" {:order 1 :display :hollow} nil]
   ["Coordinate bond" {:order 1 :display :dative} nil]])

(def brush-previews
  (into {}
        (map (fn [[label properties]] [label (bond-preview-icon properties)]))
        brush-options))

(defn bond-tool [session state icon properties options]
  [toolbar-button session icon nil
   (and (= :bond (:tool state)) (= properties (:bond-properties state {:order 1 :display :solid})))
   #(assoc (editor/activate-tool % :bond) :bond-properties properties) options])

(defn arm-element [state element]
  (assoc (editor/activate-tool state :element) :element-tool element))

(defn element-active? [state element]
  (and (= :element (:tool state)) (= element (:element-tool state))))

(defn element-tool [session state element label & [options?]]
  [toolbar-button session [tool-icons/element-icon element] nil (element-active? state element)
   #(arm-element % element) {:options? options? :description label}])

(defn element-picker [{:keys [app-state] :as session} state]
  (let [chosen (:element-picker state :O)
        titles (into {} item-menu/elements)
        label (if (= :N chosen) "Element brush (N)" (str (titles chosen) " (" (name chosen) ")"))]
    [:div.toolbox-split
     [element-tool session state chosen label true]
     [toolbox-menu nil "tool-variants"
      [:div.toolbox-popover.element-picker {:role "group" :aria-label "Element brushes"}
       (for [[element title] item-menu/elements
             :let [symbol (name element)
                   label (str title " (" symbol ")")]]
         ^{:key element}
         [menu-action session symbol #(swap! app-state (fn [current]
                                                         (arm-element (assoc current :element-picker element) element)))
          {:aria-label label :title label :pressed (= element chosen)}])]
      {:aria-label "More elements" :title "More elements"}]]))

(defn ring-tool [session state icon size alternating? options]
  [toolbar-button session icon nil
   (and (= :ring (:tool state)) (= size (:ring-size state 6)) (= alternating? (boolean (:alternating state))))
   #(editor/arm-ring % size alternating?) options])

(defn- choose-ring-size [state size]
  (editor/arm-ring (-> state (dissoc :ring-picker-template) (assoc :ring-picker-size size))
                   size (:ring-picker-alternating? state false)))

(defn- arm-heterocycle [state {:keys [id] :as definition}]
  (editor/arm-template (assoc state :ring-picker-template id)
                       (assoc (templates/catalog-entry definition (:style (editor/document state)))
                              :drawn-ring? true :catalog-id id)))

(defn ring-size-entry [{:keys [app-state svg-element]} size]
  [:form.ring-size-entry
   {:on-submit (fn [event]
                 (.preventDefault event)
                 (let [form (.-currentTarget event)
                       size (.-valueAsNumber (.namedItem (.-elements form) "size"))]
                   (when (construction/ring-size? size)
                     (swap! app-state choose-ring-size size)
                     (command-menu/close! (.closest form "details.toolbox-menu"))
                     (events/focus-canvas! @svg-element))))}
   [:label "Ring size"
    [:input {:name "size" :type "number" :required true :step 1
             :min construction/min-ring-size :max construction/max-ring-size :default-value size}]]
   [:button {:type "submit"} "Use size"]])

(defn- ring-template-options [{:keys [app-state] :as session} chosen]
  [:<>
   [:div.toolbox-rule]
   [:h3 "Heterocycles"]
   [:div.ring-template-grid
    (for [{:keys [id name] :as definition} templates/common-heterocycles
          :let [{:keys [fragment]} (templates/catalog-entry definition m/reference-style)]]
      ^{:key id}
      [menu-action session [:<> [template-panel/thumbnail fragment {:class "ring-template-preview"}] [:span name]]
       #(swap! app-state arm-heterocycle definition)
       {:aria-label name :title name :pressed (= id chosen)}])]])

(declare icon-drawer-keys!)

(defn- template-use-label [state]
  (when-let [template (get-in state [:template-preset :name])]
    (str "Use " template)))

(defn ring-drawer [{:keys [app-state] :as session} state {:keys [templates? benzene?]}]
  (let [chosen (:ring-picker-size state 6)
        alternating? (boolean (:ring-picker-alternating? state))
        template (:ring-picker-template state)
        columns (if templates? 6 5)
        definition (some #(when (= template (:id %)) %) templates/common-heterocycles)]
    [:div.toolbox-split {:role "group" :aria-label "Ring tool"}
     (if definition
       (let [{:keys [fragment]} (templates/catalog-entry definition (assoc m/reference-style :color "currentColor"))]
         [toolbar-button session [template-panel/thumbnail fragment {:class "tool-icon ring-template-icon"}] nil
          (and (= :template (:tool state)) (= template (get-in state [:template :catalog-id])))
          #(arm-heterocycle % definition) {:options? true :description "Ring" :title (:name definition)}])
       [ring-tool session state [tool-icons/ring-icon chosen alternating?] chosen alternating?
        {:options? true :description "Ring" :title (str chosen "-membered ring" (when alternating? " · Alternating double bonds"))}])
     [toolbox-menu nil "tool-variants"
      [:div.toolbox-popover.ring-picker
       [:div.ring-sizes {:role "group" :aria-label (if templates? "Ring sizes and templates" "Ring sizes")
                         :style {:grid-template-columns (str "repeat(" columns ", minmax(0, 1fr))")}
                         :on-key-down (partial icon-drawer-keys! columns)}
        (when benzene?
          [menu-action session [tool-icons/icon :benzene]
           #(swap! app-state (fn [state] (choose-ring-size (assoc state :ring-picker-alternating? true) 6)))
           {:aria-label "Benzene" :title "Benzene · 6-membered ring with alternating bonds"
            :pressed (and (nil? definition) (= chosen 6) alternating?)}])
        (for [size (range 3 13)
              :let [label (str size "-membered ring")]]
          ^{:key size}
          [menu-action session [tool-icons/ring-icon size alternating?] #(swap! app-state choose-ring-size size)
           {:aria-label label :title label :pressed (and (nil? definition) (= size chosen))}])
        (when templates?
          [:<>
           [menu-action session (tool-icons/icon :templates) #(template-panel/open! app-state)
            {:aria-label "Templates…" :title "Templates (Shift+T)" :dialog? true}]
           (when-let [label (template-use-label state)]
             [menu-action session [template-panel/thumbnail (get-in state [:template-preset :fragment])
                                   {:class "tool-icon template-brush-preview"}]
              #(swap! app-state editor/reuse-template)
              {:aria-label label :title label
               :pressed (and (= :template (:tool state)) (boolean (get-in state [:template :library-preset?])))}])])]
       ^{:key chosen} [ring-size-entry session chosen]
       [:button.toolbox-check {:type "button" :role "switch" :aria-label "Alternating double bonds"
                               :aria-checked alternating?
                               :on-click #(swap! app-state (fn [current]
                                                             (-> current (update :ring-picker-alternating? not)
                                                                 (choose-ring-size chosen))))}
        "Alternating double bonds"]
       [menu-choice "On an atom" (name (:ring-atom-mode state :auto))
        [["auto" "Automatic"] ["share" "Share atom"] ["link" "Attach by bond"]]
        #(swap! app-state assoc :ring-atom-mode (keyword %) :message nil)]
       [ring-template-options session template]]
      {:aria-label "Ring options" :title (if templates? "Ring sizes and templates (↓)" "Ring options (↓)")
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(def arrow-presets
  [["Straight arrow" :normal nil nil "A"]
   ["Equilibrium arrows" :equilibrium nil nil "Shift+A"]
   ["Resonance arrow" :both]
   ["Retrosynthesis arrow" :retrosynthetic]
   ["Line" :none]
   ["Wavy line" :wavy nil nil "Alt+A"]
   ["No reaction" :no-go]
   ["Curved arrow" :normal :circular nil "Q"]
   ["Bézier arrow" :normal :bezier]
   ["Fishhook arrow" :fishhook :circular nil "Shift+Q"]
   ["Fishhook arrow, opposite barb" :fishhook :circular :half-right]])

(def arrow-previews
  (into {} (for [[label type shape head] arrow-presets
                   :let [arrow (editor/arrow-sample type shape head)
                         [[from control1 control2 to]] (:beziers arrow)]]
               [label [:svg.arrow-preview {:viewBox "0 -5 52 28" :aria-hidden true :focusable "false"}
                       (when (= shape :bezier)
                         [:g {:fill "currentColor" :opacity 0.65}
                          (drawing/line from control1 {:stroke "currentColor" :stroke-dasharray "2 1.5"})
                          (drawing/line to control2 {:stroke "currentColor" :stroke-dasharray "2 1.5"})
                          (for [[x y] [control1 control2]]
                            ^{:key x} [:rect {:x (- x 1.6) :y (- y 1.6) :width 3.2 :height 3.2}])])
                       (arrows/render arrow arrow-icon-style)]])))

(defn icon-drawer-keys! [columns event]
  (let [step ({"ArrowUp" (- columns) "ArrowDown" columns "Home" :first "End" :last
               "ArrowLeft" -1 "ArrowRight" 1} (.-key event))]
    (when (and step (= "BUTTON" (.. event -target -tagName)))
      (.preventDefault event)
      (.stopPropagation event)
      (let [choices (.querySelectorAll (.-currentTarget event) "button")
            total (.-length choices)
            current (.indexOf (js/Array.from choices) (.-target event))
            next (case step
                   :first (.item choices 0)
                   :last (.item choices (dec total))
                   (.item choices (mod (+ current step) total)))]
        (some-> next .focus)))))

(defn icon-drawer [label class content columns]
  [:div.toolbox-popover.icon-drawer
   {:class class :role "group" :aria-label label
    :style {:grid-template-columns (str "repeat(" columns ", minmax(0, 1fr))")}
    :on-key-down (partial icon-drawer-keys! columns)}
   content])

(defn- chain-choices [{:keys [app-state] :as session} mode]
  [:<>
   [menu-action session [tool-icons/icon :chain] #(swap! app-state editor/arm-chain)
    {:aria-label "Carbon chain" :title "Carbon chain (J)" :pressed (= :chain mode)}]
   [menu-action session [tool-icons/icon :bridge] #(swap! app-state editor/arm-bridge)
    {:aria-label "Fixed count and elements" :title "Bridge or chain with fixed count and elements (Shift+B)"
     :pressed (= :bridge mode)}]])

(defn bond-drawer [{:keys [app-state] :as session} state compact?]
  (let [chosen (:bond-picker-properties state {:order 1 :display :solid})
        [label _ shortcut] (first (filter #(= chosen (second %)) brush-options))]
    [:div.toolbox-split {:role "group" :aria-label "Bond tool"}
     [bond-tool session state (brush-previews label) chosen
      {:options? true :description "Bond" :title (str label " bond" (when shortcut (str " (" shortcut ")")))}]
     [toolbox-menu nil "tool-variants"
      [icon-drawer (if compact? "Bond and chain styles" "Bond styles") "bond-picker"
       [:<>
        (for [[label properties shortcut] brush-options]
          ^{:key label}
          [menu-action session (brush-previews label)
           #(swap! app-state (fn [state]
                               (assoc (editor/activate-tool state :bond)
                                      :bond-properties properties :bond-picker-properties properties)))
           {:aria-label label :title (if shortcut (str label " (" shortcut ")") label)
            :pressed (= properties chosen)}])
        (when compact? [chain-choices session (:tool state)])]
       (if compact? 6 5)]
      {:aria-label "Bond options" :title (if compact? "Bond and chain options (↓)" "Bond options (↓)")
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(defn chain-tool [session state]
  (let [custom? (= :bridge (:chain-mode state))]
    [:div.toolbox-split {:role "group" :aria-label "Chain tool"}
     [toolbar-button session [tool-icons/icon (if custom? :bridge :chain)] nil (#{:chain :bridge} (:tool state))
      (if custom? editor/arm-bridge editor/arm-chain)
      {:description "Chain" :options? true
       :title (if custom? "Fixed count and elements (Shift+B)" "Carbon chain (J)")}]
     [toolbox-menu nil "tool-variants"
      [icon-drawer "Chain modes" "chain-picker" [chain-choices session (:chain-mode state :chain)] 2]
      {:aria-label "Chain options" :title "Chain options (↓)"
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(defn arrow-tool [{:keys [app-state] :as session} state]
  (let [active? (fn [[_ type shape head]]
                  (and (= type (:arrow-style state :normal)) (= shape (:curve-shape state))
                       (= head (:arrow-head state))))
        [label] (first (filter active? arrow-presets))
        icon (arrow-previews label)]
    [:div.toolbox-split.arrow-tool {:role "group" :aria-label "Arrow tool"}
     [toolbar-button session icon nil (#{:arrow :plus} (:tool state)) #(select-tool % :arrow)
      {:options? true :description "Arrow" :title (str "Arrow · " label)}]
     [toolbox-menu nil "tool-variants"
      [icon-drawer "Arrow presets" "arrow-picker"
       [:<>
        (for [[name type shape head shortcut :as preset] arrow-presets]
          ^{:key name}
          [menu-action session (arrow-previews name)
           #(swap! app-state editor/arm-arrow type shape head)
           {:aria-label name :title (if shortcut (str name " (" shortcut ")") name)
            :pressed (and (not= :plus (:tool state)) (active? preset))}])
        [menu-action session (tool-icons/icon :formal-plus)
         #(swap! app-state (fn [state] (assoc (select-tool state :plus) :selection #{} :hover nil)))
         {:aria-label "Plus sign" :title "Plus sign" :pressed (= :plus (:tool state))}]
        (when (:curve-shape state)
          (let [bend (editor/curve-bend state)]
            [:label.curve-bend
             [:span "New arrow bend"]
             [:input {:type "range" :min -60 :max 60 :step 1 :value bend
                      :aria-valuetext (str bend "%")
                      :on-change #(swap! app-state assoc :curve-bend (js/Number (.-value (.-target %))))}]
             [:span.bend-value {:aria-hidden true} (str (when (pos? bend) "+") bend "%")]]))]
       3]
      {:aria-label "Arrow styles" :title "Arrow styles (↓)"
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(def bracket-presets
  [[:square :square-brackets "Square brackets"]
   [:round :round-brackets "Round brackets"]
   [:curly :curly-brackets "Curly brackets"]])

(def shape-presets (into bracket-presets [[:rectangle :rectangle "Rectangle"] [:oval :oval "Oval"]]))

(def bracket-annotation-presets
  [[:overall-plus "Increase bracket charge" "+"]
   [:overall-minus "Decrease bracket charge" "−"]
   [:double-dagger "Toggle transition-state double dagger" "Shift+G"]])

(defn shape-tool [{:keys [app-state] :as session} state]
  (let [active? (fn [[shape]] (and (= :shape (:tool state)) (= shape (:shape-brush state))))
        chosen (:shape-picker state :square)
        [shape icon title] (first (filter #(= chosen (first %)) shape-presets))
        arm (fn [state shape] (assoc (editor/arm-shape state shape) :shape-picker shape))]
    [:div.toolbox-split {:role "group" :aria-label "Shape tools"}
     [toolbar-button session [tool-icons/icon icon] nil (active? [shape]) #(arm % shape)
      {:options? true :description "Shapes and brackets" :title title}]
     [toolbox-menu nil "tool-variants"
      [icon-drawer "Shape and bracket presets" "bracket-picker"
       (concat (for [[shape icon title] shape-presets]
                 ^{:key shape}
                 [menu-action session [tool-icons/icon icon] #(swap! app-state arm shape)
                  {:aria-label title :title title :pressed (= shape chosen)}])
               (for [[brush label shortcut] bracket-annotation-presets]
                 ^{:key brush}
                 [menu-action session [tool-icons/icon brush]
                  #(swap! app-state editor/arm-bracket-annotation brush)
                  {:aria-label label :title (str label " (" shortcut ")")
                   :pressed (and (= :bracket-annotation (:tool state)) (= brush (:bracket-annotation-brush state)))}]))
       3]
      {:aria-label "Shape and bracket styles" :title "Shape and bracket styles (↓)"
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(def text-presets
  [[:text :text "Caption" "T"] [:math :math "Math formula" "Alt+T"]])

(defn text-tool [{:keys [app-state] :as session} state]
  (let [chosen (:text-picker state :text)
        [_ icon label shortcut] (first (filter #(= chosen (first %)) text-presets))]
    [:div.toolbox-split {:role "group" :aria-label "Text tools"}
     [toolbar-button session [tool-icons/icon icon] nil (= chosen (:tool state)) #(select-tool % chosen)
      {:options? true :description "Text" :title (str label " (" shortcut ")")}]
     [toolbox-menu nil "tool-variants"
      [icon-drawer "Text presets" nil
       (for [[tool icon label key] text-presets]
         ^{:key tool}
         [menu-action session [tool-icons/icon icon] #(swap! app-state (fn [state]
                                                                         (select-tool (assoc state :text-picker tool) tool)))
          {:aria-label label :title (str label " (" key ")") :pressed (= tool chosen)}])
       2]
      {:aria-label "More text tools" :title "More text tools (↓)"
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(def annotation-presets
  [[:formal-plus "Increase formal charge"] [:formal-minus "Decrease formal charge"]
   [:circle-plus "Increase formal charge with circled plus"] [:circle-minus "Decrease formal charge with circled minus"]
   [:overall-plus "Place overall positive charge"] [:overall-minus "Place overall negative charge"]
   [:radical "Toggle free radical on atom"] [:lone-pair "Add a lone pair on atom"]])

(defn annotation-tool [{:keys [app-state] :as session} state]
  (let [brush (:annotation-brush state :circle-plus)
        active? #(and (= :annotation (:tool state)) (= brush %))]
    [:div.toolbox-split {:role "group" :aria-label "Chemical symbols tool"}
     [toolbar-button session [tool-icons/icon brush] nil (active? brush) #(editor/arm-annotation % brush)
      {:options? true :description "Chemical symbols" :title (str "Chemical symbols · " (get (into {} annotation-presets) brush))}]
     [toolbox-menu nil "tool-variants"
      [icon-drawer "Chemical symbol presets" "symbol-picker"
       (concat
        (for [[symbol title] annotation-presets]
          ^{:key symbol}
          [menu-action session [tool-icons/icon symbol] #(swap! app-state editor/arm-annotation symbol)
           {:aria-label title :title title :pressed (= brush symbol)}])
        [^{:key :number-atoms}
         [menu-action session [tool-icons/icon :number-atoms] #(swap! app-state editor/begin-numbering)
          {:aria-label "Number atoms" :title "Number atoms" :dialog? true :pressed (boolean (:number-edit state))}]])
       4]
      {:aria-label "Charges, radicals and lone pairs" :title "Charges, radicals and lone pairs (↓)"
       :on-key-down #(open-tool-variants! % (.-parentElement (.-currentTarget %)))}]]))

(defn- template-tool [{:keys [app-state svg-element]} state]
  (let [use-label (template-use-label state)
        open-library! #(template-panel/open! app-state)
        active? (and (= :template (:tool state)) (get-in state [:template :library-preset?]))
        browse {:type "button" :aria-label "Templates…" :title "Templates (Shift+T)"
                :aria-haspopup "dialog" :on-click open-library!}]
    (if use-label
      [:div.toolbox-split {:role "group" :aria-label "Template tool"}
       [:button {:type "button" :aria-label use-label :title (str use-label " · ↓ opens Templates")
                 :class (when active? "active") :aria-pressed (boolean active?)
                 :on-click #(do (swap! app-state editor/reuse-template) (events/focus-canvas! @svg-element))
                 :on-context-menu (fn [event] (.preventDefault event) (open-library!))
                 :on-key-down (fn [event]
                                (when (= "ArrowDown" (.-key event))
                                  (.preventDefault event)
                                  (.stopPropagation event)
                                  (open-library!)))}
        [template-panel/thumbnail (get-in state [:template-preset :fragment]) {:class "tool-icon template-brush-preview"}]]
       [:button (assoc browse :class "template-library-toggle") [tool-icons/icon :expand]]]
      [:button browse [tool-icons/icon :templates]])))

(defn tools-menu [{:keys [app-state] :as session} state document
                  {:keys [compact? narrow-toolbar? condensed?]}]
  (let [selection (:selection state)
        items? (some seq ((juxt :nodes :bonds :objects) document))
        aromatic-disabled? (if (seq selection)
                             (empty? (m/selection-nodes document selection))
                             (empty? (:nodes document)))
        aromatic-scope (if (seq selection) "for selected molecules" "for the whole drawing")]
    [toolbox-menu [tool-icons/icon :more] "tools-menu"
     [:div.toolbox-popover.toolbox-columns
      [:div.toolbox-section
       (when compact?
         [menu-action session "Keyboard shortcuts…" #(open-shortcuts! session)
          {:title "?" :dialog? true}])
       [:h3 "History"]
       [:div.toolbox-pair
        [menu-action session "Undo" #(history! session editor/undo)
         {:disabled (not (editor/undo-available? state)) :title "⌘/Ctrl-Z"}]
        [menu-action session "Redo" #(history! session editor/redo)
         {:disabled (empty? (get-in state [:history :future])) :title "⌘/Ctrl-Shift-Z"}]]
       [:div.toolbox-rule]
       [:h3 "Selection"]
       (when condensed?
         [menu-action session "Lasso" #(swap! app-state select-tool :lasso)
          {:title "Lasso (U)" :pressed (= :lasso (:tool state))}])
       [menu-action session "Select similar…" #(swap! app-state editor/begin-similar-selection)
        {:title "Select atoms of the same element or bonds of the same type"
         :disabled (or (empty? (:nodes document)) (editor/editing? state))}]
       [:div.toolbox-pair
        [menu-action session "Select all" #(swap! app-state editor/select-all)
         {:title "⌘/Ctrl-A" :disabled (not items?)}]
        [menu-action session "Invert selection" #(swap! app-state editor/invert-selection)
         {:title "⌘/Ctrl-Shift-I" :disabled (not items?)}]]
       [menu-action session "Find structure…" #(search-panel/open! app-state)
        {:dialog? true :title "⌘/Ctrl-F" :disabled (or (empty? (:nodes document)) (editor/editing? state))}]
       [:div.toolbox-rule]
       [:h3 "Draw"]
       (when (empty? selection)
         [menu-action session "Place atom…" #(edit-item! session) {:dialog? true :title "Enter"}])
       (when narrow-toolbar?
         [:<>
          [menu-action session "Chain" #(swap! app-state editor/arm-chain) {:title "Carbon chain (J)"}]
          [menu-action session "Chain with fixed count and elements" #(swap! app-state editor/arm-bridge)
           {:title "Fixed count and elements (Shift+B)"}]])
       [:div.toolbox-rule]
       [:h3 "Reactions"]
       [menu-action session "Reaction steps…" #(begin-reaction! session) {:title "R"}]]
      [:div.toolbox-section
       [:h3 "Appearance"]
       [:div.toolbox-pair
        [menu-action session "Zoom in" #(zoom-at! session nil 1.25) {:title "⌘/Ctrl-+"}]
        [menu-action session "Zoom out" #(zoom-at! session nil (/ 1 1.25)) {:title "⌘/Ctrl--"}]]
       [menu-action session
        [:<> "Preview geometry cleanup…" [:small.geometry-cleanup-scope (cleanup-scope-label selection)]]
        #(clean! session true)
        {:aria-label "Preview geometry cleanup…" :title (cleanup-scope-label selection)
         :disabled (not (clean-available? state document))}]
       [menu-action session "Check structure" #(check-structure! session)
        {:disabled (or (:chemistry-check state) (not (molecules-available? state document)))}]
       (when (and (empty? selection) (seq (:nodes document)))
         [menu-action session "Drawing properties…" #(show-molecular-properties! session #{})
          {:title "Combine the molecules in the drawing" :dialog? true :disabled (editor/editing? state)}])
       (when (get-in state [:chemistry-issue :closed?])
         [menu-action session "Show chemical findings" #(swap! app-state update :chemistry-issue dissoc :closed?)])
       [menu-action session "Add explicit hydrogens…" #(change-hydrogens! session :explicit) {}]
       [menu-action session "Collapse explicit hydrogens…" #(change-hydrogens! session :collapse) {}]
       [menu-action session "Drawing style…" #(swap! app-state editor/begin-style-edit) {:title "Shift-M" :dialog? true}]
       [menu-action session "Show aromatic circles" #(depict-aromatic! session :circle)
        {:title (str "Show aromatic circles " aromatic-scope) :disabled aromatic-disabled?}]
       [menu-action session "Show aromatic bond lines" #(depict-aromatic! session :bonds)
        {:title (str "Show aromatic bond lines " aromatic-scope) :disabled aromatic-disabled?}]
       (when (seq (m/native-aromatic-warnings (editor/document state)))
         [menu-action session "Review aromatic bonds…" #(review-aromatic! session) {}])
       [:div.toolbox-rule]
       [menu-action session "Commands…" #(agent-panel/open! app-state) {:title "⌘/Ctrl-Shift-K" :dialog? true}]]]
     {:aria-label "Tools" :title "Tools" :on-key-down open-tools-menu!}]))

(defn- similar-reference-label [document [kind :as reference]]
  (case kind
    :nodes (str (name (get-in document (conj reference :elem) :C)) " atoms")
    :bonds (let [[order display query second-stroke] (picking/chemical-type kind (get-in document reference))
                 order-name ({1 "single" 1.5 "aromatic" 2 "double" 3 "triple"} order)
                 display-name (case display
                                :solid nil
                                :hash "hashed wedge"
                                :hollow "hollow wedge"
                                :dash "dashed"
                                :dative "coordinate"
                                (some-> display name (str/replace "-" " ")))]
             (if query "Same bond query"
               (str (str/capitalize (str/join " " (remove nil? [order-name display-name "bonds"])))
                    (when (and (= :dash second-stroke) (not= :dash display)) " · dashed second stroke"))))
    "Pick an atom or bond"))

(defn- similar-selection-controls [{:keys [app-state] :as session} {:keys [base reference scope selection matches choices]}]
  (let [amount (count matches)
        choice (str (.indexOf (to-array choices) reference))
        action (cond
                 (nil? reference) "Select matches"
                 (zero? amount) "No matches"
                 :else (str "Select " amount (if (= :nodes (first reference)) " atom" " bond")
                            (when (> amount 1) "s")))]
    [:section.reaction-panel.reaction-row.similar-selection
     {:aria-label "Select similar"
      :on-key-down (fn [event]
                     (when (= "Escape" (.-key event))
                       (.preventDefault event)
                       (.stopPropagation event)
                       (finish-similar-selection! session false)))}
     [:div.similar-reference
      [:span {:title "Click an atom or bond to change the reference"}
       (similar-reference-label base reference)]
      (when (next choices)
        [:select {:aria-label "Reference" :value choice
                  :on-change #(swap! app-state editor/set-similar-reference
                                     (get choices (js/Number (.. % -target -value))) scope)}
         (for [[index item] (map-indexed vector choices)]
           ^{:key item} [:option {:value (str index)} (item-menu/target-label base item)])])]
     [:label.similar-scope
      [:span "Scope"]
      [:select {:aria-label "Scope" :value (name scope)
                :on-change #(swap! app-state editor/set-similar-reference reference (keyword (.. % -target -value)))}
       [:option {:value "drawing"} "Drawing"]
       [:option {:value "selection" :disabled (empty? selection)} "Current selection"]]]
     [:div.similar-actions
      [:button {:type "button" :aria-label "Cancel" :title "Cancel (Esc)"
                :on-click #(finish-similar-selection! session false)}
       (tool-icons/icon :cancel)]
      [:button {:type "button" :title "Select the highlighted matches (Enter)" :disabled (zero? amount)
                :on-click #(finish-similar-selection! session true)}
       action]]]))

(defn shortcuts-menu [{:keys [svg-element]} overlay-height & [default-context]]
  (r/with-let [query (r/atom "") context (r/atom default-context) origin (volatile! nil)]
    (let [groups (shortcuts/matching-groups @query @context)
          close! (fn [menu]
                   (let [trigger @origin
                         target (if (and (some-> trigger .-isConnected)
                                         (pos? (.. trigger getClientRects -length)))
                                  trigger @svg-element)]
                     (some-> target (.focus #js {:preventScroll true}))
                     (set! (.-open menu) false)))]
      [toolbox-menu [tool-icons/icon :keyboard] "shortcuts-menu"
       [:div.toolbox-popover.shortcuts-list
        {:role "dialog" :aria-label "Keyboard shortcuts"
         :data-contextual (when @context true)
         :class (when overlay-height "shortcuts-overlay")
         :style (when overlay-height {"--shortcut-guide-height" (str overlay-height "px")})}
        [:div.shortcuts-header
         [:input.shortcuts-filter {:type "search" :aria-label "Find a shortcut" :placeholder "Find a shortcut"
                                  :on-change #(reset! query (.. % -target -value))}]
         [:button.shortcuts-close {:type "button" :aria-label "Close shortcuts" :title "Close shortcuts (Esc)"
                                   :on-mouse-down #(.preventDefault %)
                                   :on-click #(close! (.closest (.-currentTarget %) "details"))}
          (tool-icons/icon :cancel)]]
        [:div.shortcuts-results {:key (str @context "/" @query) :role "region" :aria-label "Matching shortcuts" :tab-index 0}
         (if (seq groups)
           (for [[heading rows] groups]
             ^{:key heading}
             [:section
              [:h3 heading]
              [:dl
               (for [[action keys] rows]
                 ^{:key action} [:div [:dt action] [:dd [:kbd keys]]])]])
           [:div.shortcuts-empty {:role "status"} "No matching shortcuts"])]]
       {:aria-label "Shortcuts" :title "Keyboard shortcuts (?)"
        :on-click (fn [event]
                    (let [summary (.-currentTarget event)
                          menu (.-parentElement summary)
                          trigger (if (pos? (.-detail event)) summary (.. summary -ownerDocument -activeElement))]
                      (when-not (.-open menu)
                        (vreset! origin trigger)
                        (reset! context (or (some-> trigger (.closest ".item-menu")
                                                    (.getAttribute "data-shortcut-context") keyword)
                                            default-context))
                        (set! (.-value (.querySelector menu "input")) "")
                        (reset! query ""))))}
       {:on-toggle (fn [event]
                     (let [menu (.-currentTarget event)]
                       (when (.-open menu)
                         (dismiss-menus! (.closest menu ".molsketch-editor") menu)
                         (.focus (.querySelector menu "input") #js {:preventScroll true}))))
        :on-key-down (fn [event]
                       (let [menu (.-currentTarget event)
                             target (.-target event)
                             key (.-key event)
                             results? (.matches target ".shortcuts-results")]
                         (when (.-open menu)
                           (.stopPropagation event)
                           (cond
                             (= key "Escape") (do (.preventDefault event) (close! menu))
                             (and (= key "Enter") (editing-text? event)) (.preventDefault event)
                             (and (= key "ArrowDown") (.matches target ".shortcuts-filter"))
                             (do (.preventDefault event)
                                 (.focus (.querySelector menu ".shortcuts-results") #js {:preventScroll true}))
                             (and results? (= key "ArrowUp") (zero? (.-scrollTop target)))
                             (do (.preventDefault event)
                                 (.focus (.querySelector menu ".shortcuts-filter") #js {:preventScroll true}))
                             (and results? (#{"Home" "End" "PageUp" "PageDown"} key))
                             (do (.preventDefault event)
                                 (set! (.-scrollTop target)
                                       (case key
                                         "Home" 0
                                         "End" (.-scrollHeight target)
                                         "PageUp" (- (.-scrollTop target) (.-clientHeight target))
                                         "PageDown" (+ (.-scrollTop target) (.-clientHeight target)))))))))}])))

(defn- toolbox-key-down! [event]
  (let [target (.-target event)]
    (when (.closest target "details.toolbox-menu[open]")
      ;; WebKit can navigate back when Backspace is pressed on a menu action.
      (when (and (= "Backspace" (.-key event))
                 (or (not (editing-text? event)) (.matches target "input[type=checkbox], select")))
        (.preventDefault event))
      (.stopPropagation event))))

(defn- clean-geometry-button [{:keys [svg-element] :as session} state document]
  [:button {:type "button" :aria-label "Clean geometry" :aria-keyshortcuts "L" :aria-busy (boolean (:cleaning? state))
            :title (cond (:cleaning? state) "Checking molecular geometry…"
                         (seq (:selection state)) "Clean selected molecules (L)"
                         :else "Clean geometry for all molecules (L)")
            :disabled (not (clean-available? state document))
            :on-click #(do (clean! session) (events/focus-canvas! @svg-element))}
   (tool-icons/icon :clean-geometry)])

(defn toolbox [session {:keys [size pane-size selection] :as state} document inert? narrow-toolbar? & [docked-controls]]
  (let [pane-width (first (or pane-size size))
        condensed? (< pane-width 277)
        templates-in-ring? (< pane-width 340)]
    [:nav.toolbox {:aria-label "Drawing tools"
                 :on-key-down toolbox-key-down!
                 ;; React 18 and 19 treat the inert attribute differently.
                 :ref #(when % (set! (.-inert %) (boolean inert?)))
                 ;; Use the measured canvas instead of the surrounding web page.
                 :style {"--toolbox-room" (str (max 0 (- (second size) 10)) "px")}
                 ;; Side menus need room for all the File entries.
                 :class (str (when (< (second size) (if (seq selection) 440 330)) "toolbox-inline-file")
                             (when narrow-toolbar? " toolbox-narrow")
                             (when condensed? " toolbox-condensed"))}
   [:div.toolbox-row
    [file-menu session state document]
    [:div.toolbox-group {:role "group" :aria-label "Selection"}
     [tool-button session :select "Select" "V"]
     (when-not condensed? [tool-button session :lasso "Lasso" "U"])
     [toolbar-button session [tool-icons/icon :eraser] nil (= :erase (:tool state)) editor/arm-eraser
      {:description "Eraser"}]]
    [:div.toolbox-group {:role "group" :aria-label "Bonds and chains"}
     [bond-drawer session state narrow-toolbar?]
     (when-not condensed?
       [:<>
        [bond-tool session state [tool-icons/icon :double] {:order 2 :display :solid}
         {:description "Double bond" :title "Double bond (2)"}]
        [bond-tool session state [tool-icons/icon :wedge] {:order 1 :display :wedge}
         {:description "Wedge bond" :title "Wedge bond (W)"}]])
     (when-not narrow-toolbar? [chain-tool session state])]
    [:div.toolbox-group {:role "group" :aria-label "Atoms"}
     (when-not narrow-toolbar? [element-tool session state :N "Nitrogen (N)"])
     [element-picker session state]
     [annotation-tool session state]
     (when (and narrow-toolbar? (not condensed?)) [clean-geometry-button session state document])]]
   (or docked-controls
      [:div.toolbox-row
      [:div.toolbox-group {:role "group" :aria-label "Rings"}
       [ring-drawer session state {:templates? templates-in-ring? :benzene? condensed?}]
       (when-not condensed?
         [ring-tool session state [tool-icons/icon :benzene] 6 true {:description "Benzene"}])
       [ring-fill-tool session state]
       (when-not templates-in-ring? [template-tool session state])]
      [:div.toolbox-group {:role "group" :aria-label "Arrows, shapes and text"}
       [arrow-tool session state]
       [shape-tool session state]
       [text-tool session state]]
      (let [compact? (<= pane-width 383)
            pane-height (second pane-size)]
        [:div.toolbox-group.toolbox-more
         ^{:key "colour"} [drawing-colour-menu session state document]
         (when (or condensed? (not narrow-toolbar?))
           ^{:key "clean"} [clean-geometry-button session state document])
         ^{:key "tools"} [tools-menu session state document {:compact? compact? :narrow-toolbar? narrow-toolbar?
                                                            :condensed? condensed?}]
         ^{:key "shortcuts"} [shortcuts-menu session (when (and pane-height (< (second size) 180))
                                                     (max 0 (- pane-height 8)))]])])]))

(defn alternative-controls [{:keys [app-state svg-element] :as session} {:keys [name query valence order counts]}]
  [:section.reaction-panel.reaction-row {:aria-label "Define R-group"}
   [:strong name]
   [:div.reaction-actions
    (when (and (< 1 valence) (seq order))
      [:button {:type "button" :title "Clear the ranks and alternative picks"
                :on-click #(do (swap! app-state editor/begin-alternative-group query)
                               (events/focus-canvas! @svg-element))}
       "Reset ranks"])
    [:button {:type "button" :title "Esc" :on-click #(finish-alternative-group! session false)} "Cancel"]
    [:button {:type "button" :title "Enter" :disabled (not (alternatives/ready? valence counts))
              :on-click #(finish-alternative-group! session true)} "Define R-group"]]])

(defn alternative-overlay [document {:keys [query sites ports hover order bonds] :as edit} zoom]
  (let [chosen (conj (set ports) query)
        ranking? (editor/ranking-query? edit)
        colour "#178478"]
    [:g {:pointer-events "none"}
     (when ranking?
       (for [id (sort bonds)
             :let [[a b] (map #(get-in document [:nodes % :pos]) (m/ends (get-in document [:bonds id])))]]
         ^{:key id}
         (drawing/line a b {:data-r-group-query-bond id :stroke colour :stroke-linecap "round"
                            :stroke-width (/ (if (= id hover) 5 3) zoom) :opacity 0.6})))
     (when (and (empty? ports) (< 1 (:valence edit)))
       (drawing/query-rank-marks document query order))
     (for [id (if ranking? [query] (cons query (keys sites)))
           :let [[x y] (get-in document [:nodes id :pos])
                 highlighted? (or (chosen id) (and (not ranking?) (= id hover)))]]
       ^{:key id}
       [:circle {:data-r-group-site id :cx x :cy y :r (/ (if highlighted? 7 4) zoom)
                 :stroke colour :stroke-width (/ 1.3 zoom)
                 :fill (if highlighted? "none" colour) :fill-opacity 0.12
                 :opacity (if highlighted? 1 0.45)}])]))

(defn- alternative-hint [{:keys [valence order ports counts sites hover] :as edit}]
  (cond
    (editor/ranking-query? edit) (str "Click query bonds in attachment order · pick bond " (inc (count order)))
    (= 1 valence) (str "Click one free bond end on each alternative · " (count ports) " picked"
                       (when (alternatives/ready? valence counts) " · Enter to define"))
    :else (let [complete (count (filter #{valence} (vals counts)))
                rank (inc (get counts (sites hover) 0))]
            (str "Pick " valence " ends on each alternative in rank order · " complete " complete"
                 (when (and hover (<= rank valence) (not (some #{hover} ports))) (str " · next rank " rank))
                 (when (alternatives/ready? valence counts) " · Enter to define")))))

(def ^:private artwork-alignment-modes
  [[:left :align-left "Left edges"] [:center :align-center "Horizontal centres"] [:right :align-right "Right edges"]
   [:top :align-left "Top edges"] [:middle :align-center "Vertical centres"] [:bottom :align-right "Bottom edges"]])

(defn- alignment-controls [{:keys [app-state] :as session}
                           {:keys [base mode bond atom selection text-items preview includes-labels?
                                   arrow-ids align-selection? allow-overlap? angle-input error]} docked?]
  (let [size-match? (= mode :text-size)
        bond-match? (editor/bond-match-modes mode)
        orient? (and bond (not bond-match?))
        exact? (= :angle mode)
        modes (cond
                (or size-match? bond-match? arrow-ids) nil
                atom [[:y :horizontal "Same row" "H"] [:x :vertical "Same column" "V"]]
                bond [[:horizontal :horizontal "Horizontal" "H"] [:vertical :vertical "Vertical" "V"]
                      [:parallel :parallel "Parallel to bond" "P"]]
                :else artwork-alignment-modes)
        label (cond (= mode :stroke-style) "Match bond stroke"
                    arrow-ids "Match arrow stroke"
                    size-match? (if includes-labels? "Match text size" "Match caption size")
                    (= mode :length) "Match bond length"
                    bond "Orient by bond"
                    atom "Align by atom"
                    align-selection? "Align selection"
                    :else "Align to artwork")
        targets (cond bond [[:bonds bond]] atom [[:nodes atom]] size-match? text-items
                      arrow-ids (map #(vector :objects %) arrow-ids) :else selection)
        document (if (#{:horizontal :vertical} mode) (or (:document preview) base) base)
        state @app-state
        blocked (arrange/layout-error preview)
        stroke-blocked? (and (= mode :stroke-style) blocked)
        width (if stroke-blocked? 190
                  (case mode :length 207 :text-size 150 (+ 70 (* 32 (count modes)) (if orient? 72 0))))
        placement-warning (arrange/layout-overlap-message preview)
        issue (or (when exact? error) (some-> blocked .-message) placement-warning)
        overlap? (and (not stroke-blocked?) (or blocked allow-overlap?))
        height (+ (if (< (first (:size state)) (+ width 12)) 70 38)
                  (cond stroke-blocked? 28 issue 40 :else 0) (if overlap? 24 0))
        style (when-not docked?
                (artwork-formatting-style state document targets width height 38
                                           {:ink (delay (formatting-ink document)) :top-positioned? true}))
        finish! (partial finish-alignment! session)
        resume! (fn [_] (when (:alignment @app-state) (swap! app-state editor/resume-alignment-reference)))]
    [:form.inline-text-editor
     {:class (when docked? "docked-formatting")
      :style (when-not docked? {:top (get-in state [:canvas-layout :top] 0)})
      :on-submit #(do (.preventDefault %) (finish! true))
      :on-key-down #(if (#{"Enter" "Escape"} (.-key %))
                      (do (.preventDefault %) (.stopPropagation %) (finish! (= "Enter" (.-key %))))
                      (inline-toolbar-navigation! %))}
     [:div.inline-text-tools.alignment-tools {:style style
                                              :on-pointer-enter resume! :on-focus resume!
                                              :on-mouse-down focus-pressed-button!}
      [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label label}
       (for [[axis icon title key] modes]
         ^{:key axis}
         [:button {:type "button" :aria-label title :aria-pressed (= mode axis)
                   :title (if key (str title " · " key) title)
                   :on-click #(swap! app-state (fn [state]
                                                 (editor/set-alignment-mode (editor/resume-alignment-reference state) axis)))}
          (if (#{:top :middle :bottom} axis)
            [:span {:style {:transform "rotate(90deg)"}} (tool-icons/icon icon)]
            (tool-icons/icon icon))])
       (when orient?
         [:label.bond-angle-field {:title "Bond angle counterclockwise from horizontal · A"}
          [:input {:type "number" :step "any" :input-mode "decimal" :aria-label "Bond angle (°)"
                   :aria-keyshortcuts "A" :aria-invalid (boolean (and exact? error))
                   :data-bond-angle-input true
                   :placeholder (case mode :horizontal "0" :vertical "90" "Angle")
                   :value (if exact? angle-input "")
                   :on-change #(swap! app-state editor/set-alignment-angle (.. % -target -value))}]
          [:span {:aria-hidden true} "°"]])
       (when size-match?
         (when-let [size (:text-size preview)]
           [:output.alignment-measure (str (js/Number (.toFixed size 2)) " pt")]))
       (when-let [[before after] (:lengths preview)]
         [:output.alignment-measure (str (.toFixed before 2) " → " (.toFixed after 2) " pt")])
       [:button {:type "button" :title "Cancel · Esc" :aria-label "Cancel" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :title "Apply · Enter" :aria-label "Apply" :disabled (or (nil? preview) (some? blocked))}
        (tool-icons/icon :apply)]]
      (when issue [:p.atom-error {:role (when (or blocked (and exact? error)) "alert")} issue])
      (when overlap?
        [:label.transform-overlap {:on-mouse-down focus-checkbox!}
         [:input {:type "checkbox" :checked (boolean allow-overlap?)
                  :on-change #(swap! app-state editor/allow-alignment-overlap (.. % -target -checked))}]
         (if (or placement-warning (seq (:covered-labels preview))) "Allow overlap" "Allow arrow overlap")])]]))

(defn- aiming-area [{:keys [view size]} from [dx dy]]
  (let [[width height] size
        [x y] (screen-ink-box view (into from from))
        margin 24]
    (if (>= (abs dx) (abs dy))
      (if (pos? dx) [(+ x margin) 0 width height] [0 0 (- x margin) height])
      (if (pos? dy) [0 (+ y margin) width height] [0 0 width (- y margin)]))))

(defn- branch-aiming-area [state base {:keys [fixed moving]}]
  (let [from (get-in base [:nodes fixed :pos])
        to (get-in base [:nodes moving :pos])]
    (aiming-area state from (v/displacement from to))))

(defn- branch-controls [{:keys [app-state] :as session}
                        {:keys [base sides side angle operation preview allow-overlap? selected-side?]}]
  (let [rotate? (= operation :rotate)
        switch? (= 2 (count sides))
        obstructed? (some? (:obstacles side))
        width (+ 70 (if switch? 32 0) (if rotate? 64 0) (if obstructed? 32 0))
        state @app-state
        height (if (< (first (:size state)) (+ width 12)) 70 38)
        document (if rotate? base (or preview base))
        ;; Leave room to aim on the moving side, and keep the controls still during rotation.
        style (artwork-formatting-style state document
                                       (when side [[:nodes (:fixed side)] [:nodes (:moving side)]]) width height 38
                                       {:avoid (when (and rotate? side) (branch-aiming-area state base side))
                                        :ink (delay (formatting-ink document))})
        label (case operation
                :flip-alkene "Flip alkene geometry"
                :reflect "Reflect branch"
                :clean "Clean up branch"
                "Rotate branch")
        finish! (partial finish-branch! session)]
    [:form.inline-text-editor {:on-submit #(do (.preventDefault %) (finish! true))
                               :on-key-down (fn [event]
                                              (when (#{"Enter" "Escape"} (.-key event))
                                                (.preventDefault event)
                                                (.stopPropagation event)
                                                (finish! (= "Enter" (.-key event)))))}
     [:div.inline-text-tools.branch-tools
      {:style style :on-mouse-down focus-pressed-button!}
      [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label (if selected-side? "Flip branch" label)}
       (when switch?
         [:button {:type "button" :aria-label "Switch end"
                   :title (if rotate? "Rotate the other side of the bond" "Switch end · ← / →")
                   :on-click #(swap! app-state editor/switch-branch-end)}
          (tool-icons/icon :reverse-fusion)])
       (when rotate?
         (for [[direction icon label key] [[1 :rotate-left "Rotate anticlockwise" "←"]
                                           [-1 :rotate-right "Rotate clockwise" "→"]]]
           ^{:key icon}
           [:button {:type "button" :aria-label label :title (str label " 30° · " key " · Alt/Option for 1°")
                     :on-click #(swap! app-state editor/step-branch-angle (* direction (if (.-altKey %) 1 30)))}
            (tool-icons/icon icon)]))
       (when obstructed?
         [:button {:type "button" :aria-label "Allow overlap" :aria-pressed (boolean allow-overlap?)
                   :title "Allow a deliberate overlap · ⌘/Ctrl"
                   :on-click #(swap! app-state editor/toggle-branch-overlap)}
          (tool-icons/icon :overlap)])
       [:button {:type "button" :title "Cancel · Esc" :aria-label "Cancel" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :title "Apply · Enter" :aria-label "Apply"
                 :disabled (or (nil? preview) (and rotate? (zero? angle)))}
        (tool-icons/icon :apply)]]]]))

(defn- extension-controls [{:keys [app-state svg-element] :as session}
                           {:keys [base target operation side sides source center direction shared? scope across-route?
                                   source-options] :as placement}]
  (let [choices? (> (count sides) 1)
        choosing-source? (editor/replacement-source-pending? placement)
        change-source? (and (seq source-options) (not choosing-source?))
        targets (if target [[:objects (:id target)]] (map #(vector :nodes %) source))
        state @app-state
        comparison (get-in placement [:last-pick :preview :document])
        width (+ 70 (if choices? 64 0) (if shared? 32 0) (if change-source? 32 0))
        style (artwork-formatting-style state base targets width 38 38
                                       {:avoid (when-not target (aiming-area state center direction))
                                        :comparison comparison :top-positioned? true
                                        :ink (delay (into (formatting-ink base)
                                                          (when comparison (formatting-ink comparison))))})
        [label action] (case operation
                         :insert-intermediate ["Insert reaction intermediate" "Insert intermediate"]
                         :unlink-participant ["Unlink reaction participant" "Unlink participant"]
                         :connect-participant (let [name (str "Connect " (name (:side target)))] [name name])
                         :replace-participant (let [role (name (:side target)) label (str "Replace " role)]
                                                [label (if choosing-source? (str "Choose " role) label)])
                         ["Extend reaction" "Place step"])
        hold! (fn [_] (swap! app-state editor/hold-extension-preview))
        finish! (partial finish-extension! session)]
    [:form.inline-text-tools.reaction-placement-tools
     {:role "region" :aria-label label :style style
      :on-pointer-enter hold! :on-focus hold!
      :on-click #(focus-inline-button! app-state :reaction-extension %)
      :on-submit #(do (.preventDefault %) (finish! true))
      :on-key-down #(when (#{"Enter" "Escape"} (.-key %))
                      (.preventDefault %) (.stopPropagation %) (finish! (= "Enter" (.-key %))))}
     [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label label}
      (when choices?
        (for [choice sides
              :let [[name icon] (case choice :product ["Product" :products] :precursor ["Precursor" :reactants])]]
          ^{:key choice}
          [:button {:type "button" :aria-label name :title (str "Add " (str/lower-case name))
                    :aria-pressed (= choice side) :on-click #(swap! app-state editor/choose-extension-side choice)}
           (tool-icons/icon icon)]))
      (when change-source?
        (let [label (str "Choose another " (name (:side target)))]
          [:button {:type "button" :aria-label label :title label
                    :on-key-down #(when (= "Enter" (.-key %)) (.stopPropagation %))
                    :on-click #(do (.stopPropagation %)
                                   (swap! app-state editor/reset-replacement-source)
                                   (events/focus-canvas! @svg-element))}
           (tool-icons/icon :previous)]))
      (when shared?
        [:button {:type "button" :aria-label "Replace across the route" :title "Replace across the route · ⌘/Ctrl"
                  :aria-pressed (boolean (or across-route? (= :route scope)))
                  :on-click #(swap! app-state editor/toggle-replacement-scope)}
         (tool-icons/icon :apply-all)])
      [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc" :on-click #(finish! false)}
       (tool-icons/icon :cancel)]
      [:button {:type "submit" :aria-label action :title (str action " · Enter")
                :disabled (not (editor/extension-ready? placement))}
       (tool-icons/icon :apply)]]]))

(defn branch-overlay [document {{:keys [fixed moving atoms] candidate :preview} :side
                                :keys [operation obstacles blocked-preview]} zoom]
  (let [[x y] (get-in document [:nodes fixed :pos])
        [end-x end-y] (get-in document [:nodes moving :pos])
        candidate (or blocked-preview candidate)]
    [:g {:pointer-events "none" :fill "none" :stroke "#178478" :stroke-width (/ 1.4 zoom)}
     [:circle {:data-branch-pivot fixed :cx x :cy y :r (/ 7 zoom)}]
     (when (= :reflect operation)
       [:line {:data-branch-reflection-axis true :x1 x :y1 y :x2 end-x :y2 end-y
               :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom))}])
     [:circle {:data-branch-moving moving :cx end-x :cy end-y :r (/ 5 zoom) :opacity 0.65}]
     (when (and obstacles candidate)
       (let [moved? #(not= (get-in document [:nodes % :pos]) (get-in candidate [:nodes % :pos]))]
         [:g {:data-branch-blocked-preview true :opacity 0.55
              :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom))}
          (for [[id bond] (:bonds candidate) :when (some moved? (:nodes bond))]
            ^{:key id} [bond-highlight candidate id "#A86B00" true])
          (atom-label-obstruction-overlay candidate
                                          (filter #(and (moved? %) (seq (drawing/atom-runs candidate %))) atoms)
                                          :data-branch-blocked-label zoom)]))
     (when obstacles (obstruction-overlay document (dissoc obstacles :mechanism-arrows)
                                          :data-branch-label :data-branch-artwork zoom))
     (for [id (:mechanism-arrows obstacles)]
       ^{:key id} (mechanism-obstruction (or candidate document) id))
     (arrow-obstruction-overlay (or candidate document) (:arrow-obstacles obstacles) zoom)
     (bond-obstruction-overlay document (:bonds obstacles) :data-branch-bond-obstacle)]))

(defn follow-molecules [session state]
  (when-let [{:keys [following?]} (editor/selected-following-step state)]
    [toolbar-button session [tool-icons/icon :follow-molecules] nil following? editor/toggle-following-step
     {:description "Follow molecules"
      :title (if following? "Switch to manual arrow placement" "Refit the arrow and follow its molecules")}]))

(defn fishhook-controls [session state]
  (when (editor/selected-fishhook state)
    [toolbar-button session [tool-icons/icon :flip-barb] nil false editor/flip-fishhook
     {:description "Flip fishhook barb"}]))

(defn- floating-tools-style [{:keys [view size]} bounds width height & [beside? obstacles gap]]
  (let [[canvas-width canvas-height] size
        gap (or gap 6)
        {:keys [x y zoom]} view
        to-screen #(mapv (fn [value origin] (* zoom (- value origin))) % [x y x y])
        [left top right bottom :as target] (to-screen bounds)
        width (min width (- canvas-width (* 2 gap)))
        below (+ bottom 12)
        above (- top height 12)
        edge (- canvas-width width gap)
        side (when beside?
               (some #(when (<= gap % edge) %) [(+ right 12) (- left width 12)]))
        y (cond side (/ (- (+ top bottom) height) 2)
                (<= (+ below height) canvas-height) below
                :else above)
        style {:left (or side (max gap (min (- (/ (+ left right) 2) (/ width 2)) edge)))
               :top (max gap (min y (- canvas-height height gap)))}]
    (if (seq obstacles)
      (clear-inline-controls size (assoc style :max-height height) [width height] target
                             (mapv to-screen obstacles) {:minimum-height height :top-positioned? true :gap gap})
      style)))

(defonce ^:private selection-ink-layout-cache (js/WeakMap.))

(defn- selection-ink-layout [{:keys [size view] :as state} document bounds grips sizes]
  (let [layout [size view bounds grips sizes]
        [previous result] (.get selection-ink-layout-cache document)]
    (if (= previous layout)
      result
      (let [screen (partial screen-ink-box view)
            ink (mapv screen (into (formatting-ink document) grips))
            target (screen bounds)
            result (some (fn [[width height gap row?]]
                           (let [preferred (assoc (floating-tools-style state bounds width height true nil gap)
                                                  :max-height height)
                                 position (clear-inline-controls size preferred [width height] target ink
                                            {:minimum-height height :top-positioned? true :gap gap :search-gaps? true})]
                             (when (:max-width position)
                               {:style position :height height :row? row?})))
                         sizes)]
        (.set selection-ink-layout-cache document [layout result])
        result))))

(defn bridge-controls [{:keys [app-state svg-element]} state docked?]
  (let [{:keys [start end result]} (:bridge state)
        elements (editor/bridge-elements state)
        length (count elements)
        index (:bridge-index state)
        active-element (if (some? index) (get elements index)
                           (when (apply = elements) (first elements)))
        document (if (and start end) (or (:document result) (editor/document state)) (editor/document state))
        atoms (cond (and start end) (into [start end] (:atoms result))
                    start [start]
                    :else (keys (:nodes document)))
        bounds (drawing/bounds document atoms (when-not start (keys (:objects document))))
        style (when-not docked?
                (if bounds
                  (floating-tools-style state bounds (if (> length 1) 312 225)
                                        42 false (inline-control-boxes document nil))
                  {:left 6 :top 6}))
        change! (fn [property value]
                  (swap! app-state editor/bridge-option property value)
                  (events/focus-canvas! @svg-element))]
    [:div.bridge-tools {:class (if docked? "docked-bridge-tools" "inline-text-tools caption-tools")
                        :role "group" :aria-label "Bridge options" :style style}
     [:div.caption-controls
      [:label [:span "Atoms"]
       [:select.bridge-count {:aria-label "New atoms" :title "Number of new atoms" :value length
                 :on-change #(change! :bridge-length (js/parseInt (.. % -target -value)))}
        (for [n (range 1 (inc bridges/max-atoms))] ^{:key n} [:option {:value n} n])]]
      (when (> length 1)
        [:select.bridge-position {:aria-label "Bridge atom position" :title "Choose an atom to change, counted from the first bridgehead"
                  :value (if (some? index) (inc index) "all")
                  :on-change #(let [choice (.. % -target -value)]
                                (change! :bridge-index (when-not (= "all" choice) (dec (js/parseInt choice)))))}
         [:option {:value "all"} "All"]
         (for [[i element] (map-indexed vector elements)]
           ^{:key i} [:option {:value (inc i)} (str (inc i) " · " (name element))])])
      [:select.bridge-element {:aria-label "Bridge element" :title "Bridge element" :value (if active-element (name active-element) "mixed")
                :on-change #(change! :bridge-element (keyword (.. % -target -value)))}
       (when-not active-element [:option {:value "mixed" :disabled true} "Mixed"])
       (for [element bridges/brush-elements] ^{:key element} [:option {:value (name element)} (name element)])]
      [:button {:type "button" :aria-label "Flip bridge" :title "Flip bridge" :aria-pressed (boolean (:bridge-flip? state))
                :on-click #(change! :bridge-flip? (not (:bridge-flip? state)))}
       [tool-icons/icon :reverse-fusion]]
      (when start
        [:button {:type "button" :aria-label "Reset ends" :title "Reset ends"
                  :on-click #(do (swap! app-state assoc :bridge {} :hover nil :message nil) (events/focus-canvas! @svg-element))}
         [tool-icons/icon :reset]])
      [:button {:type "button" :aria-label "Place bridge" :title "Place bridge (Enter)"
                :disabled (or (some? (:gesture state)) (nil? (:document result)))
                :on-click #(do (swap! app-state editor/place-bridge) (events/focus-canvas! @svg-element))}
       [tool-icons/icon :apply]]]]))

(defn- charge-notation-control [session document ids]
  (when (seq ids)
    (let [circled? (every? #(annotations/circled-charge? (get-in document [:nodes %])) ids)]
      [:div.caption-controls {:role "group" :aria-label "Charge notation"}
       [toolbar-button session [tool-icons/icon :circle-charge] nil circled? editor/toggle-charge-notation
        {:description "Circled formal charge"
         :title (if circled? "Use plain formal charges" "Use circled formal charges")}]])))

(defn- placement-controls [{:keys [app-state svg-element] :as session} state]
  (let [{:keys [snap? branch relocate matched? reverse-fusion? share-atom? placement-bounds] :as template} (:template state)
        importing? (editor/import-placement? state)
        preview (:template-preview state)
        join? (and snap? (not (:condition-drop preview)))
        canvas-width (first (:size state))
        {:keys [width height compact?]} (editor/placement-controls-size state)
        style (when placement-bounds
                (assoc (floating-tools-style state placement-bounds width height compact?
                                             (inline-control-boxes (editor/document state) nil))
                       :max-width (min width (- canvas-width 12))))]
    (when (or importing? join?)
      [:div.inline-text-tools.canvas-options
       {:class (str (when importing? "import-placement-tools") (when compact? " compact-placement-tools"))
        :role "toolbar" :aria-label "Placement options" :style style
        :on-key-down inline-toolbar-navigation!
        :on-mouse-down (when importing? focus-pressed-button!)}
       [:div.tool-controls
        (when importing?
          [:<>
           ;; On touch the displayed position stays put while reaching for Place.
           [:button.touch-place-import
            {:type "button" :aria-label "Place import" :title "Place import (Enter)"
             :aria-keyshortcuts "Enter"
             :disabled (or (nil? (:template-point state)) (some? (:error preview)))
             :on-click #(do (swap! app-state editor/place-template nil) (events/focus-canvas! @svg-element))}
            (adaptive-label "Place" [tool-icons/icon :apply])]
           [:button {:type "button" :aria-label "Cancel import" :title "Cancel import (Esc)"
                     :aria-keyshortcuts "Escape"
                     :on-click #(do (swap! app-state editor/disarm-template) (events/focus-canvas! @svg-element))}
            [tool-icons/icon :cancel]]])
        (when importing?
          [toolbar-button session "Match style" nil matched? editor/toggle-import-style
           {:description "Match drawing style" :icon :stroke-width
            :title (if matched? "Restore source style (Shift-M)" "Match drawing style (Shift-M)")}])
        (when importing?
          [toolbar-button session [tool-icons/icon :fit-drawing] nil false editor/fit-import
           {:description "Fit import preview" :title "Fit import preview (Shift-F)"}])
        (when join?
          (if branch
            [toolbar-button session (if relocate "Cancel move" "Done copying") "Esc" false editor/disarm-template]
            [:<>
             [toolbar-button session (if importing? "Join site…" "Choose join site…") nil false
              #(assoc-in % [:template :site-picker?] true) {:description "Choose join site…" :icon :follow-molecules}]
             (when (editor/template-fusion-available? template)
               [toolbar-button session [tool-icons/icon :reverse-fusion] "X" reverse-fusion?
                editor/reverse-template-fusion {:description "Reverse fusion"}])
             (when (editor/template-share-available? template)
               [toolbar-button session "Share atom" nil share-atom?
                editor/toggle-template-sharing {:title "Share matching terminal atoms at the join" :icon :overlap}])]))]])))

(defn- selection-edit [{:keys [app-state]} label text icon action & [shortcut]]
  [:button {:type "button" :aria-label label :title (str label " · " (or shortcut text))
            :aria-keyshortcuts shortcut :aria-description text :on-click #(swap! app-state action)}
   (tool-icons/icon icon) [:span.selection-action-label text]])

(defn- abbreviation-menu [{:keys [app-state svg-element]} document ids target style]
  (let [atom (when (= :nodes (first target)) (second target))
        node (get-in document [:nodes atom])
        expand-label (if (next ids) (str "Expand " (count ids) " abbreviations") "Expand abbreviation")
        actions (cond-> [[expand-label #(editor/expand-abbreviations %) "E"]]
                  (:abbreviation node)
                  (conj ["Rename abbreviation…"
                         #(editor/begin-atom-edit (assoc % :hover target) (:pos node) true)])
                  (abbreviations/replaceable? document atom)
                  (conj ["Replace group…" #(editor/begin-group-replacement % atom)]))]
    [command-menu/menu
     {:class "toolbox-menu selection-abbreviation-menu"
      :label "Abbreviation"
      :trigger [:<> (tool-icons/icon :abbreviation) [:span.selection-action-label "Abbreviation"]]
      :nested? true
      :panel {:class "toolbox-popover" :style style :on-mouse-down focus-pressed-button!}}
     (for [[label action shortcut] actions]
       ^{:key label}
       [:button {:type "button" :role "menuitem" :tab-index -1
                 :title (when shortcut (str label " · " shortcut)) :aria-keyshortcuts shortcut
                 :on-click (fn [event]
                             (command-menu/close! (.closest (.-currentTarget event) "details"))
                             (swap! app-state action)
                             (when-not (:atom-edit @app-state) (events/focus-canvas! @svg-element)))}
        label])]))

(defn- stereo-label-name [items]
  (case (set (map first items))
    #{:nodes} "R/S labels"
    #{:bonds} "E/Z labels"
    "R/S and E/Z labels"))

(defn- stereo-menu [{:keys [app-state svg-element] :as session} document {:keys [centres groups labels]} style]
  (let [n (count centres)
        shown (filter #(get-in document (conj % :cip-label)) labels)
        hidden (remove #(get-in document (conj % :cip-label)) labels)
        actions (cond-> []
                  (pos? n)
                  (conj [(if (= n 1) "Invert stereocentre…" (str "Invert " n " stereocentres…"))
                         #(preview-stereocentres! session centres :invert) "Shift+I"]
                        [(if (= n 1) "Mark stereocentre unknown…" (str "Mark " n " stereocentres unknown…"))
                         #(preview-stereocentres! session centres :unknown)])
                  (seq groups)
                  (conj ["Groups and markers…" #(swap! app-state editor/begin-stereo-edit groups) "Alt+S"])
                  (seq hidden)
                  (conj [(str "Show " (stereo-label-name hidden)) #(set-cip-visibility! session hidden true)])
                  (seq shown)
                  (conj [(str "Hide " (stereo-label-name shown)) #(set-cip-visibility! session shown false)]))]
    [command-menu/menu
     {:class "toolbox-menu selection-stereo-menu"
      :label "Stereo"
      :trigger [:<> (tool-icons/icon :stereo) [:span.selection-action-label "Stereo"]]
      :nested? true
      :panel {:class "toolbox-popover" :style style :on-mouse-down focus-pressed-button!}}
     (for [[label action shortcut] actions]
       ^{:key label}
       [:button {:type "button" :role "menuitem" :tab-index -1
                 :title (when shortcut (str label " · " shortcut)) :aria-keyshortcuts shortcut
                 :on-click (fn [event]
                             (command-menu/close! (.closest (.-currentTarget event) "details"))
                             (action)
                             (when-not (:stereo-edit @app-state) (events/focus-canvas! @svg-element)))}
        label])]))

(defn- position-ring-drawer! [preferred-width protected ^js menu]
  (let [bar (.closest menu ".selection-toolbar")
        bar-style (.-style bar)
        _ (when-let [options (.querySelector bar ".selection-arrange-menu[open]")]
            (set! (.-open options) false))
        _ (.removeProperty bar-style "--ring-drawer-shift-y")
        pane (.getBoundingClientRect (.closest bar ".canvas-wrap"))
        toolbar (.getBoundingClientRect bar)
        trigger (.getBoundingClientRect (.-firstElementChild menu))
        panel (.-lastElementChild menu)
        style (.-style panel)
        inset 6
        ;; The panel covers the toolbar's border along the shared edge.
        seam 1
        left (+ (.-left pane) inset)
        right (- (.-right pane) inset)
        top (+ (.-top pane) inset)
        bottom (- (.-bottom pane) inset)
        left-edge (+ (.-left toolbar) seam)
        right-edge (- (.-right toolbar) seam)
        upper-edge (+ (.-top toolbar) seam)
        lower-edge (- (.-bottom toolbar) seam)
        left-room (- left-edge left)
        right-room (- right right-edge)
        wide (min preferred-width (- right left))
        _ (set! (.-maxHeight style) "none")
        candidates
        (for [width (distinct (cons wide (filter #(>= % 42) [(min wide left-room) (min wide right-room)])))
              :let [_ (set! (.-width style) (str width "px"))
                    height (.-offsetHeight panel)
                    x (max left (min (.-left trigger) (- right width)))
                    y (max top (min (.-top trigger) (- bottom height)))
                    ;; If the sole side slot covers the ring, check whether the
                    ;; drawer and toolbar fit vertically with a small nudge.
                    top-y (inc (.-top pane))
                    bottom-y (- (.-bottom pane) height 1)
                    down (max 0 (- (+ top-y height) upper-edge))
                    up (min 0 (- bottom-y lower-edge))]
              [side x y room distance shift]
              [["right" right-edge y (- bottom y) (- right-edge (.-right trigger)) 0]
               ["left" (- left-edge width) y (- bottom y) (- (.-left trigger) left-edge) 0]
               ["bottom" x lower-edge (- bottom lower-edge) (- lower-edge (.-bottom trigger)) 0]
               ["top" x (max top (- upper-edge height)) (- upper-edge top) (- (.-top trigger) upper-edge) 0]
               ["bottom" x (+ lower-edge up) height (- lower-edge (.-bottom trigger)) up]
               ["top" x (- (+ upper-edge down) height) height (- (.-top trigger) upper-edge) down]]
              :when (and (pos? room) (>= x left) (<= (+ x width) right)
                         (or (zero? shift)
                             (and (<= (abs shift) 18)
                                  (<= (inc (.-top pane)) (+ (.-top toolbar) shift))
                                  (<= (+ (.-bottom toolbar) shift) (dec (.-bottom pane))))))
              :let [visible (min height room)
                    artwork-x (- x (.-left pane))
                    artwork-y (- y (.-top pane))
                    covered? (and protected (v/boxes-intersect? protected
                                                   [artwork-x artwork-y (+ artwork-x width) (+ artwork-y visible)]))]]
          {:side side :x x :y y :width width :room room :shift shift
           :rank [(- height visible) (if covered? 1 0) (abs shift) distance (- width)]})]
    (when-let [{:keys [x y width room side shift]} (first (sort-by :rank candidates))]
      (.setProperty bar-style "--ring-drawer-shift-y" (str shift "px"))
      (.setAttribute panel "data-side" side)
      (set! (.-left style) (str (- x (.-left toolbar) (.-clientLeft bar)) "px"))
      (set! (.-top style) (str (- y (.-top toolbar) (.-clientTop bar) shift) "px"))
      (set! (.-right style) "auto")
      (set! (.-width style) (str width "px"))
      (set! (.-maxHeight style) (str room "px")))))

(defn- selection-ring-menu [session commands protected]
  [command-menu/menu
   {:class "toolbox-menu selection-ring-menu"
    :label "Selected ring options"
    :trigger [:<> (tool-icons/icon :benzene) [:span.selection-action-label "Ring"]]
    :nested? true
    :position! (partial position-ring-drawer! (+ 10 (* 32 (count commands))) protected)
    :panel {:class "toolbox-popover selection-ring-drawer" :on-mouse-down focus-pressed-button!}}
   (selection-menu-actions session commands)])

(defn- selection-appearance-menu [session label icon style row? options & [position!]]
  [command-menu/menu
   {:class "toolbox-menu"
    :label label
    :trigger (when icon [:<> (tool-icons/icon icon) [:span.selection-action-label label]])
    :nested? true
    :position! position!
    :panel {:class (if row? "toolbox-popover bracket-mark-commands" "toolbox-popover")
            :style style :on-mouse-down focus-pressed-button!}}
   (selection-menu-actions session options)])

(defonce ^:private text-sample-counts (js/WeakMap.))

(defn- selected-text-counts [document selected]
  (let [[previous counts] (.get text-sample-counts document)]
    (if (= previous selected)
      counts
      (let [counts (frequencies (map first (editor/text-size-targets document selected)))]
        (.set text-sample-counts document [selected counts])
        counts))))

(defn- shape-style-menu [{:keys [app-state] :as session} document items style]
  [selection-appearance-menu session "Shape style" :rectangle style false
   (for [[flag on off] [[:filled? "Fill shape" "Remove fill"]
                        [:dashed? "Use dashed outline" "Use solid outline"]
                        [:doubled? "Use double outline" "Use single outline"]
                        [:bold? "Use bold outline" "Use regular outline"]]
         :let [eligible (filter #(shapes/appearance-option? (get-in document %) flag) items)]
         :when (seq eligible)
         :let [enabled? (every? #(get-in document (conj % flag)) eligible)
               n (count eligible)
               label (if enabled? off on)
               label (if (next items) (str label " · " n (if (= n 1) " shape" " shapes")) label)]]
     [label #(swap! app-state editor/set-shape-style eligible flag (not enabled?))])])

(defn- bracket-mark-menu [{:keys [app-state] :as session} document ids style]
  (let [daggers? (every? #(get-in document [:objects % :transition-state?]) ids)]
    [selection-appearance-menu session "Bracket marks" :square-brackets style true
     (for [[brush label shortcut] bracket-annotation-presets]
       [(if (= :double-dagger brush)
          (if daggers? "Remove transition-state double dagger" "Add transition-state double dagger")
          label)
        #(swap! app-state editor/annotate-selected-brackets brush) shortcut brush])]))

(defn- saturated-carbon? [document id]
  (let [{:keys [elem charge radical valence hydrogen-count] :or {elem :C charge 0 radical 0}
         :as atom} (get-in document [:nodes id])
        bonds (m/incident-bonds document id)
        degree (count bonds)]
    (and (= :C elem) (atoms/simple-label? atom)
         (zero? charge) (zero? radical) (nil? valence)
         (<= degree 4) (or (nil? hydrogen-count) (= 4 (+ degree hydrogen-count)))
         (every? #(and (= 1 (:order % 1)) (not (:query-order %)) (not (m/dative-bond? %))) bonds))))

(defn- selected-ring-commands [{:keys [app-state] :as session} document ring]
  (let [circle (circle-style/site document ring)
        visible? (or circle
                     (some (fn [{:keys [seams boundary]}]
                             (every? (into seams boundary) ring))
                           (mapcat :systems (m/current-aromatic document))))
        chair-bond (chairs/ring-bond document ring)]
    (cond-> []
      (or visible? (not-any? (partial saturated-carbon? document) ring))
      (conj [(if visible? "Use alternating bonds" "Show aromatic circles")
             #(depict-aromatic! session (if visible? :bonds :circle) ring) "M"
             (if visible? :benzene :aromatic-circle)])
      circle
      (conj ["Circle settings…" #(swap! app-state editor/begin-circle-edit ring) "Shift+Enter over the ring" :circle-radius])
      chair-bond
      (conj ["Draw as chair…" #(draw-as-chair! session chair-bond) nil :chair]))))

(defn- fit-selection-toolbar! [node]
  (when node
    (let [style (.-style node)]
      (.removeProperty style "--selection-action-width")
      (let [row (.-firstElementChild node)
            buttons (map #(if (.matches % ".selection-arrange-menu") (.-firstElementChild %) %)
                         (array-seq (.-children row)))
            right (reduce (fn [edge child] (max edge (+ (.-offsetLeft child) (.-offsetWidth child)))) 0 buttons)
            computed (js/getComputedStyle node)
            spare (- (.-clientWidth node) right (js/parseFloat (.-paddingRight computed)) 1)]
        (when (pos? spare)
          (.setProperty style "--selection-action-width" (str (- (.-offsetWidth node) spare) "px")))
        (+ (.-offsetHeight row)
           (js/parseFloat (.-paddingTop computed)) (js/parseFloat (.-paddingBottom computed))
           (js/parseFloat (.-borderTopWidth computed)) (js/parseFloat (.-borderBottomWidth computed)))))))

(defn- selection-toolbar [attrs layout report-height! controls]
  (r/with-let [fit (volatile! nil)]
    (when (not= layout (first @fit))
      ;; Changing the ref makes React fit the current rows before paint.
      (vreset! fit [layout (fn [node]
                            (when (and node (not (.querySelector node ".selection-arrange-menu[open]")))
                              (when-let [height (fit-selection-toolbar! node)]
                                (when report-height! (report-height! height)))))]))
    [:div (assoc attrs :ref (second @fit)
                 :on-click (fn [event]
                             (let [target (.-target event)]
                               ;; The sibling command receives its click before the toolbar contracts.
                               (when (and (.closest target "button, summary") (not (.closest target ".selection-arrange-menu")))
                                 (when-let [menu (.querySelector (.-currentTarget event) ".selection-arrange-menu[open]")]
                                   (set! (.-open menu) false))))))
     controls]))

(defn- unlink-selection-commands [app-state document selection]
  (let [links (editor/selected-reaction-attachments document selection)]
    (for [[kind single plural] [[:conditions "condition" "conditions"]
                                [:reagents "reagent" "reagents"]
                                [:pluses "plus sign" "plus signs"]]
          :let [attachments (get links kind)]
          :when (seq attachments)
          :let [amount (if (= :pluses kind) (count attachments)
                           (count (into #{} (map :entry) attachments)))
                steps (when (and (= :pluses kind) (= 1 amount))
                        (count (reactions/plus-links document (first attachments))))
                label (cond
                        (> amount 1) (str "Unlink " amount " " plural)
                        (and steps (> steps 1)) (str "Unlink plus sign from " steps " steps")
                        :else (str "Unlink " single))]]
      [label #(swap! app-state editor/unlink-selected-reaction-artwork kind)
       "Keep the selected artwork in place"])))

(defn- selected-reaction-commands [{:keys [app-state]} document selected arrows selecting?]
  (let [linked? (some #(reactions/linked-step document %) arrows)
        linkable (when (and (seq arrows) (not linked?))
                   (filter #(reaction-edit/linkable-arrow? document %)
                           (reaction-edit/step-arrows document selected)))
        [_ steps] (reaction-edit/selected-scheme document selected)
        edit! #(swap! app-state (fn [state]
                                  (editor/begin-reaction (dissoc state :hover :ring-interior-hover) true)))]
    (cond-> []
      (or linked? (seq linkable))
      (conj [(cond linked? "Edit reaction steps…"
                   (next linkable) "Link reaction steps…"
                   :else "Link reaction step…")
             edit! (if linked? "R" "Review suggested molecules and conditions")])
      (seq steps)
      (conj [(if (next steps) (str "Arrange " (count steps) " steps…") "Arrange reaction…")
             #(swap! app-state editor/begin-reaction-layout) "Shift+L"])
      (extension/extendable-selection? document selected)
      (conj ["Extend reaction…" #(swap! app-state editor/begin-extension) "Alt+R"])
      selecting?
      (into (unlink-selection-commands app-state document selected)))))

(defn- selection-actions [{:keys [app-state] :as session} state document]
  (let [measured-toolbar (r/with-let [height (r/atom nil)] height)
        selected (:selection state)
        selecting? (#{:select :lasso} (:tool state))
        {:keys [symbol box]} (editor/selected-symbol state)
        selection (m/expand-selection document selected)
        inspection-atoms (when selecting? (not-empty (m/selection-nodes document selection)))
        atoms (when selecting? (into #{} (keep (fn [[kind id]] (when (= :nodes kind) id))) selection))
        bonds (when selecting? (m/bonds-in-selection document selection))
        stereo (when (or (seq atoms) (seq bonds))
                 (let [centres (m/inversion-targets document selected)
                       groups (editor/stereo-selection state)
                       labels (cip/selection-items document selection centres bonds)]
                   (when (or (seq centres) (seq groups) (seq labels))
                     {:centres centres :groups groups :labels labels})))
        captions (when selecting? (editor/caption-size-targets document selection))
        [arrow & more-arrows :as arrow-ids] (editor/selected-arrow-ids state)
        arrow-format? (and arrow (or selecting? (= :arrow (:tool state))))
        reaction-arrows (reaction-edit/selected-arrows document selected)
        reaction-commands (seq (selected-reaction-commands session document selected reaction-arrows selecting?))
        condition? (and (seq reaction-arrows) (= 1 (count selected))
                        (editor/condition-target document (first selected)))
        follow (when (seq reaction-arrows) (follow-molecules session state))
        fishhook (when (seq reaction-arrows) (fishhook-controls session state))
        reverse (when (and (seq reaction-arrows) (editor/reversible-arrow state))
                  [toolbar-button session [tool-icons/icon :reverse-arrow] nil false editor/reverse-arrow
                   {:description "Reverse arrow"}])
        arrow-controls (count (remove nil? [reverse fishhook follow]))
        ring (when selecting? (ring-fills/selected-face document atoms))
        ring-commands (when ring (seq (selected-ring-commands session document ring)))
        charge-ids (when selecting? (editor/charge-notation-targets state))
        target (when (and selecting? (= 1 (count selection))) (first selection))
        abbreviation-ids (when selecting? (seq (abbreviations/expandable-ids document selected)))
        abbreviation-target (when (= 1 (count selected)) (first selected))
        condense? (and selecting? (not abbreviation-ids) (editor/condensation-available? document selected))
        caption (or (first captions) (editor/caption-id document target))
        text-counts (when (and selecting? (seq selected)) (selected-text-counts document selected))
        formula (editor/math-id document target)
        graphic? (artwork/graphic? (get-in document target))
        chosen-objects (when selecting? (filter #(= :objects (first %)) (mapcat #(groups/leaves (:groups document) %) selected)))
        selected-shapes (filter #(= :shape (:kind (get-in document %))) chosen-objects)
        bracket-ids (seq (brackets/annotation-targets document chosen-objects))
        repeat-mode (when selecting? (repeat-units/selection-mode document selected))
        removable-repeats (count (when selecting? (repeat-units/removable-units document selection)))
        remove-repeat? (pos? removable-repeats)
        arrange? (and selecting? (seq selected))
        colour-items (when arrange? (not-empty (selection-colour-items document selection)))
        partial-colour? (and colour-items (not (every? colour-items selection)))
        edits (cond-> []
                (seq atoms)
                (conj ["Atom label" (if (next atoms) (str (count atoms) " atoms") "Atom label") :edit
                       (if (next atoms)
                         #(editor/begin-atom-labels % atoms)
                         (let [id (first atoms) pos (get-in document [:nodes id :pos])]
                           #(-> (editor/begin-atom-edit (assoc % :hover [:nodes id]) pos)
                                (assoc-in [:atom-edit :selection] selected))))])
                (seq bonds)
                (conj ["Bond formatting" (if (next bonds) (str (count bonds) " bonds") "Bond") :bond
                       (if (next bonds)
                         #(editor/begin-selected-bond-edit % bonds)
                         #(-> (editor/begin-bond-edit % (first bonds))
                              (assoc-in [:bond-edit :selection] selected)))])
                caption
                (conj ["Caption text" (if (next captions) (str (count captions) " captions") "Text") :text
                       (if (next captions)
                         editor/begin-caption-format
                         #(-> (editor/begin-caption % nil caption)
                              (assoc-in [:text-edit :selection] selected)))])
                arrow-format?
                (conj ["Arrow formatting" (if more-arrows (str (count arrow-ids) " arrows") "Arrow") :reaction-arrow
                       (if more-arrows editor/begin-selected-arrow-edit #(editor/begin-arrow-edit % arrow))])
                condition?
                (conj ["Add condition…" "Add condition" :above-arrow editor/begin-selected-condition "T"])
                formula (conj ["Edit formula" "Formula" :math #(editor/begin-math-edit % nil formula)])
                graphic? (conj ["Size artwork" "Size" :rectangle #(editor/begin-artwork-size % target)])
                repeat-mode
                (conj [(if (= :edit repeat-mode) "Edit repeat unit" "Create repeat unit")
                       "Repeat unit" :repeat-unit editor/begin-repeat "Shift+P"])
                condense? (conj ["Condense fragment…" "Condense" :abbreviation editor/begin-condensation "Shift+E"])
                ring (conj ["Ring fill" "Fill" :ring-fill #(editor/begin-ring-fill-edit % ring)]))]
    (when (or symbol (and selecting? (seq selected)) arrow-format? (seq reaction-arrows) reaction-commands)
      (let [bounds (if box (apply into box) (arrange/bounds document selected))
            [canvas-width canvas-height] (:size state)
            edit-count (+ (count edits) (if remove-repeat? 1 0))
            estimated-width (+ 26 (* 82 (count edits)) (if remove-repeat? 124 0) (if condition? 36 0)
                               (if arrange? 74 0) (if colour-items 74 0) (if abbreviation-ids 112 0) (if stereo 70 0)
                               (if (seq selected-shapes) 96 0) (if bracket-ids 104 0)
                               (if ring-commands 68 0)
                               (if reaction-commands 86 0) (* 29 arrow-controls)
                               (cond (= :lone-pair symbol) 136 symbol 62 :else 0))
            arrow-tool? (= :arrow (:tool state))
            labelled-limit (cond arrow-tool? estimated-width ring-commands 265 :else 326)
            action-count (+ edit-count (if arrange? 1 0) (if colour-items 1 0) (if stereo 1 0) (if symbol 1 0)
                            (if (= :lone-pair symbol) 1 0)
                            arrow-controls (if reaction-commands 1 0)
                            (count (filter seq [abbreviation-ids selected-shapes bracket-ids charge-ids])))
            short? (and (< canvas-width 400) (< canvas-height 132))
            compact-pane? (or short? (and (< (- canvas-width 12) labelled-limit)
                                          (or arrow-tool? (> action-count 6))))
            ;; Compact buttons use 24 px plus a 2 px gap.
            compact-controls (+ action-count (if ring-commands 1 0))
            row-chrome 6
            slot-width 26
            icon-width (+ row-chrome (* slot-width compact-controls))
            compact-width (min (- canvas-width 12)
                               (if arrow-tool? icon-width
                                 (max (if ring-commands 106 88)
                                      (+ row-chrome (* slot-width (js/Math.ceil (/ compact-controls 2)))))))
            slots-per-row (max 1 (js/Math.floor (/ (- compact-width row-chrome) slot-width)))
            compact-rows (max 1 (js/Math.ceil (/ compact-controls slots-per-row)))
            regular-compact-height (+ 10 (* 29 compact-rows))
            ;; Leave at least 24 px per action and trim padding when two
            ;; regular rows would exceed the drawing area's height.
            shallow? (and compact-pane? (< canvas-height (+ regular-compact-height 12)))
            compact-gap (if shallow? 2 6)
            compact-height (if shallow? (+ 2 (* 26 compact-rows)) regular-compact-height)
            width (min (if compact-pane? compact-width labelled-limit) estimated-width (- canvas-width 12))
            estimated-height (if compact-pane? compact-height (if (> estimated-width width) 68 38))
            layout [document selected symbol canvas-width width]
            measured-height (when (= layout (first @measured-toolbar)) (second @measured-toolbar))
            height (max estimated-height (or measured-height 0))
            zoom (get-in state [:view :zoom])
            grip-radius (/ (+ editor/transform-grip-half-size 2) zoom)
            grip-box [(- grip-radius) (- grip-radius) grip-radius grip-radius]
            arrow-object (get-in document [:objects arrow])
            equilibrium-grips (when (and (not more-arrows) (= :equilibrium (:arrow-type arrow-object)))
                                (editor/arrow-handles document arrow-object zoom))
            equilibrium-boxes (mapv (fn [{:keys [key point]}]
                                      (let [r (/ (arrows/handle-radius key) zoom)]
                                        (v/offset-box [(- r) (- r) r r] point))) equilibrium-grips)
            frame-handles (:handles (editor/selection-frame state))
            grips (into equilibrium-boxes (map #(v/offset-box grip-box (:point %))) frame-handles)
            obstacles (into (inline-control-boxes document nil) grips)
            face-centre (when ring
                          (let [centre (v/box-center (v/points-box (ring-fills/points document ring)))
                                r (/ 4 zoom)]
                            (v/offset-box [(- r) (- r) r r] centre)))
            position (floating-tools-style state bounds width height compact-pane? obstacles compact-gap)
            ;; When the whole face cannot be spared, leave its centre reachable.
            position (if-let [side (when (and compact-pane? (nil? (:max-width position)))
                                     (side-of-face canvas-width width (some->> face-centre (screen-ink-box (:view state)))))]
                       (assoc position :left side)
                       position)
            ;; A repeat selection keeps its removal label when a mixed
            ;; text-and-icon row can fit without covering the drawing.
            removal-width (+ icon-width (if short? 34 40) (if (> removable-repeats 1) 16 0))
            removal-height (if short? 28 38)
            labelled-removal (when (and remove-repeat?
                                        (or compact-pane? (nil? (:max-width position)))
                                        (<= removal-width (- canvas-width 12)))
                               (selection-ink-layout state document bounds grips
                                                     [[removal-width removal-height (if short? 1 6) true]]))
            ;; Keep the canvas handles reachable when a shallow pane has room for controls only beside the arrow.
            stack-width 74
            stack-height (+ 2 (* 26 (js/Math.ceil (/ compact-controls 3))))
            stacked-position (when (and short? (seq equilibrium-boxes) (nil? (:max-width position)))
                               (let [candidate (floating-tools-style state bounds stack-width stack-height true equilibrium-boxes 2)]
                                 (when (:max-width candidate) candidate)))
            ;; A narrow bar can fit between molecules or beside a grip when the labelled row cannot.
            narrow-position (when (and arrange? (not labelled-removal) (not compact-pane?) (nil? (:max-width position)))
                              (floating-tools-style state bounds compact-width compact-height true obstacles))
            narrow? (some? (:max-width narrow-position))
            ;; A single row can fit above a crowded drawing when two rows can only overlap it.
            icon-height (cond shallow? 28 face-centre 36 :else 38)
            icon-candidate (when (and (not (or labelled-removal narrow?)) (nil? (:max-width position))
                                      (<= icon-width (- canvas-width 12)))
                             (floating-tools-style state bounds icon-width icon-height true obstacles (if face-centre 2 compact-gap)))
            ;; Use the canvas edge when a full row fits in the remaining
            ;; space only without the usual clearance around it.
            tight-icon-height 28
            tight-icon-position (when (and short? icon-candidate (nil? (:max-width icon-candidate)))
                                  (let [radius (/ editor/arrow-touch-handle-radius zoom)
                                        touch-targets (map (fn [{:keys [point]}] (v/segment-box [point point] radius))
                                                           equilibrium-grips)
                                        candidate (floating-tools-style state bounds icon-width tight-icon-height true
                                                                        (into obstacles touch-targets) 0)]
                                    (when (:max-width candidate) candidate)))
            ;; A molecule's bounds include open space between its branches.
            ;; Use the individual strokes before giving up and covering artwork.
            ink-layout (when (and icon-candidate (nil? (:max-width icon-candidate)) (nil? stacked-position))
                         (selection-ink-layout state document bounds (cond-> grips face-centre (conj face-centre))
                           (cond-> [[icon-width icon-height compact-gap true]]
                             short? (conj [icon-width tight-icon-height 2 true])
                             (and short? (nil? tight-icon-position)) (conj [compact-width compact-height 2 false]))))
            ;; If both layouts touch the drawing, a single row leaves more of
            ;; a shallow pane visible. Keep the dedicated ring and arrow layouts.
            short-row? (and short? (next selected) (not face-centre)
                            (empty? equilibrium-boxes) (> icon-width compact-width))
            icon-position (if ink-layout
                            (when (:row? ink-layout) (:style ink-layout))
                            (or tight-icon-position
                                (when (or (:max-width icon-candidate) short-row? (and measured-height (not compact-pane?)))
                                  icon-candidate)))
            ;; When the ink cannot all be cleared, keep the adjacent ring faces
            ;; and the visible parts of the frame handles available to the pointer.
            face-height (if shallow? compact-height 64)
            face-position (when (and compact-pane? face-centre (nil? (:max-width position)) (nil? icon-position))
                            (let [r (/ 4 zoom)
                                  centre-box [(- r) (- r) r r]
                                  targets (into equilibrium-boxes
                                                (map #(v/offset-box centre-box %))
                                                (concat (ring-fills/face-centres document) (map :point frame-handles)))
                                  candidate (floating-tools-style state face-centre width face-height true targets 2)]
                              (when (:max-width candidate) candidate)))
            icon-row? (some? icon-position)
            compact? (or compact-pane? labelled-removal narrow? icon-row? (some? ink-layout))
            shallow? (or shallow? (and labelled-removal short?) (= tight-icon-height (:height ink-layout))
                         (and (nil? ink-layout) (some? tight-icon-position)))
            stacked? (and stacked-position (not icon-row?))
            position (or (:style labelled-removal) (:style ink-layout) icon-position stacked-position face-position
                         (if narrow? narrow-position position))
            height (or (:height labelled-removal) (:height ink-layout)
                       (cond stacked? stack-height tight-icon-position tight-icon-height icon-row? icon-height
                             face-position face-height narrow? compact-height :else height))
            width (cond labelled-removal removal-width stacked? stack-width icon-row? icon-width compact? (min compact-width width)
                        :else (:max-width position width))
            {:keys [left top]} position
            toolbar [left top (+ left width) (+ top height)]
            menu-style (selection-popover-styles state document toolbar bounds obstacles grips face-centre)]
        [selection-toolbar
         {:role "toolbar" :aria-label "Selection actions" :on-key-down inline-toolbar-navigation!
          :class (str "inline-text-tools canvas-options selection-toolbar"
                      (when compact? " compact-selection-toolbar")
                      (when labelled-removal " labelled-repeat-removal")
                      (when shallow? " shallow-selection-toolbar")
                      (when stacked? " stacked-selection-toolbar"))
          :style (cond-> position compact? (assoc :max-width width :max-height height))}
         [layout width compact? shallow?]
         (when-not compact?
           (fn [actual-height]
             (when (and (> actual-height estimated-height)
                        (not= [layout actual-height] @measured-toolbar))
               (reset! measured-toolbar [layout actual-height]))))
         [:div.caption-controls
          (for [[label text icon action shortcut] edits]
            ^{:key label}
            [:<>
             [selection-edit session label text icon action shortcut]
             (when (and (= :ring-fill icon) ring-commands)
               [selection-ring-menu session ring-commands
                (screen-ink-box (:view state) (v/points-box (ring-fills/points document ring)))])])
          (when remove-repeat?
            (let [multiple? (> removable-repeats 1)]
              [toolbar-button session
               [:<> (when-not labelled-removal (tool-icons/icon :trash))
                [:span.selection-action-label.repeat-removal-label
                 (cond
                   labelled-removal (str "Remove" (when multiple? (str " " removable-repeats)))
                   multiple? (str "Remove " removable-repeats " repeats")
                   :else "Remove brackets")]]
               nil false editor/remove-selected-repeats
               {:description (if multiple? (str "Remove " removable-repeats " repeat units") "Remove repeat unit")
                :title "Remove repeat brackets and keep the atoms and bonds"}]))
          (when reaction-commands
            (let [width (if compact? 154 208)
                  height (+ 16 (* 31 (count reaction-commands)))
                  minimum (if (seq reaction-arrows) 68 96)]
              [selection-appearance-menu session "Reaction" :reaction-steps
               (menu-style width height compact? minimum) false reaction-commands
               (partial position-selection-popup! menu-style width height compact? minimum)]))
          reverse fishhook follow
          (when arrange?
            ^{:key (pr-str (sort selected))}
            [:<>
             (when stereo
               [stereo-menu session document stereo
                (menu-style (cond short? 124 compact? 158 :else 228)
                            (if compact? 174 153) short?)])
             (when abbreviation-ids
               [abbreviation-menu session document abbreviation-ids abbreviation-target
                (menu-style 178 110 short?)])
             (when (seq selected-shapes)
               [shape-style-menu session document selected-shapes (menu-style (if (next selected-shapes) 240 178) 146 short?)])
             (when bracket-ids
               [bracket-mark-menu session document bracket-ids (menu-style 106 44 short?)])
             (when colour-items
               [selection-colour-menu session state document colour-items partial-colour? menu-style compact?])])
          [charge-notation-control session document charge-ids]
          (when (= :lone-pair symbol)
            [toolbar-button session [:<> (tool-icons/icon :reset) [:span.selection-action-label "Auto position"]]
             nil false editor/reset-lone-pair-position
             {:description "Restore automatic position" :title "Restore automatic position of the selected lone pair"}])
          (when symbol
            [toolbar-button session [tool-icons/icon :eraser] nil false #(or (editor/delete-symbol %) %)
             {:description (str "Remove " (annotations/mark-name symbol)) :title "Remove the selected symbol (Delete)"}])
          (when arrange?
            ^{:key (str "options-" (pr-str (sort selected)))}
            [selection-options-menu session document selected
             {:inspection-atoms inspection-atoms :text-counts text-counts}])]]))))

(defn- hydrogen-replacement-note [replacements]
  (let [replaced (reduce + (vals replacements))]
    (when (pos? replaced)
      (str " · Replaces " replaced (if (= 1 replaced) " hydrogen" " hydrogens")))))

(defn- template-status [{:keys [gesture template-preview template template-point template-modifiers]}]
  (let [{:keys [attachment fusion shared-atom error side ring-collision free-template
                replaced-hydrogens condition-drop removed-maps?]} (or gesture template-preview)
        target (or (get-in gesture [:template-aim :target]) (:target template-preview))
        action (if gesture "Release to " "Click or press Enter to ")
        free-hint (when (:snap-after-drop? template) " · Alt places freely")]
    (cond
      error (str error (cond (and side (= :bonds (first target))) " · [ / ] switches side"
                             (and ring-collision (nil? target)) " · [ / ] rotates"))
      condition-drop (str action "place reagent " (name (:role condition-drop)) " the arrow · Alt places freely")
      attachment (str action (cond (:relocate template) "move the branch here"
                                   (:branch template) "copy the branch here"
                                   :else "attach")
                      (hydrogen-replacement-note replaced-hydrogens)
                      (when removed-maps? " · Clears incompatible atom maps") free-hint)
      fusion (str action "fuse · [ / ] switch side · X reverses fusion" free-hint)
      shared-atom (str action "share the atom" (hydrogen-replacement-note replaced-hydrogens) free-hint)
      (and template-point (:alt template-modifiers) (not (:branch template))) (str action "place freely")
      (or free-template (and (= :template (:mode gesture)) (nil? target) (:preview gesture)))
      (str action "place · [ / ] rotates · Esc cancels"))))

(def ^:private bracket-annotation-hint "+ / − adjusts bracket charge · Shift+G toggles ‡")

(defn- bracket-hint [state]
  (let [document (editor/document state)
        selected (:selection state)
        removable (when (and (seq selected) (nil? (:gesture state)))
                    (repeat-units/removable-units document (m/expand-selection document selected)))
        items (editor/active-selection state)
        bracket (some (fn [item]
                        (let [object (get-in document item)]
                          (when (= :bracket (:kind object)) object)))
                      items)]
    (cond
      (next removable) (str "Remove clears " (count removable) " repeat units")
      (seq removable) "Remove keeps the atoms and bonds"
      (and (seq (:bracket-peers bracket)) (= 1 (count items)))
      "Click to select brackets · Enter to edit"
      (and (:bracket-members bracket) (= 1 (count items)))
      (str "Enter edits the repeat unit · " bracket-annotation-hint)
      bracket bracket-annotation-hint)))

(defn tool-hint [state]
  (or (when (= :symbol-move (get-in state [:gesture :mode])) "Release to place · Esc cancels")
      (when (and (not (:gesture state))
                 (arrows/balance-handle? (second (editor/active-arrow-handle state))))
        "Drag inward to shorten this shaft · Drag back out to balance")
      (when (editor/selected-symbol state) "Arrow keys move · Shift for larger steps · Delete removes")
      (when-let [{:keys [symbol]} (editor/hover-symbol state)]
        (case (:tool state)
          :annotation "Drag to reposition · Use Select to remove a mark"
          :erase (when-not (:gesture state) (str "Click to erase the " (annotations/mark-name symbol)))
          (str "Drag to move the " (annotations/mark-name symbol) " · Delete to remove")))
      (when (and (#{:select :lasso} (:tool state)) (not (:gesture state))
                 (editor/selected-bonds-at? state (:hover state)))
        "1–3 change selected bond orders · Enter formats")
      (case (:tool state)
    :select (or (bracket-hint state)
                (when (and (seq (:selection state))
                           (not (editor/arrow-item? (editor/document state) (:hover state)))
                           (= :equilibrium (get-in (editor/document state) [:objects (editor/selected-arrow state) :arrow-type])))
                  "Drag a diamond to adjust shaft length · Drag the shaft to move")
                (when-let [{:keys [roles following?]} (editor/selected-following-step state)]
                  (if (= 1 (count roles))
                    (if following?
                      "Drag a molecule to move its arrow end · Drag the free end onto a molecule to link"
                      "Manual arrow placement · Drag the free end onto a molecule to link")
                    "Drag the shaft to move · Drag an end onto a molecule to reconnect"))
                (cond
                  (editor/selected-arrow state) "Drag the shaft to move · Use the centre handle to bend"
                  (and (= 1 (count (:selection state)))
                       (contains? (:selection state) [:objects (editor/selected-caption state)]))
                  "Drag the side handle to wrap text · Drag a corner to resize"
                  (and (seq (:selection state)) (nil? (:hover state)))
                  "Drag from blank space · Shift adds · Alt removes"
                  :else "Double-click an atom or bond to select its molecule · Enter to edit"))
    :lasso (or (bracket-hint state) "Drag around artwork · Shift adds · Alt removes")
    :bracket-annotation (case (:bracket-annotation-brush state)
                          :overall-plus "Click a bracket to increase its charge"
                          :overall-minus "Click a bracket to decrease its charge"
                          :double-dagger "Click a bracket to toggle its transition-state mark")
    :erase (cond
             (seq (get-in state [:gesture :erased])) "Release to erase · Esc cancels"
             (seq (get-in (editor/document state) [:objects (second (:hover state)) :bracket-peers]))
             "Click the bracket or label to erase the repeat unit"
             :else "Click an item or drag across several to erase · Esc to finish")
    :bond (let [properties (:bond-properties state)
                preview-error (get-in state [:bond-hover-preview :error])
                aimed-at (get-in state [:gesture :bond-target :kind])
                painted (count (get-in state [:gesture :painted-bonds]))
                [label] (first (filter #(= properties (second %)) brush-options))
                active-label (if (m/dative-bond? properties) label (str (or label "Single") " bond"))]
            (cond
              (= aimed-at :origin) "Release to cancel · Drag away to draw"
              (= aimed-at :existing) "Already connected · Click the stroke to apply the brush"
              (pos? painted)
              (str active-label " · Release to apply to " painted (if (= 1 painted) " bond" " bonds") " · Esc cancels")
              (= :bond (get-in state [:gesture :mode]))
              (str active-label " · Release to place · 1–3 changes order")
              preview-error preview-error
              (editor/brush-reversal (editor/document state) (:hover state) (:display properties))
              (if (m/dative-bond? properties) "Click to reverse the coordinate bond" "Click to reverse the wedge direction")
              (get-in state [:bond-hover-preview :existing?]) (str active-label " · Click to apply · Sweep to paint several")
              (= :bonds (first (:hover state))) "Click a bond, or sweep through its stroke and others"
              (m/dative-bond? properties) "Drag from the donor atom to the acceptor"
              (get-in state [:bond-hover-preview :free?]) (str active-label " · Click to place, or drag to aim")
              :else (str (or label "Single") " bond · Click an atom or drag")))
    :element (let [{:keys [changed blocked]} (:gesture state)
                   n (count changed)
                   element (name (:element-tool state))]
               (cond
                 (seq blocked) "Expand the abbreviation before painting its atoms"
                 (pos? n) (str element " · Release to change " n (if (= n 1) " atom" " atoms") " · Esc cancels")
                 :else (str element " · Click or sweep across atoms · Click blank space to add one")))
    :shape (let [shape (:shape-brush state)
                 [_ _ title] (first (filter #(= shape (first %)) shape-presets))]
             (if (brackets/shapes shape)
               (if (:gesture state) "Release to draw brackets"
                 (or (bracket-hint state) (str title " · Drag to enclose artwork")))
               (str title (if (:gesture state) " · Release to draw" " · Drag to draw")
                    (if (= shape :rectangle) " · Shift makes a square" " · Shift makes a circle")
                    " · Option/Alt draws from the centre")))
    :ring (let [{:keys [error mode link attachment target ring-drop-target replaced-hydrogens seam-count]}
                (or (:gesture state) (:ring-preview state))]
            (or error
                (str (if (= :ring mode)
                       (str (case (first (or ring-drop-target target))
                              :bonds (str "Release to fuse a " (:ring-size state 6) "-membered ring")
                              :nodes (if attachment "Release to link by a bond" "Release to share this atom")
                              (str (:ring-size state 6) "-membered ring · Release to place"
                                   (when-not target " · Drag onto a bond or atom to attach")))
                            (when ring-drop-target " · Alt keeps it free")
                            " · [ / ] resizes")
                       (case (first target)
                       :bonds (if seam-count (str "Click to close the ring along " seam-count " existing bonds")
                                "Click to fuse along this bond · Drag across it to choose the side")
                       :nodes (if link "Click to attach by a single bond · Drag to set direction"
                                "Click to share this atom · Drag to set the angle")
                       (str (:ring-size state 6) "-membered ring"
                            (when (:alternating state) " with alternating bonds")
                            " · Click to place or drag onto a bond or atom")))
                     (hydrogen-replacement-note replaced-hydrogens))))
    :bridge (let [{:keys [document link? error replaced-hydrogens]} (editor/bridge-preview state)
                  path (if link? "link" "bridge")]
              (str (cond
                     error error
                     (and (:gesture state) document) (str "Release to place the " path)
                     (get-in state [:bridge :end]) "Click a preview atom · C N O S changes it · Enter places"
                     (get-in state [:bridge :start]) "Point at the second atom · C N O S changes element"
                     :else "Click two atoms or drag between them · C N O S changes element")
                   (hydrogen-replacement-note replaced-hydrogens)))
    :ring-fill (let [{:keys [painted reached?] :as stroke} (:gesture state)
                     rings (count painted)
                     colour (editor/ring-fill-colour state)]
                 (cond
                   (editor/ring-fill-sampling? state)
                   (if (:ring-fill-target state)
                     (if stroke "Release to pick this fill" "Click to pick this fill")
                     "Point at a filled ring to pick its colour")
                   (pos? rings) (str rings (if (= rings 1) " ring" " rings") " · Release to apply · Esc cancels")
                   reached? "Drag through another face to change its fill"
                   stroke "Drag through ring interiors · Esc cancels"
                   :else (str (if colour "Click or drag to fill rings" "Click or drag to clear ring fills")
                              " · Alt-click to pick a fill")))
    :arrow (let [{:keys [dragged? preview reaction-source reaction-context reaction-link curve-error curve-rerouted-around]} (:gesture state)
                 pending (editor/pending-arrow state)
                 retro? (= :retrosynthetic (:arrow-style state))]
             (cond
               (:reaction-source pending)
               (if-let [link (or reaction-link (get-in state [:arrow-placement :reaction-link]))]
                 (or (:error link) "Click or Enter to link the step · Esc cancels")
                 (str (if retro? "Choose a precursor" "Choose a product") " · Esc cancels"))
               (and dragged? (nil? preview)) "Release to cancel · Drag away to draw"
               curve-error (str curve-error " · ⌘/Ctrl draws freely")
               curve-rerouted-around (str "Bent away from " curve-rerouted-around " · Release to place the arrow")
               (seq (get-in state [:gesture :curve-contacts])) "Release to place the arrow · ⌘/Ctrl frees the ends"
               pending
               (let [{:keys [returning-to-source? rerouted-around]} (:arrow-placement state)]
                 (cond returning-to-source? "Choose the highlighted tail to cancel"
                       rerouted-around (str "Bent away from " rerouted-around " · Choose the head to place")
                       :else "Choose head · Choose tail to cancel"))
               (:curve-start state) (str "Drag from this " (cond (= :electron (get-in state [:curve-start :mark :symbol])) "electron dot"
                                                               (get-in state [:curve-start :mark]) "lone pair"
                                                                (get-in state [:curve-start :atom]) "atom"
                                                                :else "bond")
                                          " or click to set the tail · ⌘/Ctrl draws freely")
               (and (not (:arrow-placement state))
                    (or (editor/arrow-item? (editor/document state) (:hover state)) (editor/selected-arrow state)))
               (if (seq (editor/selected-arrow-ids state))
                 "Drag the shaft to move · Use the centre handle to bend"
                 "Click to show arrow tools · Drag the shaft to move")
               (:error reaction-link) (str (:error reaction-link) " · Alt draws freely")
               (:partial? reaction-link) (str "Release to link the "
                                             (if (seq (get-in reaction-link [:roles :reactants])) "reactant" "product")
                                             " · Alt draws freely")
               (some #(seq (get-in reaction-link [:roles %])) [:above :below])
               "Release to link the step and its conditions · Alt draws freely"
               (seq (get-in reaction-link [:roles :pluses])) "Release to link the molecules and plus signs · Alt draws freely"
               reaction-link "Release to link this reaction step · Alt draws freely"
               (and reaction-context
                    (editor/curved-arrow-tool? state)
                    (get-in state [:pointer-modifiers :align])) "Drawing freely · Release ⌘/Ctrl to link molecules"
               (and reaction-context (get-in state [:pointer-modifiers :alt])) "Drawing freely · Release Alt to link molecules"
               reaction-source (if (editor/curved-arrow-tool? state)
                                 "Drag from this ring to link its end · Alt draws freely"
                                 "Drag from this molecule to link its end · Alt draws freely")
               (get-in state [:arrow-placement :reaction-source])
               (str (if retro? "Click this target, then a precursor" "Click to choose this reactant")
                    " · Drag to link in one gesture")
               (and (not (editor/curved-arrow-tool? state)) retro?)
               "Click or drag from target to precursor · Alt draws freely"
               (and (:arrow-placement state) (editor/curved-arrow-tool? state))
               (if (reactions/participant-arrow-types (:arrow-style state))
                 "Click for a free curve · Click inside a ring or Shift-click a bond to link"
                 "Click to place the curve · Drag to set its reach")
               (and (editor/curved-arrow-tool? state) (reactions/participant-arrow-types (:arrow-style state)))
               "Choose an atom, bond or lone pair for the tail · Choose inside a ring to link molecules"
               (editor/curved-arrow-tool? state) "Drag from tail to head · Point at an atom or bond to snap"
               (reactions/participant-arrow-types (:arrow-style state :normal))
               "Click blank space for a horizontal arrow · Click or drag between molecules to link"
               (#{:none :wavy} (:arrow-style state)) "Drag to draw a line"
               :else "Click for a horizontal arrow · Drag to aim · Alt frees the angle"))
    :plus (let [{:keys [error link]} (:plus-preview state)
                {:keys [role molecule]} link]
            (cond
              error (str error " · Shift places a free sign")
              link (str (cond
                          (nil? molecule) "Click to link the plus sign"
                          (= role :reactants) "Click to add this reactant"
                          :else "Click to add this product")
                        " · Shift places a free plus sign")
              :else "Click between molecules to place the plus sign · Esc to cancel"))
    :text (if-let [{:keys [side]} (:caption-condition state)]
            (str "Click to add a condition " (name side) " the arrow · Alt-click for a free caption")
            "Click an atom or its mark to edit its label · Click blank space for a caption")
    :math "Click to place or edit a LaTeX formula"
    :chain "Drag to draw a chain · Shift flips · Alt frees the angle"
    nil)))

(defn- touch-event? [event] (= "touch" (.-pointerType event)))

(defn- canvas-point [state canvas event]
  (some->> (events/svg-point canvas event) (editor/view-point (:view state))))

(defn- mouse-primary-released? [^js event]
  (and (= "mouse" (.-pointerType event)) (zero? (bit-and 1 (.-buttons event)))))

(defn finish-area-release! [{:keys [app-state svg-element rendered-area] :as session} ^js event]
  (let [type (.-type event)
        released? (case type
                    "pointerup" (or (= 0 (.-button event)) (mouse-primary-released? event))
                    "pointermove" (mouse-primary-released? event)
                    ("pointercancel" "lostpointercapture") true
                    false)]
    (when released?
      (let [{:keys [touch gesture] :as state} @app-state
            id (.-pointerId event)
            owner? (if touch
                     (and (= type "pointerup") (= :drawing (:mode touch)) (contains? (:points touch) id))
                     (= (:pointer-id gesture) id))]
        (when (and owner? (previewed-area-drag? gesture))
          ;; An interrupted drag can report its end to another element or the document.
          (let [canvas @svg-element
                target (.-target event)
                position (when (and (= type "pointerup") canvas (some-> target .-nodeType) (.contains canvas target))
                           (canvas-point state canvas event))]
            (swap! app-state #(cond-> (finish-area-drag (dissoc % :touch) @rendered-area)
                                position (editor/track-pointer position (modifiers session event))
                                (nil? position) editor/pointer-leave))))))))

(def ^:private edge-pan-interval 33)

(defn- tick-edge-pan! [{:keys [app-state svg-element] :as session} canvas id token previous]
  (let [state @app-state]
    (when (and (identical? canvas @svg-element)
               (identical? token (get-in state [:gesture :edge-pan :token])))
      (if-let [direction (when (.hasPointerCapture canvas id) (editor/drag-edge-direction state))]
        (let [now (js/performance.now)
              elapsed (if previous (min 50 (- now previous)) edge-pan-interval)
              pixels (v/scale direction (* 0.62 elapsed))]
          (swap! app-state #(-> (editor/pan-drag-at-edge % pixels)
                                (assoc-in [:gesture :edge-pan :active?] true)))
          (js/setTimeout #(tick-edge-pan! session canvas id token now) edge-pan-interval))
        (swap! app-state update :gesture dissoc :edge-pan)))))

(defn- track-edge-pan! [{:keys [app-state] :as session} canvas id]
  (let [state @app-state
        running? (get-in state [:gesture :edge-pan])]
    (if (editor/drag-edge-direction state)
      (when-not running?
        (let [token (js/Object.)]
          (swap! app-state assoc-in [:gesture :edge-pan :token] token)
          (js/setTimeout #(tick-edge-pan! session canvas id token nil) 160)))
      (when running? (swap! app-state update :gesture dissoc :edge-pan)))))

(defn- dismiss-on-pointer-down! [{:keys [app-state svg-element]} event]
  (let [target (.-target event)
        state @app-state]
    (dismiss-menus! (.-currentTarget event) target true)
    (when (and (:open? (transfer-details state))
               (not (.closest target ".transfer-details")))
      (swap! app-state close-transfer-details)
      ;; The click that dismisses review should not also place the drawing.
      (when (and (reviewing-import? state) (some-> @svg-element (.contains target)))
        (.preventDefault event)
        (.stopPropagation event)
        (events/focus-canvas! @svg-element)))
    (when (and (:item-menu @app-state) (not (.closest target ".item-menu, .shortcuts-list")))
      (swap! app-state dissoc :item-menu)
      (when (and (touch-event? event) (some-> @svg-element (.contains target)))
        (.preventDefault event)
        (.stopPropagation event)))
    (when (:nudge @app-state) (swap! app-state editor/finish-nudge))))

(defn- open-item-menu! [app-state point & [allow-overlap?]]
  (when (some @app-state [:molecular-properties :sdf-edit])
    (swap! app-state dissoc :molecular-properties :sdf-edit))
  (when-not (:similar-selection @app-state)
    (if (:reaction-edit @app-state)
      (item-menu/open-reaction-caption! app-state point)
      (item-menu/open! app-state (editor/targets-at @app-state point) point allow-overlap?))))

(defn- schedule-touch-menu! [{:keys [app-state svg-element]} canvas id start]
  (js/setTimeout
   (fn []
     (when (and (identical? canvas @svg-element) (not (:structure-search @app-state))
                (not (get-in @app-state [:reaction-edit :destination-choice])))
       (when-let [point (touch/held-point @app-state id start)]
         (when (open-item-menu! app-state point)
           (swap! app-state #(-> % (assoc-in [:touch :mode] :menu)
                                 (assoc-in [:item-menu :awaiting-press?] true)))))))
   500))

(defn canvas-pointer-down! [{:keys [app-state] :as session} event]
  (when (= 2 (.-button event))
    (when-let [position (point session event)]
      (swap! app-state editor/track-pointer position (modifiers session event))))
  (when (#{0 1} (.-button event))
    (.preventDefault event)
    (when (some @app-state [:molecular-properties :sdf-edit])
      (swap! app-state dissoc :molecular-properties :sdf-edit))
    (let [canvas (.-currentTarget event)
          id (.-pointerId event)
          modifiers (modifiers session event)
          state @app-state]
      (events/focus-canvas! canvas)
      (cond
        (touch-event? event)
        (when-let [position (events/svg-point canvas event)]
          (.setPointerCapture canvas id)
          (let [pressed (swap! app-state touch/press id position modifiers)]
            (when (and (not (:touch state)) (= :pending (get-in pressed [:touch :mode])))
              (schedule-touch-menu! session canvas id position))))
        (or (:touch state) (:gesture state)) nil
        :else (when-let [position (canvas-point state canvas event)]
                (let [pressed (swap! app-state
                                     (fn [state]
                                       (let [next (editor/pointer-down state position modifiers)]
                                         (cond-> next
                                           (:gesture next) (assoc-in [:gesture :pointer-id] id)))))]
                  (when (or (:gesture pressed) (not (:structure-preview state)))
                    (.setPointerCapture canvas id))))))))

(defn- area-drag? [{:keys [mode area-dragged? modifiers]} client]
  (and (#{:box :lasso :reaction-box} mode)
       (or area-dragged? (> (v/distance-squared (:client modifiers) client) 9))))

(defn- canvas-pointer-change! [{:keys [app-state rendered-area] :as session} event phase]
  (let [id (.-pointerId event)
        canvas (.-currentTarget event)
        interrupted? (#{:cancel :capture-lost} phase)]
    (if (touch-event? event)
      (if interrupted? (swap! app-state touch/cancel id)
        (when-let [position (events/svg-point canvas event)]
          (let [mods (modifiers session event)]
            (if (= :move phase)
              (let [state @app-state
                    samples (when (or (= :pending (get-in state [:touch :mode]))
                                      (editor/traces-pointer-path? (:gesture state)))
                              (events/coalesced-svg-points canvas event))
                    {:keys [mode points]} (:touch (swap! app-state touch/move id position mods samples))]
                (when (and (= :drawing mode) (contains? points id))
                  (track-edge-pan! session canvas id)))
              (swap! app-state touch/release id position mods)))))
      (let [{:keys [touch gesture] :as state} @app-state
            owner? (and gesture (= id (:pointer-id gesture)))
            released-move? (and (= :move phase) (mouse-primary-released? event))]
        (when (and (not touch) (or (nil? gesture) owner?))
          (cond
            (or interrupted? (and (previewed-area-drag? gesture) released-move?))
            (when owner?
              (swap! app-state #(-> % (interrupt-gesture @rendered-area) editor/pointer-leave)))

            :else
            (when-let [position (canvas-point state canvas event)]
              (let [{:keys [client] :as mods} (modifiers session event)]
                (case phase
                  :move (let [samples (when (editor/traces-pointer-path? gesture)
                                        (mapv (partial editor/view-point (:view state))
                                              (events/coalesced-svg-points canvas event)))]
                          (swap! app-state editor/pointer-move position mods samples)
                          (when owner? (track-edge-pan! session canvas id)))
                  :up (when owner?
                        (swap! app-state
                               #(cond-> (editor/pointer-up % position mods)
                                  (= 0 (.-button event))
                                  (remember-canvas-release (area-drag? gesture client) (:before-selection gesture))))))))))))))

(defn canvas-context-menu! [{:keys [app-state] :as session} ^js event]
  (.preventDefault event)
  (let [native (.-nativeEvent event)
        state @app-state]
    (when-not (or (:structure-search state) (:touch state) (touch-event? native)
                  (some-> native .-sourceCapabilities .-firesTouchEvents)
                  (get-in state [:reaction-edit :destination-choice]))
      ;; A mouse contextmenu can truncate the fractional coordinates from pointerdown.
      (let [client (get-in state [:pointer-modifiers :client])
            at (or (when (and (= 2 (.-button event)) client
                              (< (v/distance-squared client [(.-clientX event) (.-clientY event)]) 2))
                     (editor/pointer-position state))
                   (point session event))]
        (when at (open-item-menu! app-state at (.-altKey event)))))))

(defn canvas-double-click! [{:keys [app-state] :as session} event]
  (let [{:keys [recent-canvas-releases] :as state} @app-state]
    ;; The browser can count a captured drag as one of the two clicks.
    (when (and (#{:select :lasso} (:tool state))
               (not (editor/inline-source-active? state))
               (not-any? :area-drag? recent-canvas-releases)
               (not-any? state [:touch :reaction-edit :reaction-extension :alignment :structure-preview :branch-edit :alternative-edit]))
      (when-let [at (point session event)]
        (if-let [field (editor/transform-field-at state at)]
          (swap! app-state editor/begin-transform-edit field)
          (let [document (editor/document state)
                hit (editor/hover-target state at)
                ring (editor/ring-interior-at state at hit)]
            (when-let [[kind id :as item] (if ring [:nodes (first (:face ring))] hit)]
              (let [object-kind (when (= kind :objects) (get-in document [:objects id :kind]))
                    extend? (.-shiftKey event)
                    marker (when-not extend? (editor/stereo-label-at document at))
                    step (when (and (= :arrow object-kind) (reactions/linked-step document id))
                           (editor/select-reaction-artwork state item :step extend?))]
                (cond
                  marker (swap! app-state #(editor/begin-stereo-edit (assoc % :selection #{[:nodes marker]})))
                  (and (= :objects kind) (get-in document [:objects id :bracket-members]))
                  (swap! app-state #(editor/begin-repeat (assoc % :selection #{}) #{item}))
                  (#{:nodes :bonds} kind)
                  ;; The two clicks may have toggled an enclosing group.
                  (let [before (:before-selection (first recent-canvas-releases))]
                    (swap! app-state #(editor/select-molecule (if (and extend? before) (assoc % :selection before) %)
                                                              item extend?)))
                  step (reset! app-state step)
                  (= :text object-kind)
                  (swap! app-state #(editor/begin-caption (assoc % :selection #{item} :hover item) at id))
                  (= :math-formula object-kind)
                  (swap! app-state #(editor/begin-math-edit (assoc % :selection #{item}) at id))
                  (= :arrow object-kind)
                  (do (swap! app-state assoc :selection #{item} :hover item)
                      (edit-item! session)))))))))))

(defn- preview-field-keys! [session ^js event]
  (let [key (.-key event)]
    (when (or (= "Escape" key)
              (and (= "Enter" key) (= "INPUT" (.-tagName (.-target event)))
                   (not (.. event -nativeEvent -isComposing))))
      (.preventDefault event)
      (.stopPropagation event)
      (finish-structure-preview! session (= "Enter" key)))))

(def ^:private selected-atom-elements
  (into [["" "Keep current"]] (map (fn [symbol] [symbol symbol])) (sort (map name (rest atoms/elements)))))

(def ^:private selected-atom-sections
  [[:element "Element and isotope" "Element & isotope"]
   [:chemistry "Atom chemistry" "Chemistry" :formal-plus]
   [:appearance "Label appearance" "Appearance" :text]])

(defn- selected-atom-toolbar [{:keys [app-state] :as session} {:keys [atom-labels before? preview]} section]
  (let [{:keys [ids element]} atom-labels
        count-label (str (count ids) " atoms")]
    [:div.selected-atom-toolbar {:role "toolbar" :aria-label (str "Edit " count-label)
                                :on-key-down inline-toolbar-navigation! :on-mouse-down focus-pressed-button!}
     [:strong count-label]
     [:div.selected-atom-sections {:role "group" :aria-label "Atom settings"}
      (for [[key label text icon] selected-atom-sections]
        ^{:key key}
        [:button {:type "button" :aria-label label :title label :aria-pressed (= section key)
                  :on-click #(swap! app-state assoc-in [:structure-preview :atom-labels :section] key)}
         (if icon (tool-icons/icon icon) (tool-icons/element-icon (or element :C)))
         [:span text]])]
     [:div.selected-atom-actions
      [:button {:type "button" :aria-label "Fit selected atoms" :title "Fit selected atoms · Shift-F"
                :on-click #(fit! session true)}
       (tool-icons/icon :fit-drawing)]
      [:button {:type "button" :aria-label (if before? "After" "Before") :aria-pressed (boolean before?)
                :title (if before? "Show edited atoms" "Compare with the original atoms")
                :disabled (nil? preview)
                :on-click #(swap! app-state update-in [:structure-preview :before?] not)}
       (tool-icons/icon :compare)]
      [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc"
                :on-click #(finish-structure-preview! session false)}
       (tool-icons/icon :cancel)]
      [:button {:type "button" :aria-label "Apply" :title "Apply · Enter" :disabled (nil? preview)
                :on-click #(finish-structure-preview! session true)}
       (tool-icons/icon :apply)]]]))

(def ^:private written-hydrogen-choices
  (into [["" "Keep current"] ["auto" "Automatic"]] (map #(vector (str %) (str %))) (range 15)))

(defn- selected-atom-fields [{:keys [app-state] :as session} {:keys [element mass-hint fields]} section]
  (let [change! #(swap! app-state editor/change-atom-labels %1 %2)
        replacement (some-> (:elem fields) not-empty keyword)
        isotope-element (or replacement element)
        field (fn [key]
                {:value (get fields key "")
                 :on-change #(change! key (.-value (.-target %)))})]
    [:div.preview-fields.selected-atom-fields
     {:role "group" :aria-label (second (first (filter #(= section (first %)) selected-atom-sections)))
      :data-atom-section (name section) :on-key-down #(preview-field-keys! session %)}
     (case section
       :element
       [:<>
        (label-choices "Element" (assoc (field :elem) :auto-focus (nil? isotope-element)
                                      :aria-label "Element" :title "Replace selected elements")
                       selected-atom-elements)
        (when isotope-element
          [:div.selected-isotope
           [:label [:span (str (name isotope-element) " isotope mass")]
            [:input (merge (field :isotope) {:type "text" :input-mode "numeric" :auto-focus (not replacement)
                                            :placeholder (if replacement "Keep current" mass-hint)
                                            :title "Use 0 for natural abundance"})]]
           [:button {:type "button" :title "Use natural isotopic abundance"
                     :on-mouse-down focus-pressed-button!
                     :on-click #(change! :isotope "0")} "Natural"]])]
       :chemistry
       [:<>
        [:label [:span "Formal charge"]
         [:input (merge (field :charge) {:type "text" :input-mode "numeric" :auto-focus true :placeholder "Keep current"})]]
        (label-choices "Radical" (field :radical) (into [["" "Keep current"]] radical-choices))
        (label-choices "Hydrogens" (assoc (field :hydrogens) :aria-label "Written hydrogens") written-hydrogen-choices)]
       :appearance
       [:<>
        [:label [:span "Label size (pt)"]
         [:input (merge (field :label-size) {:type "text" :input-mode "decimal" :auto-focus true :placeholder "Keep current"})]]
        (label-choices "Label font" (field :label-font) label-fonts)
        (label-choices "Typeface" (field :typeface) label-faces)
        (label-choices "Label position" (field :alignment) (into [["" "Keep current"]] label-positions))])]))

(defn- selected-atom-controls [session {:keys [atom-labels error title] :as draft}]
  (let [section (:section atom-labels :element)]
    [:section.reaction-panel.selected-atom-editor {:aria-label (str title " preview")}
     [selected-atom-toolbar session draft section]
     ^{:key section} [selected-atom-fields session atom-labels section]
     (when error [:div.preview-error {:role "alert"} error])]))

(defn- circle-colour-chip [colour]
  [:span.circle-colour-chip {:aria-hidden true :style {:color colour}}])

(defn- circle-colours [colour override? hex change! focus? error]
  (let [swatches (distinct (conj (mapv second m/drawing-colours) colour))]
    [:div.circle-colour-drawer {:data-format-options "colours"}
     [:div.caption-controls.format-drawer-options {:role "group" :aria-label "Circle stroke colours"}
      [:button {:type "button" :aria-label "Follow ring colour" :title "Follow ring colour"
                :aria-pressed (not override?) :auto-focus (and focus? (not override?))
                :on-click #(change! nil)}
       (tool-icons/icon :reset)]
      (for [swatch swatches]
        ^{:key swatch}
        [:button {:type "button" :aria-label swatch :title swatch
                  :aria-pressed (and override? (= colour swatch))
                  :auto-focus (and focus? override? (= colour swatch)) :on-click #(change! swatch)}
         [colour-chip swatch nil]])]
     [:div.custom-colour.ring-fill-custom
      [:input {:type "color" :aria-label "Custom circle colour" :title "Custom circle colour"
               :value colour :on-input #(change! (.. % -target -value))}]
      [:input {:type "text" :aria-label "Hex circle colour" :placeholder "#RRGGBB"
               :value (or hex colour) :spell-check false :auto-complete "off" :auto-capitalize "none"
               :aria-invalid (boolean error) :on-change #(change! (.. % -target -value))}]]]))

(defn- circle-editor [{:keys [app-state] :as session}
                      {:keys [base preview before? error] {:keys [face fields]} :circle-edit}]
  (let [state @app-state
        {:keys [panel focus-drawer?]} (:structure-preview state)
        colours? (= panel :colours)
        {:keys [shape overrides]} (circle-style/site (or preview base) face)
        colour (str/upper-case (get-in shape [1 :stroke] "#000000"))
        colour-error? (and (some? (:color fields)) (nil? (ring-fills/hex-colour (:color fields))))
        width 308
        height (if (< (first (:size state)) 320) 142 106)
        style (artwork-formatting-style state base (map #(vector :nodes %) face) width height 38)
        finish! (partial finish-structure-preview! session)
        toggle! (partial toggle-format-drawer! app-state :structure-preview)
        change! #(swap! app-state editor/change-circle-edit %)]
    [:form.inline-text-editor (floating-edit-form "Edit delocalisation circle" finish! toggle!)
     [:div.inline-text-tools.circle-edit-tools
      {:style style :data-drawer-above (when (number? (:bottom style)) true)
       :on-click #(focus-inline-button! app-state :structure-preview %)}
      [:div.caption-controls.floating-formatting-toolbar.circle-formatting
       {:role "toolbar" :aria-label "Delocalisation circle formatting"
        :data-narrow (when (< (first (:size state)) 300) true)}
       (for [[key label icon step] [[:radius "Radius (pt)" :circle-radius 0.1]
                                   [:line-width "Stroke width (pt)" :stroke-width 0.05]]]
         ^{:key key}
         [:label {:title label}
          (tool-icons/icon icon)
          [:input {:type "number" :step step :input-mode "decimal" :aria-label label
                   :value (fields key) :auto-focus (= key :radius) :placeholder "Auto"
                   :on-change #(change! {key (.. % -target -value)})}]])
       [:button {:type "button" :aria-label "Circle stroke colour" :title "Circle stroke colour"
                 :data-format-drawer "colours" :aria-expanded colours? :on-click #(toggle! :colours)}
        [circle-colour-chip colour]]
       [:button {:type "button" :aria-label "Show original circle" :title "Compare with the original circle"
                 :aria-pressed (boolean before?) :disabled (nil? preview)
                 :on-click #(swap! app-state update-in [:structure-preview :before?] not)}
        (tool-icons/icon :compare)]
       [:button {:type "button" :aria-label "Reset" :title "Restore automatic radius and stroke width"
                 :on-click #(change! {:radius "" :line-width ""})}
        (tool-icons/icon :reset)]
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc"
                 :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter" :disabled (nil? preview)}
        (tool-icons/icon :apply)]]
      (when colours?
        [circle-colours colour (some? (:color overrides)) (:color fields) #(change! {:color %})
         focus-drawer? colour-error?])
      (when error [:p.atom-error {:role "alert"} error])]]))

(def repeat-connectivities
  [[:head-to-tail "Head-to-tail"] [:head-to-head "Head-to-head"] [:either "Either or unknown"]])

(defn- repeat-editor [{:keys [app-state svg-element] :as session}
                      {:keys [anchor base bracket-items selection shape label connectivity connectivity-open? error preview editing?]}]
  (let [state @app-state
        room (- (first (:size state)) 12)
        compact? (< room (if editing? 302 272))
        width (if compact? (if editing? 260 234) (if editing? 302 272))
        height (+ (if (< room width) 70 38)
                  (if connectivity-open? 36 0) (if error 42 0))
        style (artwork-formatting-style state (or anchor base) (or (seq bracket-items) selection) width height 38)
        finish! (partial finish-repeat! session)
        change! #(swap! app-state editor/preview-repeat {%1 %2})]
    [:form.inline-text-editor (floating-edit-form "Repeat unit" finish!)
     [:div.inline-text-tools.repeat-edit-tools
      {:style style :data-compact (when compact? true) :on-click #(focus-inline-button! app-state :repeat-edit %)}
      [:div.caption-controls.floating-formatting-toolbar
       {:role "toolbar" :aria-label "Repeat unit formatting"}
       [:input.repeat-label-input {:type "text" :aria-label "Repeat label" :title "Repeat label" :value label
                                  :auto-focus true :placeholder "Label" :auto-complete "off" :spell-check false
                                  :on-focus #(.select (.-target %))
                                  :on-change #(change! :label (.. % -target -value))}]
       (for [[choice icon title] bracket-presets]
         ^{:key choice}
         [:button {:type "button" :title title :aria-label title :aria-pressed (= shape choice)
                   :on-click #(change! :shape choice)}
          (tool-icons/icon icon)])
       [:button {:type "button" :aria-label "Connectivity" :aria-expanded (boolean connectivity-open?)
                 :title (str "Connectivity · " (get (into {} repeat-connectivities) connectivity "Choose connectivity"))
                 :on-click #(swap! app-state update-in [:repeat-edit :connectivity-open?] not)}
        (tool-icons/icon connectivity)]
       (when editing?
         [:button {:type "button" :aria-label "Remove repeat unit" :title "Remove repeat brackets and keep the atoms and bonds"
                   :on-click #(do (swap! app-state editor/remove-repeat)
                                  (events/focus-canvas! @svg-element))}
          (tool-icons/icon :trash)])
       [:button {:type "button" :aria-label "Cancel" :title "Cancel · Esc" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :aria-label "Apply" :title "Apply · Enter" :disabled (nil? preview)}
        (tool-icons/icon :apply)]]
      (when connectivity-open?
        [:div.caption-controls.floating-formatting-toolbar.repeat-connectivity
         {:role "toolbar" :aria-label "Repeat connectivity"}
         (for [[choice title] repeat-connectivities]
           ^{:key choice}
           [:button {:type "button" :aria-label title :title title :aria-pressed (= connectivity choice)
                     :on-click #(change! :connectivity choice)}
            (tool-icons/icon choice)])])
      (when error [:p.atom-error {:role "alert"} error])]]))

(defn- spacing-editor [{:keys [app-state] :as session}
                       {:keys [base selection axis anchor anchors-open? fields preview gap guides notice error error-field
                               blocked? obstacles allow-overlap?] :as draft} docked?]
  (let [state @app-state
        horizontal? (= :x axis)
        anchors [[:start :space-start (if horizontal? "Keep left edge" "Keep top edge")]
                 [:center :space-center "Keep centre"]
                 [:end :space-end (if horizontal? "Keep right edge" "Keep bottom edge")]]
        icon-node (fn [icon] [:span {:style {:transform (when-not horizontal? "rotate(90deg)")}} (tool-icons/icon icon)])
        [_ current label] (some #(when (= anchor (first %)) %) anchors)
        placement-warning (arrange/layout-overlap-message draft)
        issue (or error placement-warning notice)
        overlap? (or placement-warning (seq obstacles) allow-overlap?)
        height (+ (if (< (first (:size state)) 274) 70 38) (if anchors-open? 35 0) (if issue 40 0)
                  (if overlap? 24 0))
        style (when-not docked?
                (let [document (or preview base)
                      guide-box (when (seq guides) (screen-ink-box (:view state) (v/points-box (mapcat identity guides))))]
                  (artwork-formatting-style state document selection 292 height 38
                                             {:avoid guide-box :gap 10 :ink (delay (formatting-ink document))
                                              :top-positioned? true})))
        finish! (partial finish-transform! session)]
    [:form.inline-text-editor (assoc (floating-edit-form (if horizontal? "Space horizontally" "Space vertically") finish!)
                                     :class (when docked? "docked-formatting")
                                     :style (when-not docked? {:top (get-in state [:canvas-layout :top] 0)}))
     [:div.inline-text-tools.spacing-tools
      {:style style :on-click #(focus-inline-button! app-state :transform-edit %)}
      [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label "Selection spacing"}
       (for [[side icon label] [[:x :space-x "Space horizontally"] [:y :space-y "Space vertically"]]]
         ^{:key side}
         [:button {:type "button" :title label :aria-label label :aria-pressed (= side axis)
                   :on-click #(swap! app-state editor/spacing-options {:axis side})}
          (tool-icons/icon icon)])
       [:label.spacing-gap "Gap (pt)"
        [:input {:type "number" :step "any" :input-mode "decimal" :value (:gap fields) :auto-focus true
                 :aria-invalid (= :gap error-field) :title "Clear to use automatic spacing"
                 :placeholder (when gap (.toFixed gap 2))
                 :on-change #(swap! app-state editor/preview-spacing-edit (.. % -target -value))}]]
       [:button {:type "button" :aria-label "Spacing anchor" :title (str "Spacing anchor · " label)
                 :aria-expanded (boolean anchors-open?)
                 :on-click #(swap! app-state update-in [:transform-edit :anchors-open?] not)}
        (icon-node current)]
       [:button {:type "button" :title "Cancel · Esc" :aria-label "Cancel" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :title "Apply · Enter" :aria-label "Apply" :disabled (or (nil? preview) blocked?)}
        (tool-icons/icon :apply)]]
      (when anchors-open?
        [:div.caption-controls.floating-formatting-toolbar.spacing-anchors {:role "toolbar" :aria-label "Keep fixed"}
         (for [[choice icon label] anchors]
           ^{:key choice}
           [:button {:type "button" :title label :aria-label label :aria-pressed (= choice anchor)
                     :on-click #(swap! app-state editor/spacing-options {:anchor choice})}
            (icon-node icon)])])
      (when issue [:p.atom-error {:role (when (or error (not placement-warning)) "alert")} issue])
      (when overlap?
        [:label.transform-overlap {:on-mouse-down focus-checkbox!}
         [:input {:type "checkbox" :checked (boolean allow-overlap?)
                  :on-change #(swap! app-state editor/spacing-options {:allow-overlap? (.. % -target -checked)})}]
         (if placement-warning "Allow overlap" "Allow arrow overlap")])]]))

(defn- transform-editor [{:keys [app-state] :as session}
                         {:keys [kind base selection fields focus-field atom-id pivot-atom preview error error-field obstacles
                                 allow-overlap? ratio blocked? label-overlap? molecule-overlap artwork-overlap notice]}
                         docked?]
  (let [state @app-state
        sizing? (= :artwork-size kind)
        layout-overlap? (or molecule-overlap artwork-overlap label-overlap?)
        overlap? (or layout-overlap? (seq obstacles) allow-overlap?)
        control-height (cond sizing? (if (< (first (:size state)) 240) 70 40) atom-id 40 :else 66)
        full-issue (or error notice)
        issue (if (and docked? error)
                (cond
                  molecule-overlap "Molecules would overlap"
                  artwork-overlap "Molecule behind artwork"
                  label-overlap? "A label would cover a bond"
                  :else error)
                full-issue)
        height (+ control-height (if issue 48 0) (if overlap? 24 0))
        width (cond sizing? 264 atom-id 244 :else 296)
        document (or preview base)
        style (when-not docked?
                (artwork-formatting-style state document selection width height control-height
                                           {:ink (delay (formatting-ink document)) :top-positioned? true}))
        [label toolbar controls]
        (cond
          sizing? ["Size artwork" "Artwork dimensions" [[:width "Width (pt)" "W"] [:height "Height (pt)" "H"]]]
          atom-id ["Position atom" "Atom position" [[:x "X (pt)" "X"] [:y "Y (pt)" "Y"]]]
          pivot-atom ["Transform around atom" "Atom pivot transform" [[:x "Pivot X (pt)" "X"] [:y "Pivot Y (pt)" "Y"]
                                                                     [:angle "Rotation (°)" "°"] [:percent "Scale (%)" "%"]]]
          :else ["Transform selection" "Exact transform" [[:x "Centre X (pt)" "X"] [:y "Centre Y (pt)" "Y"]
                                                          [:angle "Rotation (°)" "°"] [:percent "Scale (%)" "%"]]])
        finish! (partial finish-transform! session)]
    [:form.inline-text-editor (assoc (floating-edit-form label finish!)
                                     :class (when docked? "docked-formatting")
                                     :style (when-not docked? {:top (get-in state [:canvas-layout :top] 0)}))
     [:div.inline-text-tools.exact-transform-tools
      {:style style :class (when atom-id "atom-position-tools")
       :data-full-transform (when-not (or sizing? atom-id) true)
       :data-overlap-warning (when layout-overlap? true)
       :on-click #(focus-inline-button! app-state :transform-edit %)}
      [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label toolbar}
       [:div.exact-transform-fields
        (for [[field label symbol] controls]
          ^{:key field}
          [:label {:title label}
           [:span {:aria-hidden true} symbol]
           [:input {:type "number" :step "any" :input-mode "decimal" :aria-label label
                    :value (fields field) :auto-focus (= field focus-field) :aria-invalid (= error-field field)
                    :on-change #(swap! app-state editor/preview-transform-edit field (.. % -target -value))}]])]
       (when sizing?
         [:<>
          [:span.artwork-size-unit {:aria-hidden true} "pt"]
          [:button {:type "button" :aria-label "Constrain proportions" :aria-pressed (boolean ratio)
                    :title (if ratio "Unlock proportions" "Lock proportions")
                    :on-click #(swap! app-state editor/toggle-artwork-proportions)}
           (tool-icons/icon (if ratio :lock :unlock))]])
       [:button {:type "button" :title "Cancel · Esc" :aria-label "Cancel" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :title "Apply · Enter" :aria-label "Apply" :disabled (or blocked? (nil? preview))}
        (tool-icons/icon :apply)]]
      (when (or issue overlap?)
        [:div.exact-transform-feedback
         (when issue [:p.atom-error {:role (when error "alert")
                                     :title (when (not= full-issue issue) full-issue)} issue])
         (when overlap?
           [:label.transform-overlap {:on-mouse-down focus-checkbox!}
            [:input {:type "checkbox" :checked (boolean allow-overlap?)
                     :on-change #(swap! app-state editor/allow-transform-overlap (.. % -target -checked))}]
            (if layout-overlap? "Allow overlap" "Allow arrow overlap")])])]]))

(defn- geometry-preview-controls [{:keys [app-state] :as session}
                                  {:keys [base selection anchor-items title apply-label insertion removal preview before?
                                          obstacles allow-overlap?]}]
  (let [linker (or insertion removal)
        ends? (and linker (nil? (:ring-size linker)))
        buttons (+ 3 (if insertion (count arrange/insertion-elements) 0)
                   (if ends? (if insertion 2 1) 0) (if obstacles 1 0))
        width (+ 6 (* 32 buttons))
        state @app-state
        height (if (< (first (:size state)) (+ width 12)) 70 38)
        style (artwork-formatting-style state base (or anchor-items selection) width height 38
                                       {:comparison preview :top-positioned? true
                                        :ink (delay (into (formatting-ink base) (when preview (formatting-ink preview))))})
        finish! (partial finish-structure-preview! session)]
    [:form.inline-text-editor {:role "region" :aria-label (str title " preview")
                               :on-submit #(do (.preventDefault %) (finish! true))
                               :on-key-down #(when (#{"Enter" "Escape"} (.-key %))
                                               (.preventDefault %) (.stopPropagation %)
                                               (finish! (= "Enter" (.-key %))))}
     [:div.inline-text-tools.linker-preview-tools
      {:style style :on-mouse-down focus-pressed-button!
       :on-click #(focus-inline-button! app-state :structure-preview %)}
      [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label title}
       (when insertion
         (for [element arrange/insertion-elements]
           ^{:key element}
           [:button {:type "button" :aria-label (name element) :aria-pressed (= element (:element insertion))
                     :title (str "Insert " (name element) " · " (name element))
                     :on-click #(swap! app-state editor/preview-bond-insertion {:element element})}
            (tool-icons/element-icon element)]))
       (when ends?
         [:button {:type "button" :aria-label "Swap fixed end" :title "Swap fixed end · ←"
                   :on-click #(swap! app-state (if insertion editor/swap-insertion-side editor/swap-removal-side))}
          (tool-icons/icon :reverse-fusion)])
       (when (and ends? insertion)
         [:button {:type "button" :aria-label "Flip bend" :title "Flip bend · →"
                   :on-click #(swap! app-state editor/flip-insertion-bend)}
          (tool-icons/icon :flip-bend)])
       [:button {:type "button" :aria-label "Show original structure" :title "Compare with the original structure"
                 :aria-pressed (boolean before?) :disabled (nil? preview)
                 :on-click #(swap! app-state update-in [:structure-preview :before?] not)}
        (tool-icons/icon :compare)]
       (when obstacles
         [:button {:type "button" :aria-label "Allow overlap" :title "Allow overlap"
                   :aria-pressed (boolean allow-overlap?)
                   :on-click #(swap! app-state update-in [:structure-preview :allow-overlap?] not)}
          (tool-icons/icon :overlap)])
       [:button {:type "button" :title "Cancel · Esc" :aria-label "Cancel" :on-click #(finish! false)}
        (tool-icons/icon :cancel)]
       [:button {:type "submit" :title (str apply-label " · Enter") :aria-label apply-label
                 :disabled (or (nil? preview) (and obstacles (not allow-overlap?)))}
        (tool-icons/icon :apply)]]]]))

(defn structure-preview-controls [{:keys [app-state] :as session}
                                  {:keys [preview before? inspecting? inspection-aromatic title apply-label
                                          error hint scope-label apply-after-on-dismiss? chair-options chair-index]}]
  [:section.reaction-panel.reaction-row {:aria-label (str title " preview")
                                         :aria-description scope-label
                                         :class (when chair-options "chair-preview")}
   [:strong title]
   [:div.reaction-actions {:on-mouse-down focus-pressed-button!}
    [:button {:type "button" :aria-pressed (boolean before?) :disabled (nil? preview)
              :on-click #(swap! app-state update :structure-preview assoc :before? true :inspecting? false)} "Before"]
    [:button {:type "button" :aria-pressed (and (some? preview) (not (or before? inspecting?))) :disabled (nil? preview)
              :on-click #(swap! app-state update :structure-preview assoc :before? false :inspecting? false)} "After"]
    (when (next chair-options)
      [:button {:type "button" :aria-label "Flip chair" :title "Swap axial and equatorial · X"
                :aria-pressed (and (not before?) (= 1 chair-index))
                :on-click #(swap! app-state editor/flip-chair-preview)}
       (tool-icons/icon :chair-flip)])
    (when (some? inspection-aromatic)
      [:button {:type "button" :aria-pressed (boolean inspecting?)
                :on-click #(swap! app-state update :structure-preview assoc :before? false :inspecting? true)} "Bond lines"])
    [:button {:type "button" :on-click #(finish-structure-preview! session false)
              :aria-label "Cancel" :title (if apply-after-on-dismiss? "Cancel · Esc" "Escape")}
     (if (or apply-after-on-dismiss? chair-options) (tool-icons/icon :cancel) "Cancel")]
    [:button {:type "button" :on-click #(finish-structure-preview! session true)
              :aria-label apply-label :title (if apply-after-on-dismiss? (str apply-label " · Enter") "Enter")
              :disabled (nil? preview)}
     (if (or apply-after-on-dismiss? chair-options) (tool-icons/icon :apply) apply-label)]]
   (when error [:p {:role "alert"} error])
   (when hint [:p {:role "status" :style (when before? {:visibility "hidden"})} hint])])

(defn- fit-drawing-control [{:keys [svg-element] :as session}]
  [:button.editor-fit-drawing {:type "button" :aria-label "Fit drawing in canvas"
                               :title "Fit drawing (⌘/Ctrl+0)" :aria-keyshortcuts "Meta+0 Control+0"
                               :on-click #(do (fit! session) (events/focus-canvas! @svg-element))}
   (tool-icons/icon :fit-drawing)])

(defn- chemistry-finding [{:keys [findings index]}]
  (get findings index))

(defn- chemistry-issue-message [{:keys [findings index] :as issue}]
  (when-let [{:keys [message skipped?]} (chemistry-finding issue)]
    (str (when (next findings) (str (inc index) "/" (count findings) " · "))
         (when skipped? "Could not check this molecule. ")
         message)))

(defn- locate-chemistry-issue! [{:keys [app-state svg-element] :as session}]
  (let [state @app-state
        document (editor/document state)
        {:keys [items]} (chemistry-finding (:chemistry-issue state))]
    (when (and (seq items) (not (editor/editing? state)))
      (let [seeds (m/selection-nodes document items)
            atoms (into seeds (mapcat #(m/neighbours document %)) seeds)
            context (m/molecular-items document atoms)]
        (swap! app-state assoc :tool :select :selection items :hover nil :ring-interior-hover nil)
        (fit-items! session @app-state context)
        (events/focus-canvas! @svg-element)))))

(defn- locate-chemistry-control [session partial?]
  (let [label (if partial? "Locate unspecified positions" "Locate chemical issue")]
    [:button.editor-locate-chemistry {:type "button" :aria-label label :title label
                                     :on-click #(locate-chemistry-issue! session)}
     (tool-icons/icon :search)]))

(defn- step-chemistry-control [{:keys [app-state] :as session} label icon index amount disabled?]
  [:button {:type "button" :aria-label label :title label :disabled disabled?
            :on-click #(do (swap! app-state assoc-in [:chemistry-issue :index] (+ index amount))
                           (locate-chemistry-issue! session))}
   (tool-icons/icon icon)])

(defn- chemistry-findings [{:keys [app-state svg-element] :as session}
                           {:keys [findings index] :as issue}]
  [:section.inline-text-tools.chemistry-findings {:aria-label "Chemical findings"}
   [:div.caption-controls
    (when (next findings)
      [step-chemistry-control session "Previous chemical issue" :previous index -1 (zero? index)])
    [locate-chemistry-control session (:partial? (chemistry-finding issue))]
    (when (next findings)
      [step-chemistry-control session "Next chemical issue" :next index 1 (= index (dec (count findings)))])
    [:button {:type "button" :aria-label "Close chemical findings" :title "Close chemical findings"
              :on-click #(do (swap! app-state assoc-in [:chemistry-issue :closed?] true)
                             (events/focus-canvas! @svg-element))}
     (tool-icons/icon :cancel)]]
   [:p (chemistry-issue-message issue)]])

(defn- transfer-details-panel [{:keys [app-state svg-element]} {:keys [heading message warnings]}]
  (let [close! (fn []
                 (swap! app-state close-transfer-details)
                 (events/focus-canvas! @svg-element))]
    [:section.transfer-details
     {:role "dialog" :aria-label "Transfer details"
      :on-key-down (fn [event]
                     (.stopPropagation event)
                     (when (= "Escape" (.-key event))
                       (.preventDefault event)
                       (close!)))}
     [:header
      [:strong heading]
      [:button {:type "button" :aria-label "Close transfer details" :title "Close transfer details (Esc)"
                :auto-focus true :on-click close!}
       (tool-icons/icon :cancel)]]
     [:div.transfer-details-content {:tab-index 0 :role "region" :aria-label "Transfer notices"}
      (when message [:p message])
      [:ul (for [warning warnings] ^{:key warning} [:li warning])]]]))

(defn- editor-footer [session message {:keys [status hint]}]
  [:footer.editor-status
   [:span {:role "status" :title message}
    (if (and hint (= status message))
      [:<> [:span.transfer-status-message message]
       [:span {:aria-hidden true} hint]]
      message)]
   [fit-drawing-control session]])

(defn- message-with-analysis [document message]
  (if-let [note (analysis/status document)]
    (if (and message (str/includes? message note))
      message
      (str/join " · " (remove nil? [message note])))
    message))

(defn editor-view [{:keys [app-state svg-element attach-canvas id-prefix rendered-area] :as session} label]
  (let [state @app-state
        details (transfer-details state)
        structure-preview (:structure-preview state)
        {:keys [ring-fill-edit circle-edit]} structure-preview
        geometry-preview? (editor/geometry-preview? structure-preview)
        floating? (or geometry-preview? (:floating? structure-preview))
        curve-start (editor/curve-start-contact state)
        arrow-placement (when-not curve-start (editor/arrow-placement-preview state))
        state (assoc state :ring-preview (when-not floating? (editor/ring-preview state))
                     :curve-start curve-start :arrow-placement arrow-placement
                     :plus-preview (editor/plus-preview state) :bond-hover-preview (editor/bond-hover-preview state)
                     :caption-condition (editor/caption-condition-hover state))
        chemistry-grab (editor/chemistry-drag-scope state)
        overlap? (item-menu/overlap-at-pointer? state)
        pointer-hint (if overlap?
                       "Right-click to pick overlapping items"
                       (case chemistry-grab
                         :atom "Drag to move atom"
                         :pivot "Drag to pivot atom · Alt changes bond length"
                         :molecule "Drag to move molecule · Alt reshapes atom"
                         :bond "Drag to move both bond ends · Double-click selects molecule"
                         :selection (str "Drag to move selection"
                                         (when (editor/selected-bonds-at? state (:hover state))
                                           " · 1–3 change bond orders · Enter formats"))
                         nil))
        motion (or (:gesture state) (:nudge state))
        target-arrow (or (get-in (or (:gesture state) (:template-preview state)) [:condition-drop :arrow])
                         (get-in state [:caption-condition :arrow])
                         (get-in state [:plus-preview :link :arrow])
                         (get-in state [:gesture :plus-drop :arrow]))
        arrow-highlights (cond-> (zipmap (:blocked-arrows motion) (repeat "#A86B00"))
                           target-arrow (assoc target-arrow "#367d80"))
        caption-draft (:text-edit state)
        document (editor/document state)
        colour-document (previewed-colour-document state document)
        existing-bond-preview (when (get-in state [:bond-hover-preview :existing?]) (:bond-hover-preview state))
        atom-input (when (:atom-edit state) (atom-input-layout state))
        condensation (:condense-edit state)
        stereo (:stereo-edit state)
        stereo-targets (or (:ids stereo) (:stereo-ids structure-preview))
        transform-kind (get-in state [:transform-edit :kind])
        [pane-width pane-height] (:pane-size state)
        pane-width (or pane-width (first (:size state)))
        narrow-toolbar? (< pane-width 320)
        short-pane? (and pane-height (< pane-height (if narrow-toolbar? 300 208)))
        bridge? (= :bridge (:tool state))
        docked-bridge? (and bridge? short-pane? narrow-toolbar?)
        alignment (:alignment state)
        docked-alignment? (and alignment short-pane?)
        compact-inline? (or docked-alignment?
                            (and (or (#{:transform :artwork-size :spacing} transform-kind) circle-edit
                                     (some state [:text-edit :caption-format :atom-edit :bond-edit :arrow-edit :math-edit :condense-edit :stereo-edit]))
                                 pane-height
                                 (< pane-height (if (< pane-width 300) 305 240))))
        caption-input (when caption-draft (caption-input-layout state caption-draft compact-inline?))
        ring-document (get-in state [:ring-preview :document])
        start? (and (= :select (:tool state))
                    (empty? (:nodes document)) (empty? (:objects document))
                    (not (editor/editing? state))
                    (not-any? state [:import-drop :agent-edit :item-menu :touch]))
        fill-target (when-not floating? (editor/ring-fill-target state))
        state (assoc state :ring-fill-target fill-target)
        fill-document (let [[face colour] (if-let [sample (:sample ring-fill-edit)]
                                             [(:face ring-fill-edit) (:colour sample)]
                                             (when (and fill-target (not (editor/ring-fill-sampling? state)))
                                               [(:face fill-target) (editor/ring-fill-colour state)]))]
                        (when (and face (not (ring-fills/fill-matches? document face colour)))
                          (ring-fills/set-fill document face colour)))
        aligned (:preview alignment)
        aligned-drawing (when-not (:hidden-bond-error aligned) (:document aligned))
        branch (:branch-edit state)
        reaction (when-let [draft (:reaction-edit state)]
                   (let [merge-schemes (reaction-edit/draft-merge-schemes draft)]
                     (assoc (merge draft (editor/reaction-pick-preview state))
                            :merge-schemes merge-schemes
                            :choose-scheme? (when-not (or merge-schemes (:destination-choice draft))
                                              (seq (reaction-edit/draft-destinations draft))))))
        destination-choice (:destination-choice reaction)
        placement (:reaction-extension state)
        picking-participant? (boolean (:target placement))
        spacing (when (= :spacing transform-kind) (:transform-edit state))
        exact-transform? (#{:transform :artwork-size} transform-kind)
        floating-transform? (or exact-transform? spacing)
        inspector? (or (:style-edit state) (and (not floating-transform?) (:transform-edit state)))
        {:keys [x y zoom]} (:view state)
        canvas-transform (str "scale(" zoom ") translate(" (- x) " " (- y) ")")]
    [:div.molsketch-editor {:data-compact-inline-edit (when compact-inline? true)
                           :data-docked-alignment (when docked-alignment? true)
                           :data-pane-size (when-let [size (:pane-size state)] (pr-str size))
                           :data-short-pane (when short-pane? true)
                           :data-reaction-edit (when (and reaction (not destination-choice)) true)
                           :data-structure-search (when (:structure-search state) true)
                           :on-key-down-capture #(save-key! session %)
                           :on-key-down #(key-down! session %)
                           :on-key-up #(key-up! session %)
                           :on-paste #(paste! session %)
                           :on-blur #(when-not (and (some-> (.-relatedTarget %) .-nodeType)
                                                      (.contains (.-currentTarget %) (.-relatedTarget %)))
                                       (when (.-relatedTarget %) (dismiss-menus! (.-currentTarget %) nil))
                                       (leave-editor! app-state (some? (.-relatedTarget %)) @rendered-area))
                           :on-pointer-down-capture #(dismiss-on-pointer-down! session %)}
     [:f> sync-viewport-layout session pane-width pane-height
      (boolean (and compact-inline? (or (nil? reaction) destination-choice)))]
     (cond
       (:alternative-edit state) [alternative-controls session (:alternative-edit state)]
       (:similar-selection state) [similar-selection-controls session (:similar-selection state)]
       (:apply-after-on-dismiss? structure-preview)
       [:div.cleanup-comparison
        [toolbox session state document true narrow-toolbar?]
        [structure-preview-controls session structure-preview]]
       (:atom-labels structure-preview) [selected-atom-controls session structure-preview]
       (and structure-preview (not floating?)) [structure-preview-controls session structure-preview]
       (and reaction (not destination-choice))
       [reaction-panel/panel reaction
        {:change! (fn [f & args] (apply swap! app-state editor/change-reaction f args))
         :finish! (partial finish-reaction! session) :fit! (partial fit-reaction! session)
         :undo! #(history! session editor/undo) :redo! #(history! session editor/redo)
         :picker-key! (partial reaction-picker-key! session)
         :focus-pressed! focus-pressed-button!
         :menu-height (max 0 (- (second (:size state)) 8))
         :copy! (partial copy-reaction! session)
         :caption! #(swap! app-state editor/begin-reaction-caption)
        :help! #(open-shortcuts! session)
        :guide [shortcuts-menu session (max 0 (- (or pane-height (second (:size state))) 8)) :reaction-draft]
         :review! #(review-reaction-bonds! session %) :focus! #(events/focus-canvas! @svg-element)}]
       :else [toolbox session state document (or inspector? alignment branch placement destination-choice) narrow-toolbar?
              (when docked-bridge? [bridge-controls session state true])])
     (when-let [search (:structure-search state)] [search-panel/panel session search])
     (when spacing [spacing-editor session spacing compact-inline?])
     (when exact-transform? [transform-editor session (:transform-edit state) compact-inline?])
     (when alignment [alignment-controls session alignment docked-alignment?])
     [:div.canvas-wrap {:on-context-menu (fn [event]
                                          (let [target (.-target event)]
                                            (when (and (not (editor/inline-source-active? @app-state))
                                                       (or (identical? target (.-currentTarget event))
                                                           (some-> @svg-element (.contains target))))
                                              (canvas-context-menu! session event))))
                        :on-drag-over #(hover-caption-drop! session %)
                        :on-drag-leave #(leave-caption-drop! session %)
                        :on-drop #(drop-caption! session %)}
      [:svg.canvas {:ref attach-canvas :role "application" :aria-label (or label "Chemical structure editor")
                    :class (cond (get-in state [:gesture :drag-pan]) "panning"
                                 (= :transform (get-in state [:gesture :mode])) "transforming"
                                 (get-in state [:gesture :frame-grab?]) "moving-selection"
                                 (= :symbol-move (get-in state [:gesture :mode])) "moving-symbol"
                                 (get-in state [:gesture :ring-interior?]) "moving-ring-interior"
                                 (= :arrow-handle (get-in state [:gesture :mode])) "reshaping-arrow"
                                 (and (= :move (get-in state [:gesture :mode]))
                                      (editor/arrow-item? document (get-in state [:gesture :target]))) "moving-arrow"
                                 (and (= :move (get-in state [:gesture :mode]))
                                      (m/alternative-definition document (get-in state [:gesture :target]))) "moving-alternative"
                                 (and (= :move (get-in state [:gesture :mode]))
                                      (#{:nodes :bonds} (first (get-in state [:gesture :target])))) "moving-chemistry"
                                 (#{:box :lasso :reaction-box} (get-in state [:gesture :mode])) "lasso"
                                 (:caption-hover reaction) "reaction-condition-pick"
                                 (= :blocked (get-in reaction [:role-preview :action])) "reaction-blocked-pick"
                                 (or (:reaction-edit state) (:reaction-extension state) (:alternative-edit state) alignment branch) "reaction-pick"
                                 (= :erase (:tool state)) "erase"
                                 (and (#{:select :lasso} (:tool state)) (:ring-interior-hover state) (nil? (:gesture state))) "ring-interior"
                                 (and (editor/hover-symbol state) (nil? (:gesture state))) "symbol-grip"
                                 chemistry-grab "chemistry-grab"
                                 (= :lasso (:tool state)) "lasso"
                                 (= :ring-fill (:tool state)) "ring-fill"
                                 (= :plus (:tool state)) "plus-placement"
                                 (#{:annotation :bracket-annotation} (:tool state)) "plus-placement"
                                 (= :shape (:tool state)) "shape-placement"
                                 (and (#{:select :lasso} (:tool state))
                                      (m/alternative-definition document (:hover state))) "alternative-frame"
                                 (and (#{:select :arrow} (:tool state)) (editor/arrow-item? document (:hover state))
                                      (not (editor/selection-padding? state (editor/pointer-position state) (:hover state)))) "arrow-shaft"
                                 arrow-placement "arrow-placement")
                    :style (when (or (:floating? structure-preview) floating-transform? (some state [:style-edit :repeat-edit :atom-edit :bond-edit :arrow-edit
                                                            :caption-format :condense-edit :stereo-edit]))
                             {:pointer-events "none"})
                    :tab-index 0
                    ;; Document capture dismisses an inline source edit before the canvas handles this click.
                    :on-pointer-down #(when-not (or (:structure-search @app-state) (editor/inline-source-active? @app-state))
                                        (canvas-pointer-down! session %))
                    :on-pointer-move #(when-not (or (:structure-search @app-state) (editor/inline-source-active? @app-state)
                                                    (reviewing-import? @app-state))
                                        (canvas-pointer-change! session % :move))
                    :on-pointer-leave #(when-not (:touch @app-state) (swap! app-state editor/pointer-leave))
                    :on-pointer-up #(canvas-pointer-change! session % :up)
                    :on-pointer-cancel #(canvas-pointer-change! session % :cancel)
                    :on-lost-pointer-capture #(canvas-pointer-change! session % :capture-lost)
                    :on-double-click #(when-not (some @app-state [:structure-search :number-edit :similar-selection]) (canvas-double-click! session %))
                    :on-drag-over #(when-not (editor/inline-source-active? @app-state) (hover-import-drop! session %))
                    :on-drag-leave #(leave-import-drop! session %)
                    :on-drop #(when-not (editor/inline-source-active? @app-state) (drop! session %))}
       (let [preview (case (:tool state)
                       :template (:template-preview state)
                       :bridge (when-not (:gesture state) (get-in state [:bridge :result]))
                       nil)
             branch-placement (when (get-in state [:template :branch]) (or (:gesture state) preview))
             relocating? (boolean (get-in state [:template :relocate]))]
         [:g {:data-canvas-layer true
              :ref (when (previewed-area-drag? (:gesture state))
                     #(when % (record-area-preview! rendered-area (:gesture state))))
              :data-condensation-preview (when (:preview condensation) true)
              :data-branch-copy-preview (when (and (:attachment branch-placement) (not relocating?)) true)
              :data-branch-move-preview (when (and (:attachment branch-placement) relocating?) true)
              :transform canvas-transform}
          [drawing/structure (or aligned-drawing (:document preview) ring-document fill-document
                                 (:document existing-bond-preview) (:preview condensation) (:preview stereo) colour-document document)
           (or (:base alignment) (:base branch) (:base spacing) (when picking-participant? (:base placement))
               (when (:preview condensation) (:base condensation))
               (when (:preview stereo) (:base stereo))
               (get-in state [:gesture :base])
               (when (get-in state [:template :branch]) (:base preview))
               (when (or ring-document fill-document existing-bond-preview) document))
           (str id-prefix "-canvas") {:editing-label (:editing-label atom-input)
                                      :omit-label (when (:preview condensation) (:id condensation))
                                      :omit-caption (when (:existing? caption-draft) (:id caption-draft))
                                      :preview-bond (:bond existing-bond-preview)
                                      :arrow-highlights arrow-highlights}]
          (when-let [id (get-in state [:transform-edit :pivot-atom])]
            (let [[x y] (get-in document [:nodes id :pos])]
              [:circle {:cx x :cy y :r (/ 5 zoom) :fill "none" :stroke "#367d80" :stroke-width (/ 1.25 zoom)
                        :data-transform-pivot id :pointer-events "none" :aria-hidden true}]))
          (when-let [[[left top] [right bottom]] (:caption-placement caption-input)]
            [:rect {:x left :y top :width (- right left) :height (- bottom top)
                    :rx (/ 2 zoom) :fill "none" :stroke (if (:show-caption-guide? caption-input) "#367d80" "none")
                    :stroke-width (/ 1 zoom)
                    :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom))
                    :pointer-events "none" :aria-hidden true :data-caption-placement-preview true}])
          (when-let [caret (get-in caption-draft [:drag :destination :caret])]
            [caption-drop-caret caret])
          (when (and (= :template (:tool state)) (:template-point state) (nil? (:gesture state))
                     (not (or (:document preview) (:error preview)))
                     (editor/template-free-placement? state))
            (let [{:keys [fragment angle import-source drawn-ring?]} (:template state)
                  position (if import-source templates/positioned-import templates/positioned)
                  posed (or (:free-template preview) (position fragment (:template-point state) angle))
                  posed (cond-> posed drawn-ring? (assoc-in [:style :color] (editor/drawing-colour state)))]
              [:g {:opacity 0.45 :pointer-events "none" :data-template-free-preview true}
               (drawing/structure posed nil (str id-prefix "-placement"))]))
          (when-let [{:keys [base arrow-artwork] proposal :document :as transform}
                     (cond exact-transform? (:transform-edit state)
                           (= :transform (get-in state [:gesture :mode])) (:gesture state)
                           :else (or (when-let [placement (get-in state [:gesture :placement])]
                                       (assoc placement :base (get-in state [:gesture :base])))
                                     (get-in state [:nudge :placement])))]
            [:<> [layout-overlap-overlay base (or proposal document) transform zoom]
             (when (seq arrow-artwork)
               [obstruction-overlay document {:objects arrow-artwork} nil :data-reaction-arrow-artwork zoom])])
          (cond
            stereo-targets [:g {:pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.25 zoom) :fill "none"}
                            (for [id (sort stereo-targets)]
                              ^{:key id} [:g {:data-stereo-preview-target id}
                                          [item-highlight (or (:preview stereo) document) [:nodes id] zoom]])]
            (:alternative-edit state) [alternative-overlay document (:alternative-edit state) zoom]
            spacing [:<>
                     [spacing-overlay spacing zoom]
                     [layout-overlap-overlay (:base spacing) document spacing zoom]
                     (when (seq (:obstacles spacing))
                       [:g {:pointer-events "none" :fill "none" :stroke-width (/ 1.5 zoom)}
                        (arrow-obstruction-overlay document (:obstacles spacing) zoom)])]
            alignment
            [:<>
             (when-let [items (:text-items alignment)]
               [:g {:data-text-size-targets true :pointer-events "none" :aria-hidden true}
                [selected-item-outlines (or aligned-drawing document) items nil zoom false nil nil]])
             (for [id (:arrow-ids alignment)
                   :when (not= [:objects id] (:target alignment))
                   :let [arrow (get-in (or aligned-drawing document) [:objects id])]]
               ^{:key id} [:g {:pointer-events "none" :fill "none" :stroke "#367d80" :stroke-opacity 0.65
                               :stroke-width (/ 1.1 zoom) :data-arrow-style-target id}
                           (for [end [:from :to]
                                 :let [[x y] (arrow end)]]
                             ^{:key end} [:circle {:cx x :cy y :r (/ 3.5 zoom)}])])
             (when (editor/bond-match-modes (:mode alignment))
               (let [artwork (or aligned-drawing document)
                     bond (get-in artwork [:bonds (:bond alignment)])]
                 [:g {:pointer-events "none" :fill "none" :stroke "#367d80" :stroke-width (/ 1.2 zoom)
                      (if (= :length (:mode alignment)) :data-bond-length-target :data-bond-style-target) (:bond alignment)}
                  (for [id (m/ends bond)
                         :let [[x y] (get-in artwork [:nodes id :pos])]]
                    ^{:key id} [:circle {:cx x :cy y :r (/ 3.5 zoom)}])]))
             (when aligned [alignment-overlay aligned zoom])
             (unpainted-bond-overlay document (:unpainted-bonds (ex-data (:hidden-bond-error aligned))) zoom)
             [layout-overlap-overlay (:base alignment) (or aligned-drawing document) aligned zoom]
             (when-let [obstacles (:obstacles (ex-data (:mechanism-error aligned)))]
               [:g {:pointer-events "none" :fill "none" :stroke-width (/ 1.5 zoom)}
                (arrow-obstruction-overlay (:document aligned) obstacles zoom)])
             (when-let [atom (:atom alignment)]
               [:g {:pointer-events "none" :fill "none" :stroke "#367d80" :stroke-width (/ 1.25 zoom)}
                [:g {:data-atom-alignment-source atom}
                 [item-highlight (or aligned-drawing document) [:nodes atom] zoom]]
                (when-let [reference (:reference-atom aligned)]
                   [:g {:data-atom-alignment-reference reference :stroke "#A86B00"}
                   [item-highlight document [:nodes reference] zoom]])])]
            branch (when (:side branch) [branch-overlay document branch zoom])
            destination-choice [reaction-panel/destination-overlay document destination-choice zoom]
            reaction [:<>
                      (when (:box-picks reaction) (rectangle-region (:gesture state) "#367d80"))
                      [reaction-panel/overlay document reaction zoom (editor/map-gesture state)]]
            (:structure-search state)
            (let [{:keys [index hover-index result]} (:structure-search state)
                  items (:items (get (:matches result) (or hover-index index)))]
              [:<> [search-panel/overlay session state]
               [:g {:stroke "#367d80" :stroke-width (/ 1.5 zoom) :fill "none" :pointer-events "none"}
                (for [item (sort items)]
                  ^{:key (pr-str item)} [item-highlight document item zoom])]])
            placement
            [:<>
             (when (editor/replacement-source-pending? placement)
               (for [[atoms box] (:source-options placement)]
                 ^{:key (apply min atoms)}
                 [:g {:data-replacement-choice true :stroke "#367d80" :stroke-width (/ 1.5 zoom)
                      :opacity 0.6 :pointer-events "none" :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}
                  (text-highlight box zoom nil "#367d80")]))
             (when-let [box (:original-box placement)]
               [:g {:data-replacement-source true :stroke "#A86B00" :stroke-width (/ 1.5 zoom)
                    :pointer-events "none" :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}
                (text-highlight box zoom nil "#A86B00")])
             (if-let [{:keys [artwork blocked? error molecule-box detached-boxes obstructing-artwork highlights]} (:preview placement)]
              (let [blocked? (or blocked? error)]
                [:g {:pointer-events "none" :opacity (if artwork 0.55 1)
                     :data-reaction-placement (if blocked? "blocked" "ready")}
                 (when artwork (drawing/structure artwork))
                 (when (seq obstructing-artwork)
                   (obstruction-overlay document {:objects obstructing-artwork} nil :data-extension-artwork zoom))
                 (when (and (= :replace-participant (:operation placement)) (seq highlights))
                   [:g {:fill "none" :stroke "#367d80" :stroke-width (/ 1.5 zoom)}
                    (participant-outlines highlights blocked? zoom)])
                 (when (and molecule-box (or blocked? picking-participant?))
                   (let [[l t r b] molecule-box pad (/ 6 zoom)]
                     [:rect {:x (- l pad) :y (- t pad) :width (+ (- r l) (* 2 pad))
                             :height (+ (- b t) (* 2 pad)) :rx pad :fill "none"
                             :stroke (if blocked? "#a86b00" "#367d80")
                             :stroke-width (/ 2 zoom) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}]))
                 (for [[id [l t r b]] detached-boxes :let [pad (/ 4 zoom)]]
                   ^{:key id}
                   [:rect {:x (- l pad) :y (- t pad) :width (+ (- r l) (* 2 pad)) :height (+ (- b t) (* 2 pad))
                           :rx pad :fill "none" :stroke "#a86b00" :stroke-width (/ 1.5 zoom)
                           :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom)) :data-detached-separator id}])])
              (when (seq (:candidates placement))
                [:g {:pointer-events "none"}
                 (for [[atoms [l t r b]] (:candidates placement) :let [pad (/ 6 zoom)]]
                   ^{:key (apply min atoms)}
                   [:rect {:x (- l pad) :y (- t pad) :width (+ (- r l) (* 2 pad))
                           :height (+ (- b t) (* 2 pad)) :rx pad :fill "none"
                           :stroke "#367d80" :opacity 0.6 :stroke-width (/ 1.5 zoom)
                           :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom)) :data-removable-participant true}])]))]
            :else [:<>
                   (when-not condensation
                     [overlay (or (:document branch-placement) ring-document document)
                      (cond-> state (:target preview) (assoc :hover (:target preview))
                              (:attachment branch-placement) (assoc :selection (:selection branch-placement))
                              (:structure-preview state)
                              (assoc :hover
                                     (let [{:keys [before? insertion removal]} (:structure-preview state)]
                                       (when-not before?
                                         (cond insertion [:nodes (:atom insertion)]
                                               removal [:bonds (:bond removal)]))))
                              (or floating? (:apply-after-on-dismiss? structure-preview)
                                  (get-in state [:structure-preview :layout-scheme])) (assoc :selection #{}))
                      fill-target id-prefix])
                   (when-let [targets (seq (:cleanup-targets structure-preview))]
                     [:g {:pointer-events "none" :aria-hidden true :fill "none" :stroke "#367d80"
                          :stroke-width (/ 1.1 zoom) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}
                      (for [atoms targets
                            :let [id (apply min atoms)
                                  [l t r b] (drawing/bounds document atoms [])
                                  pad (/ 4 zoom)]]
                        ^{:key id} [:rect {:x (- l pad) :y (- t pad) :width (+ (- r l) (* 2 pad))
                                           :height (+ (- b t) (* 2 pad)) :rx pad :data-cleanup-target id}])])
                   (when-let [{:keys [id panel fields covered-labels]} (:bond-edit state)]
                     [:<>
                      (atom-label-obstruction-overlay document covered-labels :data-bond-length-label zoom)
                      (when (and id (= :settings panel) (or (:fixed fields) (m/positionable-double? fields)))
                        [bond-end-labels document id (:fixed fields) zoom])])
                   (unpainted-bond-overlay document (or (get-in state [:style-edit :unpainted-bonds])
                                                        (get-in state [:bond-edit :unpainted-bonds])
                                                        (get-in state [:gesture :unpainted-bonds])
                                                        (get-in state [:bond-edit-warning :bonds])
                                                        (agent-panel/blocked-bonds state)
                                                        (get-in state [:bond-hover-preview :unpainted-bonds])) zoom)
                   (when-let [obstacles (or (get-in state [:plus-preview :obstacles])
                                            (get-in state [:gesture :plus-obstacles]))]
                     (obstruction-overlay document {:objects obstacles} nil :data-separator-artwork zoom))
                   (when-let [obstacles (:reaction-arrow-obstacles motion)]
                     (obstruction-overlay document {:objects obstacles :outline-arrows? true}
                                          nil :data-reaction-arrow-artwork zoom))
                   (when-let [pivot (get-in state [:gesture :branch-preview])]
                     [branch-overlay document pivot zoom])
                   (when-let [obstacles (get-in state [:gesture :atom-pivot-obstacles])]
                     [:g {:pointer-events "none"}
                      (obstruction-overlay document obstacles :data-atom-pivot-label :data-atom-pivot-artwork zoom)
                      (bond-obstruction-overlay document (:bonds obstacles) :data-atom-pivot-bond-obstacle)])])
          (let [{:keys [before? expansion obstacles]} structure-preview]
            (when (and obstacles (not before?))
              (let [[label artwork bond] (if expansion
                                           [:data-expansion-label :data-expansion-artwork :data-expansion-bond]
                                           [:data-ring-resize-label :data-ring-resize-artwork :data-ring-resize-bond])]
                [:g {:pointer-events "none"}
                 (obstruction-overlay document obstacles label artwork zoom)
                 (arrow-obstruction-overlay document (:arrow-obstacles obstacles) zoom)
                 (bond-obstruction-overlay document (:bonds obstacles) bond)])))
          (when-let [drop (:import-drop state)]
            [import-drop-overlay document drop zoom])])]
      (when-let [{:keys [arrow error]} (when (:arrow arrow-placement) arrow-placement)]
        [:svg.arrow-placement-preview {:aria-hidden true}
         [:g {:transform canvas-transform :data-arrow-placement-blocked (when error true)}
          (arrows/render arrow (cond-> (drawing/style document arrow) error (assoc :color "#A86B00")))]])
      (when atom-input [atom-editor session atom-input])
      (when condensation [condensation-editor session condensation (condensation-input-layout state condensation)])
      (when stereo [stereo-editor session stereo])
      (when-let [draft (:number-edit state)] [number-editor session draft])
      (when-let [edit (:bond-edit state)] [bond-editor session edit])
      (when ring-fill-edit [ring-fill-editor session (:structure-preview state)])
      (when circle-edit [circle-editor session structure-preview])
      (when geometry-preview? [geometry-preview-controls session structure-preview])
      (when-let [edit (:style-edit state)] [drawing-style-editor session edit])
      (when-let [edit (:repeat-edit state)] [repeat-editor session edit])
      (when (= :reflect transform-kind)
        [reflection-controls session state (:transform-edit state)])
      (when-let [edit (:arrow-edit state)] [arrow-editor session edit])
      (when-let [format (:caption-format state)] [caption-format-editor session format])
      (when branch [branch-controls session branch])
      (when placement [extension-controls session placement])
      (when destination-choice
        (let [width (cond (:keep-existing? destination-choice) 102
                          (:merge-schemes destination-choice) 198
                          :else 166)
              style (artwork-formatting-style state document [[:objects (:arrow destination-choice)]] width 38 38)]
          [reaction-panel/destination-controls destination-choice style
           {:browse! (fn [direction]
                       (swap! app-state editor/cycle-reaction-destination direction)
                       (events/focus-canvas! @svg-element))
            :choose! (fn [destination]
                       (swap! app-state editor/finish-reaction-destination destination)
                       (events/focus-canvas! @svg-element))
            :focus-pressed! focus-pressed-button!}]))
      (when (:agent-edit state) [agent-panel/panel app-state #(events/focus-canvas! @svg-element)])
      (when caption-draft [caption-editor session caption-draft caption-input])
      (when-let [edit (:math-edit state)]
        [math-editor/panel session edit (math-input-layout state edit compact-inline?) #(save! session :native)])
      (when (and bridge? (not docked-bridge?)) [bridge-controls session state false])
      (when (and (= :template (:tool state)) (not-any? state [:gesture :touch :template-panel :structure-input]))
        [placement-controls session state])
      (when-not (or reaction destination-choice inspector? alignment branch placement structure-preview
                    (some state [:alternative-edit :gesture :touch :item-menu :structure-search])
                    (editor/editing? state))
        [:<>
         (when (#{:select :lasso :arrow :plus} (:tool state))
           [selection-actions session state document])
         (when-let [issue (:chemistry-issue state)]
           (when-not (:closed? issue) [chemistry-findings session issue]))])
      (when-let [edit (:sdf-edit state)] [sdf-editor/panel session edit])
      (when-let [panel (:molecular-properties state)]
        (when (and (identical? (:base panel) document) (not (editor/editing? state)))
          [molecular-properties-panel session panel]))
      (when-let [menu (:item-menu state)]
        (let [menu-session (assoc session :position-menu! #(position-item-menu! state document menu %)
                                          :open-shortcuts! #(open-shortcuts! session)
                                          :invert-pointed-stereo! #(invert-pointed-stereocentre! session %)
                                          :edit-pointed! #(edit-item! session))]
          (cond
            (:reaction-caption menu) [item-menu/reaction-caption-panel menu-session menu]
            (:atom-mark menu) [item-menu/atom-mark-panel menu-session menu]
            :else [item-menu/panel menu-session menu #(begin-branch-preview! session %1 %2)])))]
     (when (:template-panel state) [template-panel/panel session])
     (when (and (= :template (:tool state)) (get-in state [:template :site-picker?]))
       [template-panel/join-site-picker session (:template state)])
     (when-let [{:keys [value link-steps?] :as input} (:structure-input state)]
       [:div.dialog-shade
        [:form.structure-dialog {:role "dialog" :aria-label "Insert a structure"
                                  :on-submit #(do (.preventDefault %) (submit-structure! session input false))
                                  :on-key-down #(when (= "Escape" (.-key %))
                                                  (.preventDefault %) (.stopPropagation %)
                                                  (swap! app-state dissoc :structure-input)
                                                  (events/focus-canvas! @svg-element))}
         [:label {:for (str id-prefix "-chemical-input")} "Insert a structure"]
         [:textarea {:id (str id-prefix "-chemical-input") :auto-focus true :value value :placeholder "Paste SMILES, MOL/SDF, RXN, or molsketch SVG"
                     :on-change #(swap! app-state assoc-in [:structure-input :value] (.-value (.-target %)))}]
         (when (reaction-smiles/multiple-reaction-records? value)
           [:label.link-reaction-steps {:title "Reuse intermediates with matching structure, stereochemistry and atom maps"}
            [:input {:type "checkbox" :checked (boolean link-steps?)
                     :on-change #(swap! app-state assoc-in [:structure-input :link-steps?] (.-checked (.-target %)))}]
            "Link matching reaction steps"])
         [:div [:button {:type "button" :on-click #(do (swap! app-state dissoc :structure-input) (events/focus-canvas! @svg-element))} "Cancel"]
          [:button {:type "button" :disabled (str/blank? value)
                    :on-click #(submit-structure! session input true)} "Preview placement"]
          [:button {:type "submit" :disabled (str/blank? value)} "Insert"]]]])
     (when (:open? details)
       [transfer-details-panel session details])
     [editor-footer session
        (or (when destination-choice (reaction-panel/destination-status destination-choice (:error reaction)))
             (when reaction (reaction-panel/feedback reaction (editor/map-gesture state)))
             (when-let [drop (:import-drop state)] (import-drop-hint drop))
             (when-let [edit (:alternative-edit state)] (alternative-hint edit))
             (when-let [similar (:similar-selection state)]
               (cond
                 (seq (:matches similar)) "Click another reference · Enter selects · Esc cancels"
                 (:reference similar) "Choose another reference or scope · Esc cancels"
                 :else "Esc cancels"))
             (:error alignment)
             (when alignment
               (cond
                 (and (= :stroke-style (:mode alignment)) (:hidden-bond-error aligned))
                 "Choose another reference bond · Esc cancels"
                 (arrange/layout-error aligned) "Choose another alignment or allow the overlap · Esc cancels"
                 (:align-selection? alignment) "Enter applies · Esc cancels"
                 (and aligned (:touch-reference? alignment) (not= :axis (:target alignment)))
                 "Apply or tap another reference"
                 (= :stroke-style (:mode alignment))
                 (if aligned "Click or press Enter to match strokes · Esc cancels"
                     "Point at or tap another bond to preview its stroke settings")
                 (= :arrow-stroke (:mode alignment))
                 (if aligned "Click or press Enter to match strokes · Esc cancels"
                     "Point at or tap an arrow to preview its stroke settings")
                 (= :text-size (:mode alignment))
                 (if aligned "Click or press Enter to match the size · Esc cancels"
                     "Point at or tap a caption or atom label to preview its size")
                 (= :length (:mode alignment))
                 (if aligned "Click or press Enter to scale the molecule · Esc cancels"
                     "Point at or tap a bond in another molecule to preview the scale")
                 (:atom alignment)
                 (if aligned "Click or press Enter to align the atoms · Esc cancels"
                     (if (= :y (:mode alignment)) "Point at or tap a stationary atom to align to its row"
                         "Point at or tap a stationary atom to align to its column"))
                 (arrange/bond-axis-modes (:mode alignment)) "Apply or press Enter to orient the molecule"
                 aligned "Click or press Enter to align · Esc cancels"
                 (:bond alignment) "Point at or tap a stationary bond to preview matching its angle"
                 :else "Point at a molecule, ring interior or drawing object, or tap to preview"))
             (:reaction-spacing-message branch)
             (when branch
               (cond
                 (:obstacles branch) (editor/branch-clearance-note
                                       (if (= :flip-alkene (:operation branch)) "Alkene flip" "Branch")
                                       (:obstacles branch))
                 (= :flip-alkene (:operation branch)) (if (:preview branch) "Click or press Enter to flip · Esc cancels"
                                                         "Checking alkene geometry…")
                 (= :reflect (:operation branch)) (if (:preview branch) "Click or press Enter to reflect · Esc cancels"
                                                     "Checking branch stereochemistry…")
                 (= :clean (:operation branch)) (or (get-in branch [:side :error])
                                                     (if (:preview branch) "Both attachment ends stay fixed · Enter applies · Esc cancels"
                                                       "Checking branch geometry…"))
                 (:on-pivot? branch) "Move away from the pivot to rotate"
                 (:limited? branch) "Limited by stereochemistry · Click or press Enter to apply"
                 :else "Point or use ← / → to rotate · Enter applies"))
             (when-let [placement (:reaction-extension state)] (editor/extension-status placement))
             (when (get-in state [:gesture :drag-pan]) "Panning · Release Space to resume the drag")
             (when (get-in state [:gesture :edge-pan :active?])
               (if-let [status (editor/transform-status state)]
                 (str status " · Panning at canvas edge")
                 "Panning at canvas edge"))
             (editor/join-status state) (editor/transform-status state)
             (get-in state [:gesture :drag-hint])
             (get-in state [:nudge :obstruction])
             (:reaction-spacing-message (or motion (:atom-edit state) (:bond-edit state) (:structure-preview state) state))
             (when-let [{:keys [preview summary preview-label pending-label layout-scheme atom-labels before? error]}
                        (:structure-preview state)]
               (cond ring-fill-edit "Choose a fill · Enter applies · Esc cancels"
                     circle-edit "Enter applies · Esc cancels"
                     atom-labels (cond error "Correct the atom edit before applying"
                                       before? "Showing original atoms"
                                       preview preview-label
                                       :else "Choose properties for the selected atoms")
                     layout-scheme (if preview "Enter applies · Esc cancels" "Esc closes the layout preview")
                     :else (if preview (or preview-label summary) pending-label)))
             (when (get-in state [:gesture :connect-to])
               (if (= :chain (get-in state [:gesture :mode]))
                 "Release to join · Shift flips · Alt allows overlap · Esc cancels"
                 "Release to connect to this atom"))
             (when caption-draft
               (or (:error caption-draft)
                   (if (caption-enter-applies? caption-draft)
                     "Enter applies · Shift+Enter adds a line · Esc cancels"
                     "⌘/Ctrl+Enter applies · Enter adds a line · Esc cancels")))
             (when-let [draft (:arrow-edit state)]
               (or (:error draft) "Enter applies · Esc cancels"))
             (when-let [message (editor/open-message state)]
               (or (when (and (not (:pending-open state)) (not (:item-menu state))
                              (#{:select :lasso} (:tool state)) (nil? (:gesture state)))
                     (or pointer-hint
                         (when (seq (get-in document (conj (:hover state) :bracket-peers)))
                           (bracket-hint state))))
                   (message-with-analysis document message)))
             (when (= :template (:tool state)) (template-status state))
             (when (= :bridge (:tool state))
               (let [{:keys [error spacing]} (editor/bridge-preview state)] (or error spacing)))
             (editor/import-status state)
             (when (editor/ring-fill-sampling? state) (tool-hint state))
             (when (get-in state [:item-menu :add-branches?])
               (or (get-in state [:bond-hover-preview :error])
                   "Click to add branches · Alt allows overlap"))
             (when (get-in state [:item-menu :selection-preview])
               "Choose the command to select the highlighted artwork")
             (when (grouping-preview document state)
               "Group includes the highlighted artwork")
             (when (= :ring-face (get-in state [:item-menu :target 0]))
               "Choose a scope for the highlighted ring")
             (when (or (get-in state [:item-menu :target]) (get-in state [:item-menu :atom-mark]))
               (if (get-in state [:item-menu :remove-repeat?])
                 "Remove repeat unit leaves the atoms and bonds in place"
                 "Delete removes the teal item"))
             (when (:blocked? spacing) "Adjust spacing or allow the overlap · Esc cancels")
             (when (and exact-transform? (get-in state [:transform-edit :blocked?]))
               "Adjust the transform or allow the overlap · Esc cancels")
             (when (get-in state [:repeat-edit :editing?])
               "Trash removes brackets only · Enter applies · Esc cancels")
             (when (or (:bond-edit state) (:repeat-edit state) floating-transform?) "Enter applies · Esc cancels")
             (when (= :arrow (:tool state)) (or (:error arrow-placement) (:blocked-arrow-message state)))
             (when (:chemistry-check state) "Checking structures…")
             (chemistry-issue-message (:chemistry-issue state))
             (get-in state [:bond-edit-warning :message])
             (message-with-analysis document (:message state))
             (when-let [draft (:math-edit state)]
               (if (:finish-after-preview draft)
                 "Typesetting formula…"
                 "Enter applies · Shift+Enter adds a line · Esc cancels"))
             (when (and (not overlap?) (#{:select :lasso} (:tool state)) (:ring-interior-hover state) (nil? (:gesture state)))
               (cond
                 (= :lasso (:tool state)) "Drag to move selection"
                 (editor/ring-face-selected? document (:selection state) (get-in state [:ring-interior-hover :face]))
                 "Drag to move selection · Enter edits ring fill"
                 :else "Drag to move molecule · Enter edits ring fill · Right-click for ring options"))
             pointer-hint
             (when start? "Paste SMILES or drop a file")
             (tool-hint state))
      details]]))
