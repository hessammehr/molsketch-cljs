(ns molsketch-cljs.component
  (:require ["react" :as react]
            ["react-dom" :refer [flushSync]]
            [reagent.core :as r]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.core :as core]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.events :as events]
            [molsketch-cljs.formats.ket :as ket]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.template-panel :as template-panel]
            [molsketch-cljs.touch :as touch]))

(defn stored-document [storage-key]
  (try
    (some-> (when storage-key (.getItem js/localStorage storage-key)) native/read)
    (catch :default _ nil)))

(defn import-ket [source]
  (native/write (ket/read source)))

(defn render-svg [source]
  (let [document (native/read source)]
    (if (seq (m/all-items document)) (svg/write document) "")))

(defn- fit-on-mount! [{:keys [app-state svg-element] :as session} element pane fit? {:keys [view history]}]
  (letfn [(fit-when-rendered [_]
            (when (identical? element @svg-element)
              (let [state @app-state]
                (cond
                  (or (not= view (:view state)) (not (identical? history (:history state))))
                  (reset! fit? false)

                  (or (zero? (.-clientWidth pane)) (zero? (.-clientHeight pane)))
                  (reset! fit? true)

                  (not= (pr-str (:pane-size state)) (.getAttribute pane "data-pane-size"))
                  (js/requestAnimationFrame fit-when-rendered)

                  (zero? (.-clientHeight element)) (reset! fit? true)

                  :else (do (reset! fit? false) (core/fit! session))))))]
    (js/requestAnimationFrame fit-when-rendered)))

(defn canvas-ref [{:keys [svg-element app-state] :as session} fit-initial?]
  (let [observer (atom nil)
        viewport (volatile! nil)
        fit? (atom (boolean fit-initial?))
        wheel! (fn [event]
                 (let [target (.-target event)]
                   (when (or (some-> @svg-element (.contains target))
                             (and (= target @viewport)
                                  (#{:transform :artwork-size :spacing} (get-in @app-state [:transform-edit :kind]))))
                     (core/canvas-wheel! session event))))]
    (fn [element]
      (when-let [previous @viewport]
        (.removeEventListener previous "wheel" wheel!))
      (vreset! viewport (some-> element .-parentElement))
      (some-> @observer .disconnect)
      (reset! observer nil)
      (reset! svg-element element)
      (when (= :waiting @fit?) (reset! fit? true))
      (when-let [parent @viewport]
        ;; Exact previews disable drawing clicks. Their viewport still takes wheel navigation.
        (.addEventListener parent "wheel" wheel! #js {:passive false})
        (let [pane (.-parentElement parent)
              measure! (fn []
                         (let [before (:view @app-state)
                               measured (swap! app-state core/measure-viewport element)]
                           (when (not= before (:view measured)) (r/flush))
                           (when (and (every? pos? (:pane-size measured)) (compare-and-set! fit? true :waiting))
                             ;; The pane's browser dimensions precede its responsive React layout.
                             (fit-on-mount! session element pane fit? measured))))]
          (swap! app-state dissoc :canvas-layout)
          (measure!)
          (when (exists? js/ResizeObserver)
            (let [resize (js/ResizeObserver. measure!)]
              (reset! observer resize)
              (.observe resize parent)
              (.observe resize pane))))))))

(defn create-session [^js props id-prefix]
  (let [standalone? (boolean (.-standalone props))
        storage-key (.-storageKey props)
        storage-prefix (when (seq storage-key) (str "molsketch.editor." storage-key))
        document-storage-key (if standalone?
                               "molsketch.document.v1"
                               (some-> storage-prefix (str ".document.v1")))
        template-storage-key (if standalone?
                               "molsketch.templates.v1"
                               (some-> storage-prefix (str ".templates.v1")))
        [document filename error]
        (if-let [source (.-initialDocument props)]
          (try [(native/read source)]
               (catch :default _ [m/blank nil "Could not read the initial molsketch drawing."]))
          (let [saved (stored-document document-storage-key)
                filename (::filename saved)]
            [(if saved (dissoc saved ::filename) m/blank) (when (string? filename) filename)]))
        session {:app-state (r/atom (cond-> (editor/create document filename) error (assoc :message error)))
                 :standalone? standalone?
                 :id-prefix id-prefix
                 :document-storage-key document-storage-key
                 :template-storage-key template-storage-key
                 :library (r/atom (template-panel/restored-library template-storage-key))
                 :svg-element (atom nil)
                 :rendered-area (volatile! nil)
                 :caption-element (atom nil)}]
    (assoc session :attach-canvas (canvas-ref session (and (not standalone?) (seq (m/all-items document)))))))

(defn watch-drawing! [{:keys [app-state document-storage-key svg-element] :as session} on-change]
  (when (or document-storage-key on-change)
    (add-watch app-state :document-change
               (fn [_ _ old new]
                 (when (and @svg-element (not (identical? (:history old) (:history new))))
                   (let [document (get-in new [:history :present])
                         changed? (not= (get-in old [:history :present]) document)
                         filename (editor/opened-filename new)
                         source (delay (native/write document))]
                     (when (and document-storage-key (or changed? (not= filename (editor/opened-filename old))))
                       (try (.setItem js/localStorage document-storage-key
                                      (if filename (native/write (assoc document ::filename filename)) @source))
                            (catch :default _
                              (core/message! session "Autosave unavailable. Save drawing to keep a copy."))))
                     (when (and on-change changed?) (on-change @source))))))))

(defn watch-chemistry! [{:keys [app-state svg-element] :as session}]
  (let [requested? (volatile! false)
        failed? (volatile! false)
        scheduled? (volatile! false)
        refresh (fn [state]
                  (if (or (editor/editing? state) (:agent-edit state) (:cut-request state) (:pending-open state)) state
                    (update-in state [:history :present]
                               (if (rdkit/loaded) analysis/refresh-pending analysis/fail-pending))))
        refresh! (fn []
                   (when (and @svg-element (not @scheduled?) (or @failed? (rdkit/loaded))
                              (analysis/pending? (get-in @app-state [:history :present])))
                     (vreset! scheduled? true)
                     (.then (js/Promise.resolve nil)
                            (fn [_]
                              (when @svg-element (swap! app-state refresh))
                              (vreset! scheduled? false)))))
        load! (fn [document]
                (when (and (not @requested?) (nil? (rdkit/loaded))
                           (or (seq (cip/marked-items document)) (seq (analysis/marked-ids document))))
                  (vreset! requested? true)
                  (-> (rdkit/ready!)
                      (.then (fn [_]
                               (when @svg-element
                                 (swap! app-state assoc :stereo-toolkit-ready? true)
                                 (refresh!))))
                      (.catch (fn [error]
                                (vreset! failed? true)
                                (when @svg-element
                                  (core/message! session (.-message error))
                                  (refresh!)))))))]
    (load! (get-in @app-state [:history :present]))
    (refresh!)
    (add-watch app-state :chemistry-toolkit
               (fn [_ _ before after]
                 (when-not (identical? (:history before) (:history after))
                   (load! (get-in after [:history :present])))
                 (when-not (editor/editing? after) (refresh!))))
    #(remove-watch app-state :chemistry-toolkit)))

(defn listen-for-window-events! [{:keys [app-state standalone? rendered-area] :as session}]
  (let [blur (fn [_]
               ;; A window switch can interrupt a held gesture between events.
               ;; Inline drafts stay available when the user returns.
               (swap! app-state
                      (fn [state]
                        (-> state touch/clear (core/interrupt-gesture @rendered-area)
                            (cond-> (:nudge state) editor/cancel-nudge)
                            editor/pointer-leave
                            (dissoc :item-menu :space :space-panned?)))))
        release (partial core/finish-area-release! session)
        pointer-events ["pointerup" "pointermove" "pointercancel" "lostpointercapture"]
        keyboard #(when (identical? (.-target %) (.-body js/document))
                    (case (.-type %)
                      "keydown" (core/key-down! session %)
                      "keyup" (core/key-up! session %)
                      "paste" (core/paste! session %)))]
    (.addEventListener js/window "blur" blur)
    (doseq [event pointer-events]
      (.addEventListener js/window event release true))
    ;; Preserve standalone shortcuts when browser focus returns to the page body.
    (when standalone?
      (doseq [event ["keydown" "keyup" "paste"]]
        (.addEventListener js/window event keyboard)))
    (fn []
      (.removeEventListener js/window "blur" blur)
      (doseq [event pointer-events]
        (.removeEventListener js/window event release true))
      (when standalone?
        (doseq [event ["keydown" "keyup" "paste"]]
          (.removeEventListener js/window event keyboard))))))

(defn watch-imports! [{:keys [app-state svg-element]}]
  (let [scheduled? (volatile! false)]
    (add-watch app-state :place-imports
               (fn [_ _ _ state]
                 (when (and (not @scheduled?) (editor/import-ready? state))
                   (vreset! scheduled? true)
                   ;; Wait for the current state update and its document watchers to finish.
                   (.then (js/Promise.resolve)
                          (fn []
                            (vreset! scheduled? false)
                            (when @svg-element (swap! app-state editor/place-ready-import)))))))
    #(remove-watch app-state :place-imports)))

(defn- clicked-formula-preview? [state canvas event]
  (when-let [point (events/svg-point canvas event)]
    (= [:objects (get-in state [:math-edit :id])]
       (editor/target state (editor/view-point (:view state) point)))))

(defn listen-for-edit-dismissal! [{:keys [app-state svg-element caption-element] :as session}]
  (let [dismiss (fn [event]
                  (when-let [canvas (when (or (= 0 (.-button event)) (= "contextmenu" (.-type event)))
                                      @svg-element)]
                    (let [state @app-state
                          target (.-target event)
                          root (.closest canvas ".molsketch-editor")
                          canvas-target? (and (instance? js/Node target) (.contains canvas target))
                          wrapper-target? (identical? target (.-parentElement canvas))]
                      (if (and (get-in state [:structure-preview :apply-after-on-dismiss?])
                               (= "pointerdown" (.-type event))
                               root (instance? js/Node target) (not (.contains root target)))
                        ;; A host Save handler reads the committed document on click.
                        (swap! app-state editor/dismiss-structure-preview)
                        (when-let [key (editor/item-edit-key state)]
                          (let [form (when (instance? js/Element target)
                                       (.closest target ".inline-text-editor, .bond-editor, .arrow-editor"))
                                preview-canvas? (and canvas-target? (= key :structure-preview)
                                                     (editor/geometry-preview? (:structure-preview state)))]
                            (cond
                              (or preview-canvas? (and form root (.contains root form))) nil
                              (and (= key :math-edit) (or canvas-target? wrapper-target?)
                                   (clicked-formula-preview? state canvas event))
                              ;; The preview and source field belong to the same edit.
                              (.preventDefault event)
                              :else
                              (do
                                ;; Let the browser finish composing before applying the caption draft.
                                (when (= key :text-edit) (some-> @caption-element .blur))
                                (cond
                                  (= key :transform-edit)
                                  (core/update-transform! session #(editor/dismiss-item-edit % key))

                                  (and (#{:text-edit :math-edit} key) canvas-target?
                                       (.hasAttribute root "data-compact-inline-edit"))
                                  ;; Restore the toolbar before the canvas records this contact's viewport.
                                  (flushSync (fn []
                                               (swap! app-state editor/dismiss-item-edit key)
                                               (r/flush)))

                                  :else (swap! app-state editor/dismiss-item-edit key))
                                (when (and (#{:structure-preview :repeat-edit :transform-edit :text-edit} key)
                                           wrapper-target?)
                                  (.preventDefault event)
                                  (events/focus-canvas! canvas))))))))))]
    (doseq [type ["pointerdown" "contextmenu"]]
      (.addEventListener js/document type dismiss true))
    (fn []
      (doseq [type ["pointerdown" "contextmenu"]]
        (.removeEventListener js/document type dismiss true)))))

(defn editor-component [^js props]
  (let [id-prefix (react/useId)
        [session] (react/useState #(create-session props id-prefix))
        on-change (.-onChange props)]
    (react/useEffect
     (fn []
       (when (:standalone? session) (events/focus-canvas! @(:svg-element session)))
       (raster-ink/prepare-document! (editor/document @(:app-state session)))
       (listen-for-window-events! session))
     #js [session])
    (react/useEffect
     (fn []
       (watch-drawing! session on-change)
       #(remove-watch (:app-state session) :document-change))
     #js [session on-change])
    (react/useEffect #(watch-imports! session) #js [session])
    (react/useEffect #(watch-chemistry! session) #js [session])
    (react/useEffect #(listen-for-edit-dismissal! session) #js [session])
    (r/as-element [core/editor-view session (.-ariaLabel props)])))
