(ns molsketch-cljs.core
  (:require [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.agent-panel :as agent-panel]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as reaction-edit]
            [molsketch-cljs.reaction-panel :as reaction-panel]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.events :as events]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.printing :as printing]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.template-panel :as template-panel]
            [molsketch-cljs.templates :as templates]))

(defn message! [{:keys [app-state]} text] (swap! app-state assoc :message text))
(defn current [{:keys [app-state]}] (editor/document @app-state))
(defn exported [{:keys [app-state] :as session}] (m/selected-document (current session) (:selection @app-state)))

(defn new-drawing! [{:keys [app-state] :as session}]
  (swap! app-state #(-> % (editor/commit m/blank) (dissoc :cursor :last-insert :template :template-point) (assoc :selection #{} :hover nil :tool :select
                                                       :view {:x -20 :y -20 :zoom 2.5})))
  (message! session "New drawing"))

(defn fit! [{:keys [app-state svg-element] :as session}]
  (let [parent (some-> @svg-element .-parentElement)
        size (if parent [(.-clientWidth parent) (.-clientHeight parent)] (:size @app-state))]
    (swap! app-state assoc :size size :view (editor/fitted-view (drawing/bounds (current session)) size))))

(defn point [{:keys [svg-element]} event]
  (events/svg-point @svg-element event))

(defn drawing-modifiers [event]
  {:shift (.-shiftKey event) :alt (.-altKey event) :align (or (.-metaKey event) (.-ctrlKey event))})

(defn modifiers [{:keys [app-state]} event]
  (assoc (drawing-modifiers event) :client [(.-clientX event) (.-clientY event)]
         :pan (or (= 1 (.-button event)) (:space @app-state))))

(defn load-file! [{:keys [app-state] :as session} file]
  (when file
    (-> (transfer/read-file file)
        (.then (fn [document]
                 (swap! app-state #(-> % (editor/commit document) (dissoc :cursor :last-insert :template :template-point)
                                       (cond-> (= :template (:tool %)) (assoc :tool :select))
                                       (assoc :selection #{} :hover nil)))
                 (message! session (str "Opened " (.-name file)
                                (when-let [warning (first (:warnings document))] (str " · " (:message warning)))))
                 (fit! session)))
        (.catch #(message! session (str "Could not open drawing: " (.-message %)))))))

(defn copy! [session]
  (-> (transfer/copy-svg (exported session))
      (.then #(message! session %))
      (.catch #(message! session (str "Could not copy: " (.-message %))))))

(defn copy-smiles! [session]
  (-> (js/Promise.resolve (exported session))
      (.then transfer/copy-smiles) (.then #(message! session %))
      (.catch #(message! session (str "Could not copy SMILES: " (.-message %))))))

(defn insert-position [{:keys [app-state] :as session}]
  (let [state @app-state previous (:last-insert state)]
    (if (and previous (= (:cursor previous) (:cursor state)))
      (v/translate (:pos previous) (repeat 2 (get-in (current session) [:style :bond-length])))
      (or (:cursor state)
          (let [{:keys [x y zoom]} (:view state) [width height] (:size state)]
            [(+ x (/ width zoom 2)) (+ y (/ height zoom 2))])))))

(defn receive-import! [{:keys [app-state]} source position preview? failure]
  (let [request (when preview? (js-obj))]
    (when request
      (swap! app-state #(-> % editor/cancel (assoc :import-request request :message "Reading drawing…"))))
    (-> source
        (.then (fn [fragment]
                 (swap! app-state (fn [state]
                                    (cond
                                      (not request) (editor/insert-document state fragment position)
                                      (identical? request (:import-request state)) (editor/arm-import state fragment position)
                                      :else state)))))
        (.catch (fn [error]
                  (swap! app-state (fn [state]
                                     (if (or (not request) (identical? request (:import-request state)))
                                       (-> state (dissoc :import-request) (assoc :message (str failure (.-message error))))
                                       state))))))))

(defn editing-text? [event]
  (or (#{"INPUT" "TEXTAREA" "SELECT"} (.-tagName (.-target event))) (.-isContentEditable (.-target event))))

(defn read-transfer [session data]
  (let [files (vec (array-seq (.-files data)))
        text (.getData data "text/plain")
        style (:style (current session))]
    (cond
      (seq files) (-> (js/Promise.all (into-array (map #(transfer/read-file % style) files)))
                      (.then #(chemistry/combine-records (vec %))))
      (not (str/blank? text)) (transfer/read-text text nil style))))

(defn paste! [session event]
  (when-not (editing-text? event)
    (when-let [source (read-transfer session (.-clipboardData event))]
      (.preventDefault event)
      (.stopPropagation event)
      (receive-import! session source (insert-position session) false "Could not paste structure: "))))

(defn drop! [{:keys [svg-element] :as session} event]
  (.preventDefault event)
  (when-let [source (read-transfer session (.-dataTransfer event))]
    (some-> @svg-element .focus)
    (receive-import! session source (point session event) (.-shiftKey event) "Could not drop drawing: ")))

(defn submit-structure! [{:keys [app-state svg-element] :as session} value position preview?]
  (swap! app-state dissoc :structure-input)
  (some-> @svg-element .focus)
  (receive-import! session (transfer/read-text value nil (:style (current session))) position preview? "Could not insert structure: "))

(defn clean! [{:keys [app-state] :as session}]
  (let [base (current session) selection (:selection @app-state)]
    (message! session "Cleaning up structure…")
    (-> (js/Promise.resolve nil)
        (.then #(chemistry/cleanup-result base selection))
        (.then (fn [{:keys [document cleaned skipped]}]
                 (if (and (= base (current session)) (= selection (:selection @app-state)))
                   (let [skipped-note (when (seq skipped)
                                        (str " · Skipped " (count skipped) ": " (:error (first skipped))))]
                     (when (pos? cleaned) (swap! app-state editor/commit document))
                     (message! session (str (cond
                                      (pos? cleaned) (str "Cleaned " cleaned (if (= cleaned 1) " molecule" " molecules"))
                                      (seq skipped) "No geometry changed"
                                      :else "Molecular geometry is already clean")
                                    skipped-note)))
                   (message! session "The drawing or selection changed during cleanup. Run cleanup again."))))
        (.catch #(message! session (str "Could not clean up structure: " (.-message %)))))))

(defn depict-aromatic! [{:keys [app-state] :as session} mode]
  (let [base (current session) selection (:selection @app-state)]
    (-> (chemistry/aromatic-depiction base selection mode)
        (.then (fn [{:keys [document mode systems unverified]}]
                 (if (and (= base (current session)) (= selection (:selection @app-state)))
                   (do (when (not= base document) (swap! app-state editor/commit document))
                       (message! session (str (cond
                                        (zero? systems) "No aromatic depiction changed"
                                        (= mode :circle) "Delocalised depiction enabled"
                                        :else "Bond-line depiction restored")
                                      (when (pos? unverified) (str " · " unverified " structures could not be verified")))))
                   (message! session "The drawing or selection changed. Apply aromatic depiction again."))))
        (.catch #(message! session (str "Could not change aromatic depiction: " (.-message %)))))))

(defn close-stereo! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :stereo-edit)
  (some-> @svg-element .focus))

(defn apply-stereo! [{:keys [app-state svg-element]}]
  (let [{:keys [base ids pending] :as edit} (:stereo-edit @app-state)]
    (when-not pending
      (let [draft (assoc (dissoc edit :error) :pending (js-obj))]
        (swap! app-state assoc :stereo-edit draft)
        (-> (js/Promise.resolve)
            (.then (fn [] (chemistry/edit-stereo base ids (editor/stereo-changes draft))))
            (.then (fn [document]
                     (when (= draft (:stereo-edit @app-state))
                       (swap! app-state editor/apply-stereo-result draft document)
                       (some-> @svg-element .focus))))
            (.catch (fn [error]
                      (when (= draft (:stereo-edit @app-state))
                        (swap! app-state update :stereo-edit #(-> % (dissoc :pending) (assoc :error (.-message error))))))))))))

(defn save! [session format]
  (let [document (if (= format :native) (current session) (exported session))]
    (-> (js/Promise.resolve document)
        (.then (fn [document]
                 (case format
                   :svg (transfer/download (svg/write document) "image/svg+xml" "structure.svg")
                   :emf (transfer/download (emf/write document) "image/emf" "structure.emf")
                   :cdx (transfer/download (cdx/write (chemdraw/write (chemdraw/place-on-page document))) "chemical/x-cdx" "structure.cdx")
                   :cdxml (transfer/download (cdxml/write (chemdraw/place-on-page document)) "chemical/x-cdxml" "structure.cdxml")
                   (:mol :sdf)
                   (-> (chemistry/export-ctfile document format)
                       (.then (fn [{:keys [text warnings]}]
                                (if (= format :mol)
                                  (transfer/download text "chemical/x-mdl-molfile" "structure.mol")
                                  (transfer/download text "chemical/x-mdl-sdfile" "structures.sdf"))
                                warnings)))
                   :smiles (-> (chemistry/export-smiles document)
                               (.then #(transfer/download (str % "\n") "chemical/x-daylight-smiles" "structure.smi")))
                   :native (transfer/download (native/write document) "application/edn" "drawing.molsketch"))))
        (.then (fn [format-warnings] (message! session (or (when-let [warnings (seq (case format
                                                                         (:svg :emf) (drawing/artwork-warnings document)
                                                                         :cdx (chemdraw/export-warnings document)
                                                                         :cdxml (cdxml/export-warnings document)
                                                                         (:mol :sdf) (concat (chemdraw/radical-warnings document)
                                                                                             format-warnings)
                                                                         :smiles (chemistry/smiles-warnings document) nil))]
                                           (str/join " " warnings))
                                    (when (and (#{:mol :sdf :smiles} format) (some #(not= :bracket (:kind %)) (vals (:objects document))))
                                      "Chemical structure exported. Captions and arrows remain in the drawing.")
                                    "Drawing exported"))))
        (.catch #(message! session (str "Export failed: " (.-message %)))))))

(defn print! [session]
  (let [document (exported session)]
    (message! session (str/join " · " (cons "Choose Save as PDF in the print dialog" (drawing/artwork-warnings document))))
    (-> (printing/print-drawing document)
        (.catch #(message! session (str "Could not prepare the print preview: " (.-message %)))))))

(defn finish-caption! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-caption) (swap! app-state dissoc :text-edit))
  (when-not (:text-edit @app-state) (some-> @svg-element .focus)))

(defn format-caption! [{:keys [app-state caption-element]} face]
  (when-let [input @caption-element]
    (let [start (.-selectionStart input) end (.-selectionEnd input)]
      (swap! app-state editor/format-caption start end face)
      (.focus input)
      (.setSelectionRange input start end))))

(defn edit-atom! [{:keys [app-state] :as session}]
  (swap! app-state editor/begin-atom-edit (insert-position session)))

(defn finish-atom-edit! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-atom-edit) (swap! app-state dissoc :atom-edit))
  (when-not (:atom-edit @app-state) (some-> @svg-element .focus)))

(defn rotate! [{:keys [app-state] :as session} angle]
  (case (:tool @app-state)
    :template (swap! app-state editor/rotate-template angle)
    :bridge (let [length (+ (:bridge-length @app-state 1) (if (pos? angle) -1 1))]
              (swap! app-state editor/bridge-option :bridge-length (min bridges/max-atoms (max 1 length))))
    (swap! app-state editor/commit (arrange/rotate (current session) (:selection @app-state) angle nil))))

(def modifier-keys #{"Alt" "Shift" "Meta" "Control"})

(defn update-gesture-modifiers! [{:keys [app-state]} event]
  (when (modifier-keys (.-key event))
    (swap! app-state editor/refresh-modifiers (drawing-modifiers event))))

(def nudge-directions {"ArrowLeft" [-1 0] "ArrowRight" [1 0] "ArrowUp" [0 -1] "ArrowDown" [0 1]})

(defn canvas-key? [{:keys [svg-element standalone?]} event]
  (let [target (.-target event)]
    (or (= @svg-element target)
        (and standalone? (= (.-body js/document) target)))))

(defn begin-reaction! [{:keys [app-state svg-element]}]
  (swap! app-state editor/begin-reaction)
  (some-> @svg-element .focus))

(defn finish-reaction! [{:keys [app-state svg-element]} apply?]
  (swap! app-state editor/finish-reaction apply?)
  (when-not (:reaction-edit @app-state) (some-> @svg-element .focus)))

(defn reaction-key [{:keys [app-state] :as session} event state key lower command]
  (let [draft (:reaction-edit state)
        button? (= "BUTTON" (.-tagName (.-target event)))
        role (reaction-panel/shortcuts key)]
    (cond
      (= key "Escape") (do (finish-reaction! session false) true)
      (and command (= "z" lower)) (do (swap! app-state (if (.-shiftKey event) editor/redo editor/undo)) true)
      command false
      (and (= key "Enter") (not button?)) (do (finish-reaction! session true) true)
      (and (= key " ") (not button?)) (do (swap! app-state assoc :space true) true)
      (= lower "f") (do (fit! session) true)
      (and role (reaction-edit/current-step draft))
      (do (swap! app-state update :reaction-edit reaction-edit/choose-role role) true)
      :else false)))

(defn key-down! [{:keys [app-state] :as session} event]
  (update-gesture-modifiers! session event)
  (when-not (or (.-defaultPrevented event) (editing-text? event)
                (and (#{"Enter" " "} (.-key event)) (#{"BUTTON" "SUMMARY"} (.-tagName (.-target event))))
                (:template-panel @app-state) (:condense-edit @app-state)
                (:bond-edit @app-state) (:style-edit @app-state) (:arrow-edit @app-state) (:stereo-edit @app-state)
                (:text-edit @app-state) (:repeat-edit @app-state) (:transform-edit @app-state))
    (let [key (.-key event) lower (str/lower-case key) command (or (.-metaKey event) (.-ctrlKey event))
          direction (nudge-directions key)
          nudge? (and direction (not command) (not (.-altKey event)) (canvas-key? session event)
                      (editor/nudge-ready? @app-state))
          _ (when (and (:nudge @app-state) (not (or nudge? (modifier-keys key) (= key "Escape"))))
              (swap! app-state editor/finish-nudge))
          state @app-state selection (editor/active-selection state)
          caption-id (when (= key "Enter") (editor/selected-caption state))
          bond-id (when (= key "Enter") (editor/selected-bond state))
          handled?
          (cond
            (:reaction-edit state) (reaction-key session event state key lower command)
            nudge?
            (do (swap! app-state editor/nudge key (v/scale direction (if (.-shiftKey event) 10 1)) (.-repeat event)) true)
            (= key "Escape")
            (do (swap! app-state (cond
                                   (:nudge state) editor/cancel
                                   (= :transform (get-in state [:gesture :mode])) #(assoc (editor/cancel %) :message "Transform cancelled")
                                   (= :template (:tool state)) editor/disarm-template
                                   (= :bridge (:tool state)) editor/cancel-bridge
                                   (= :ring-fill (:tool state)) #(-> % editor/cancel (dissoc :ring-fill-colour)
                                                                 (assoc :tool :select :message "Ring fill tool closed"))
                                   :else #(-> % editor/cancel (assoc :selection #{} :hover nil :tool :select)))) true)
            (= key " ") (do (swap! app-state assoc :space true) true)
            (and command (= lower "z")) (do (swap! app-state (if (.-shiftKey event) editor/redo editor/undo)) true)
            (and command (= lower "y")) (do (swap! app-state editor/redo) true)
            (and command (= lower "a")) (do (swap! app-state assoc :selection (m/all-items (current session))) true)
            (and command (= lower "c")) (do (if (.-shiftKey event) (copy-smiles! session) (copy! session)) true)
            (and command (= lower "k") (.-shiftKey event)) (do (agent-panel/open! app-state) true)
            (and command (= lower "k")) (do (swap! app-state assoc :structure-input {:value "" :position (insert-position session)}) true)
            (and command (= lower "s")) (do (save! session :native) true)
            (and command (= lower "p")) (do (print! session) true)
            (and command (= lower "d")) (do (swap! app-state editor/arrange-selection :duplicate nil) true)
            (and command (= lower "g")) (do (swap! app-state editor/arrange-selection (if (.-shiftKey event) :ungroup :group) nil) true)
            (#{"Backspace" "Delete"} key)
            (do (swap! app-state #(-> % (editor/commit (m/delete-selection (current session) (m/expand-selection (current session) selection)))
                                     (assoc :selection #{} :hover nil))) true)
            command false
            (and (= lower "m") (.-shiftKey event))
            (do (swap! app-state (if (editor/import-placement? state) editor/toggle-import-style editor/begin-style-edit)) true)
            (and (= key "Enter") (= :bridge (:tool state)))
            (do (swap! app-state editor/place-bridge) true)
            (and (= key "Enter") (= :template (:tool state)))
            (do (swap! app-state editor/place-template (insert-position session)) true)
            (and (= key "Enter") (editor/selected-arrow state))
            (do (swap! app-state editor/begin-arrow-edit) true)
            caption-id (do (swap! app-state editor/begin-caption nil caption-id) true)
            bond-id (do (swap! app-state editor/begin-bond-edit bond-id) true)
            (= key "Enter") (do (edit-atom! session) true)
            (and (= lower "s") (.-shiftKey event)) (do (swap! app-state editor/begin-stereo-edit) true)
            (and (= lower "e") (.-shiftKey event)) (do (swap! app-state editor/begin-condensation) true)
            (and (= lower "p") (.-shiftKey event)) (do (swap! app-state editor/begin-repeat) true)
            (and (= lower "d") (.-shiftKey event)) (do (swap! app-state editor/begin-transform-edit) true)
            (= lower "e") (do (swap! app-state editor/expand-abbreviations) true)
            (#{"+" "="} key) (do (swap! app-state editor/adjust-charge 1) true)
            (= key "-") (do (swap! app-state editor/adjust-charge -1) true)
            (= key ".") (do (swap! app-state editor/cycle-radical) true)
            (= lower "v") (do (swap! app-state assoc :tool :select) true)
            (= lower "u") (do (swap! app-state assoc :tool :lasso) true)
            (and (= lower "b") (.-shiftKey event)) (do (swap! app-state editor/arm-bridge) true)
            (= lower "b") (do (swap! app-state assoc :tool :bond) true)
            (= lower "j") (do (swap! app-state assoc :tool :chain :message "Drag to grow a chain · Shift flips · Alt frees the angle") true)
            (= lower "a") (do (swap! app-state assoc :tool :arrow :arrow-style (cond (.-shiftKey event) :equilibrium
                                                                                  (.-altKey event) :wavy :else :normal)) true)
            (= lower "q") (do (swap! app-state assoc :tool :curve :arrow-style (if (.-shiftKey event) :fishhook :normal)
                                     :message "Drag a curved arrow · Alt for Bézier") true)
            (and (= lower "t") (.-shiftKey event))
            (do (template-panel/open! app-state) true)
            (= lower "t") (do (swap! app-state assoc :tool :text) true)
            (= lower "f") (do (fit! session) true)
            (= lower "l") (do (clean! session) true)
            (= lower "m") (do (depict-aromatic! session :toggle) true)
            (and (= lower "r") (.-shiftKey event)) (do (swap! app-state editor/link-reaction) true)
            (= lower "r") (do (begin-reaction! session) true)
            (= key "[") (do (rotate! session 15) true)
            (= key "]") (do (rotate! session -15) true)
            (= lower "x") (do (swap! app-state editor/arrange-selection :reflect :x) true)
            (= lower "y") (do (swap! app-state editor/arrange-selection :reflect :y) true)
            (= key "<") (do (swap! app-state editor/arrange-selection :scale (/ 1 1.1)) true)
            (= key ">") (do (swap! app-state editor/arrange-selection :scale 1.1) true)
            (= key "0") (do (when (= :nodes (ffirst selection))
                               (swap! app-state editor/sprout-bond (second (first selection)))) true)
            (#{"1" "2" "3"} key) (do (swap! app-state editor/set-bond {:order (js/parseInt key) :display :solid}) true)
            (= lower "w") (do (swap! app-state editor/set-bond {:display (if (.-shiftKey event) :wedge-end :wedge) :order 1}) true)
            (= lower "h") (do (swap! app-state editor/set-bond {:display (if (.-shiftKey event) :hash-end :hash) :order 1}) true)
            (#{"4" "5" "6" "7" "8"} key)
            (do (if (#{:nodes :bonds} (first (:hover state)))
                  (swap! app-state editor/graft-ring (js/parseInt key) (.-shiftKey event) (.-altKey event))
                  (swap! app-state assoc :tool :ring :ring-size (js/parseInt key) :alternating (.-shiftKey event))) true)
            (#{"c" "n" "o" "s" "p"} lower) (do (swap! app-state editor/set-element (keyword (str/upper-case lower))) true)
            :else false)]
      (when handled?
        (.preventDefault event)
        (.stopPropagation event)))))

(defn key-up! [{:keys [app-state] :as session} event]
  (update-gesture-modifiers! session event)
  (when (= (.-key event) (get-in @app-state [:nudge :key]))
    (swap! app-state editor/finish-nudge))
  (when (= " " (.-key event)) (swap! app-state assoc :space false)))

(defn leave-editor! [app-state]
  (swap! app-state (fn [state]
                     (cond-> state
                       (:nudge state) editor/finish-nudge
                       (:gesture state) editor/cancel
                       (:space state) (assoc :space false)))))

(defn transform-overlay [{:keys [corners top handles]} zoom]
  (let [[x y] (:point (peek handles))
        s (/ 4 zoom)]
    [:g {:aria-hidden true :data-transform-frame true :stroke-width (/ 1.25 zoom)}
     [:polygon {:points (drawing/points corners) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))}]
     (drawing/line top [x y] {})
     (for [{:keys [id operation] [x y] :point} handles]
       (if (= operation :rotate)
         ^{:key id} [:circle.transform-grip.rotate-grip {:cx x :cy y :r s :fill "white" :data-transform-handle "rotate"}
                      [:title "Drag to rotate · Alt for any angle"]]
         ^{:key id} [:rect.transform-grip.scale-grip {:x (- x s) :y (- y s) :width (* 2 s) :height (* 2 s)
                                                     :class (if (even? id) "scale-nwse" "scale-nesw")
                                                     :fill "white" :data-transform-handle id}
                      [:title "Drag to resize · Alt from centre · Shift for 10% steps"]]))]))

(defn bond-end-labels [document id zoom]
  (let [[a b] (map #(get-in document [:nodes % :pos]) (m/ends (get-in document [:bonds id])))
        [dx dy] (v/displacement a b)
        offset (v/normalize [dy (- dx)] (/ 12 zoom))]
    [:g {:pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.5 zoom)}
     (for [[i position] (map-indexed vector [a b])
           :let [[x y] (v/translate position offset)]]
       ^{:key i}
       [:g {:data-bond-end (inc i)}
        [:circle {:cx x :cy y :r (/ 7 zoom) :fill "white"}]
        [:text {:x x :y (+ y (/ 3.4 zoom)) :font-size (/ 10 zoom) :text-anchor "middle"
                :fill "#345e5c" :stroke "none"} (inc i)]])]))

(defn overlay [document state]
  (let [selected (or (get-in state [:gesture :selection-preview]) (:selection state))
        frame (editor/selection-frame state)
        roots (when-not frame (groups/roots (:groups document) selected))]
   [:g {:pointer-events "none" :stroke "#367d80" :stroke-width (/ 1.5 (get-in state [:view :zoom])) :fill "none"}
   (for [[kind id :as item] roots :when (= :groups kind)
         :let [members (set (groups/leaves (:groups document) item))
               [l t r b] (arrange/bounds document members) padding 3]]
     ^{:key (str "group" id)} [:rect {:x (- l padding) :y (- t padding) :width (+ (- r l) (* 2 padding))
                                       :height (+ (- b t) (* 2 padding)) :stroke-dasharray "2 2" :data-selected-group id}])
   (for [[kind id] (conj roots (:hover state)) :when kind
         :let [shape
               (case kind
                 :nodes (let [[x y] (get-in document [:nodes id :pos])]
                          (when x [:circle {:cx x :cy y :r 4.5 :opacity 0.65}]))
                 :bonds (let [[a b] (m/ends (get-in document [:bonds id]))]
                          (when (and a b) (drawing/line (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos])
                                                      {:stroke-width 3 :opacity 0.3})))
                 :objects (let [object (get-in document [:objects id])]
                            (when (#{:text :plus} (:kind object))
                              [:circle {:cx (first (:pos object)) :cy (second (:pos object)) :r 5}])) nil)]
         :when shape]
     (with-meta shape {:key (str (name kind) id)}))
   (when frame [transform-overlay frame (get-in state [:view :zoom])])
   (when-let [[a b] (editor/bridge-guide state)]
     (drawing/line a b {:stroke-dasharray "2 2" :opacity 0.6 :data-bridge-guide true}))
   (when-let [{:keys [target error]} (get-in state [:gesture :join-preview])]
     (let [[x y] (get-in document [:nodes target :pos])]
       [:circle {:cx x :cy y :r (/ 8 (get-in state [:view :zoom]))
                 :stroke (if error "#E54438" "#367d80") :data-atom-join (if error "invalid" "ready")}]))
   (for [{:keys [axis ends]} (get-in state [:gesture :guides])
         :let [[a b] ends zoom (get-in state [:view :zoom])]]
     (with-meta (drawing/line a b {:stroke-width (/ 1 zoom) :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))
                                   :opacity 0.8 :data-alignment-guide axis})
                {:key (str "alignment" axis)}))
   (for [[kind id] (when-not frame selected) :when (= kind :objects)
         :let [object (get-in document [:objects id])] :when (= :arrow (:kind object))
         {:keys [key point]} (arrows/handles object)]
     ^{:key (str "handle" id key)}
     [:circle {:cx (first point) :cy (second point) :r (/ 4 (get-in state [:view :zoom])) :fill "white"
               :data-arrow-id id :data-arrow-handle (pr-str key)}])
   (when (= :box (get-in state [:gesture :mode]))
     (let [[x1 y1] (get-in state [:gesture :start]) [x2 y2] (get-in state [:gesture :last])]
       [:rect {:x (min x1 x2) :y (min y1 y2) :width (abs (- x2 x1)) :height (abs (- y2 y1))
               :stroke-dasharray "2 2" :fill "#367d80" :fill-opacity 0.06}]))
   (when (= :lasso (get-in state [:gesture :mode]))
     [:polygon {:points (drawing/points (get-in state [:gesture :points]))
                :stroke-dasharray "2 2" :fill "#367d80" :fill-opacity 0.06}])]))

(def arrangement-options
  [["duplicate" "Duplicate" :duplicate nil] ["group" "Group" :group nil] ["ungroup" "Ungroup" :ungroup nil]
   ["transform" "Transform…" :transform nil]
   ["flip-x" "Flip horizontally" :reflect :x] ["flip-y" "Flip vertically" :reflect :y]
   ["larger" "Scale up 10%" :scale 1.1] ["smaller" "Scale down" :scale (/ 1 1.1)]
   ["left" "Align left" :align :left] ["center" "Align centres" :align :center] ["right" "Align right" :align :right]
   ["top" "Align top" :align :top] ["middle" "Align middles" :align :middle] ["bottom" "Align bottom" :align :bottom]
   ["space-x" "Space horizontally" :distribute :x] ["space-y" "Space vertically" :distribute :y]])

(defn tool-button [{:keys [app-state]} tool label shortcut]
  [:button {:class (when (= tool (:tool @app-state)) "active") :title (str label " (" shortcut ")")
            :aria-pressed (= tool (:tool @app-state))
            :on-click #(swap! app-state (fn [state]
                                          (if (= tool :bridge) (editor/arm-bridge state)
                                            (cond-> (assoc state :tool tool)
                                              (= tool :chain) (assoc :message "Drag to grow a chain · Shift flips · Alt frees the angle")))))}
   label [:kbd shortcut]])

(defn atom-field [{:keys [app-state]} key label options]
  [:label [:span label]
   [:input (merge {:type "text" :value (get-in @app-state [:atom-edit :fields key])
                   :on-change #(swap! app-state editor/change-atom-field key (.-value (.-target %)))} options)]])

(defn atom-choices [{:keys [app-state]} key label choices]
  [:label [:span label]
   [:select {:value (get-in @app-state [:atom-edit :fields key])
             :on-change #(swap! app-state editor/change-atom-field key (.-value (.-target %)))}
    (for [[value text] choices] ^{:key value} [:option {:value value} text])]])

(defn condensation-dialog [{:keys [app-state id-prefix svg-element]} {:keys [label preview id error]}]
  [:div.dialog-shade
   [:form.structure-dialog.condensation-dialog
    {:role "dialog" :aria-modal true :aria-label "Condense fragment"
     :on-submit #(do (.preventDefault %) (swap! app-state editor/apply-condensation)
                       (when-not (:condense-edit @app-state) (some-> @svg-element .focus)))
     :on-key-down #(when (= "Escape" (.-key %))
                     (.preventDefault %) (.stopPropagation %) (swap! app-state dissoc :condense-edit) (some-> @svg-element .focus))}
    [:label {:for (str id-prefix "-condensation-label")} "Abbreviation"]
    [:input {:id (str id-prefix "-condensation-label") :auto-focus true :value label :max-length 40
                                :placeholder "e.g. Lac"
                                :on-change #(swap! app-state editor/preview-condensation (.-value (.-target %)))}]
    (when error [:p {:role "status"} error])
    (when preview
      [template-panel/thumbnail
       (m/selected-document preview (m/molecular-items preview (m/component preview id)))])
    [:div [:button {:type "button" :on-click #(do (swap! app-state dissoc :condense-edit) (some-> @svg-element .focus))} "Cancel"]
     [:button {:type "submit" :disabled (or (nil? preview) (str/blank? label))} "Condense"]]]])

(defn atom-editor [{:keys [app-state] :as session}]
  (let [{:keys [error fields id position base]} (:atom-edit @app-state)
        position (or (get-in base [:nodes id :pos]) position)
        {:keys [x zoom]} (:view @app-state)
        atom-on-left? (< (first position) (+ x (/ (first (:size @app-state)) (* 2 zoom))))]
    [:form.atom-editor.atom-label-editor {:role "dialog" :aria-label (if id "Edit atom" "Place atom")
                        :style (when atom-on-left? {:left "auto" :right 16})
                        :on-submit #(do (.preventDefault %) (finish-atom-edit! session true))
                        :on-key-down #(do (.stopPropagation %)
                                          (when (= "Escape" (.-key %)) (.preventDefault %) (finish-atom-edit! session false)))}
     [:div.atom-editor-heading [:strong (if id "Edit atom" "Place atom")] [:span "Enter to apply · Esc to cancel"]]
     [:div.atom-definition
      [atom-field session :label "Atom or label" {:auto-focus true :on-focus #(.select (.-target %)) :placeholder "Cl, NH2, Boc, Ph"}]]
     [:div.atom-properties
      [atom-field session :charge "Charge" {:input-mode "numeric"}]
      [atom-field session :isotope "Isotope mass" {:input-mode "numeric" :placeholder "Natural"}]
      [atom-choices session :radical "Radical" [["0" "None"] ["2" "Doublet (1 electron)"] ["1" "Singlet (2 electrons)"] ["3" "Triplet (2 electrons)"]]]
      [atom-field session :hydrogens "Hydrogen count" {:input-mode "numeric" :placeholder "Auto"}]
      [atom-choices session :visibility "Carbon label" [["auto" "Automatic"] ["show" "Show carbon and H"]]]
      [atom-choices session :alignment "Label position" [["auto" "Automatic"] ["left" "Left aligned"] ["right" "Right aligned"] ["above" "Above atom"] ["below" "Below atom"]]]]
     [:label.atom-hydrogens
      [:input {:type "checkbox" :checked (:show-hydrogens fields)
               :on-change #(swap! app-state editor/change-atom-field :show-hydrogens (.-checked (.-target %)))}]
      "Show attached hydrogens"]
     [:details.atom-typography
      [:summary "Label typography"]
      [:div.atom-properties
       [atom-choices session :label-font "Label font" [["" "Keep current"] ["Helvetica" "Helvetica"] ["Arial" "Arial"]]]
       [atom-field session :label-size "Label size (pt)" {:input-mode "decimal" :placeholder "Keep current"}]
       [atom-choices session :typeface "Typeface" [["" "Keep current"] ["0" "Regular"] ["1" "Bold"] ["2" "Italic"] ["3" "Bold italic"]]]]]
     (when error [:p.atom-error {:role "alert"} error])
     [:div.atom-actions [:button {:type "button" :on-click #(finish-atom-edit! session false)} "Cancel"]
      [:button {:type "submit" :disabled (boolean error)} (if id "Apply" "Place")]]]))

(defn stereo-editor [{:keys [app-state] :as session} {:keys [ids kind number visibility pending error]}]
  [:div.dialog-shade
   [:form.atom-editor.stereo-editor
    {:role "dialog" :aria-modal true :aria-label "Stereo groups"
     :on-submit #(do (.preventDefault %) (apply-stereo! session))
     :on-key-down #(when (= "Escape" (.-key %)) (.preventDefault %) (.stopPropagation %) (close-stereo! session))}
    [:div.atom-editor-heading [:strong "Stereo groups"]
     [:span (count ids) (if (= 1 (count ids)) " centre" " centres")]]
    [:div.atom-properties
     [:label [:span "Group"]
      [:select {:auto-focus true :disabled (boolean pending) :value (name kind)
                :on-change #(swap! app-state editor/change-stereo-kind (keyword (.-value (.-target %))))}
       [:option {:value "keep"} "Keep current"]
       [:option {:value "none"} "No group"]
       [:option {:value "absolute"} "Absolute (abs)"]
       [:option {:value "or"} "Relative (or)"]
       [:option {:value "and"} "Mixture (&)"]]]
     (when (#{:or :and} kind)
       [:label [:span "Group number"]
        [:input {:type "text" :input-mode "numeric" :disabled (boolean pending) :value number :placeholder "Next available"
                 :on-change #(swap! app-state assoc-in [:stereo-edit :number] (.-value (.-target %)))}]])
     [:label [:span "Label"]
      [:select {:disabled (boolean pending) :value (name visibility)
                :on-change #(swap! app-state assoc-in [:stereo-edit :visibility] (keyword (.-value (.-target %))))}
       [:option {:value "keep"} "Keep current"]
       [:option {:value "show"} "Show"]
       [:option {:value "hide"} "Hide"]]]]
    (when error [:p.atom-error {:role "alert"} error])
    [:div.atom-actions
     [:button {:type "button" :on-click #(close-stereo! session)} "Cancel"]
     [:button {:type "submit" :disabled (boolean pending)} (if pending "Checking…" "Apply")]]]])

(defn caption-editor [{:keys [app-state caption-element] :as session} {:keys [runs anchor existing? caption]}]
  (let [value (captions/text runs)
        {:keys [x zoom]} (:view @app-state)
        left? (< (first (:pos caption)) (+ x (/ (first (:size @app-state)) (* 2 zoom))))]
    [:form.atom-editor.caption-editor
     {:role "dialog" :aria-label (if existing? "Edit caption" "Place caption")
      :style (when left? {:left "auto" :right 16})
      :on-submit #(do (.preventDefault %) (finish-caption! session true))
      :on-key-down #(cond
                      (= "Escape" (.-key %)) (do (.preventDefault %) (.stopPropagation %) (finish-caption! session false))
                      (and (= "Enter" (.-key %)) (or (.-metaKey %) (.-ctrlKey %)))
                      (do (.preventDefault %) (.stopPropagation %) (finish-caption! session true)))}
     [:div.atom-editor-heading [:strong (if existing? "Edit caption" "Place caption")]
      [:span "⌘/Ctrl-Enter to apply · Esc to cancel"]]
     [:textarea {:ref #(reset! caption-element %) :auto-focus true :aria-label "Caption"
                 :placeholder "Caption or reaction conditions" :value value
                 :on-change #(swap! app-state editor/change-caption-text (.-value (.-target %)))}]
     [:div.caption-controls
      (for [[face label example] [[1 "Bold" [:strong "B"]] [2 "Italic" [:em "I"]]
                                 [32 "Subscript" [:<> "x" [:sub "2"]]] [64 "Superscript" [:<> "x" [:sup "2"]]]]]
        ^{:key face}
        [:button {:type "button" :aria-label label :title label
                  :on-mouse-down #(.preventDefault %) :on-click #(format-caption! session face)} example])
      [:select {:aria-label "Caption alignment" :value anchor
                :on-change #(swap! app-state editor/preview-caption runs (.-value (.-target %)))}
       [:option {:value "start"} "Left"]
       [:option {:value "middle"} "Centre"]
       [:option {:value "end"} "Right"]]]
     [:div.atom-actions
      [:button {:type "button" :on-click #(finish-caption! session false)} "Cancel"]
      [:button {:type "submit" :disabled (str/blank? value)} (if existing? "Apply" "Place")]]]))

(def bond-display-options
  [[:solid "Solid"] [:bold "Bold"] [:dash "Dashed"]
   [:wedge "Wedge from 1"] [:wedge-end "Wedge from 2"] [:hash "Hashed wedge from 1"] [:hash-end "Hashed wedge from 2"]
   [:wavy "Wavy"] [:hollow "Hollow wedge from 1"] [:hollow-end "Hollow wedge from 2"]])

(defn bond-choice [{:keys [app-state]} field label value options]
  [:label [:span label]
   [:select {:value (str value) :auto-focus (= field :order)
             :on-change #(let [choice (.-value (.-target %))]
                           (swap! app-state editor/preview-bond field
                                  (ffirst (filter (fn [[key]] (= choice (str key))) options))))}
    (for [[key text] options] ^{:key (str key)} [:option {:value (str key)} text])]])

(defn finish-bond! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-bond-edit) (swap! app-state dissoc :bond-edit))
  (when-not (:bond-edit @app-state) (some-> @svg-element .focus)))

(defn dimension-inputs [dimensions fields {:keys [defaults error-field help-id focus change!]}]
  [:div.atom-properties
   (for [[field label] dimensions]
     ^{:key field}
     [:label [:span label]
      [:input {:type "text" :auto-complete "off" :spell-check false
               :auto-focus (= field focus)
               :input-mode (when-not (= field :spacing) "decimal")
               :value (fields field) :placeholder (defaults field)
               :aria-describedby help-id :aria-invalid (= field error-field)
               :on-change #(change! field (.-value (.-target %)))}]])])

(defn bond-dimension-controls [{:keys [app-state id-prefix]} base fields error-field]
  (let [defaults (editor/dimension-fields editor/bond-dimensions (drawing/style base {}))]
    [:details.bond-dimensions
     [:summary "Dimensions"]
     [:p {:id (str id-prefix "-bond-dimensions-help")} "Blank fields inherit their values."]
     [dimension-inputs editor/bond-dimensions fields
      {:defaults (assoc defaults :margin "Inherited") :error-field error-field :help-id (str id-prefix "-bond-dimensions-help")
       :change! #(swap! app-state editor/preview-bond-dimension %1 %2)}]]))

(defn finish-style! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-style-edit) (swap! app-state dissoc :style-edit))
  (when-not (:style-edit @app-state) (some-> @svg-element .focus)))

(defn finish-repeat! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-repeat) (swap! app-state editor/cancel))
  (when-not (:repeat-edit @app-state) (some-> @svg-element .focus)))

(defn finish-transform! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/apply-transform-edit editor/cancel))
  (when-not (:transform-edit @app-state) (some-> @svg-element .focus)))

(defn transform-editor [{:keys [app-state] :as session} {:keys [fields preview error error-field]}]
  [:form.atom-editor.transform-editor
   {:role "dialog" :aria-label "Transform selection"
    :on-submit #(do (.preventDefault %) (finish-transform! session true))
    :on-key-down #(when (= "Escape" (.-key %)) (.preventDefault %) (.stopPropagation %) (finish-transform! session false))}
   [:div.atom-editor-heading [:strong "Transform selection"] [:span "Enter to apply · Esc to cancel"]]
   [:div.atom-properties
    (for [[field label] [[:x "Centre X (pt)"] [:y "Centre Y (pt)"] [:angle "Rotation (°)"] [:percent "Scale (%)"]]]
      ^{:key field} [:label [:span label]
                     [:input {:type "number" :step "any" :value (fields field) :auto-focus (= :x field)
                              :aria-invalid (= error-field field)
                              :on-change #(swap! app-state editor/preview-transform-edit field (.-value (.-target %)))}]])]
   (when error [:p.atom-error {:role "alert"} error])
   [:div.atom-actions
    [:button {:type "button" :on-click #(finish-transform! session false)} "Cancel"]
    [:button {:type "submit" :disabled (nil? preview)} "Apply"]]])

(defn repeat-editor [{:keys [app-state] :as session} {:keys [shape label connectivity editing? error preview]}]
  [:form.atom-editor.repeat-unit-editor
   {:role "dialog" :aria-label "Repeat unit"
    :on-submit #(do (.preventDefault %) (finish-repeat! session true))
    :on-key-down #(when (= "Escape" (.-key %)) (.preventDefault %) (.stopPropagation %) (finish-repeat! session false))}
   [:div.atom-editor-heading [:strong (if editing? "Edit repeat unit" "Repeat unit")] [:span "Enter to apply · Esc to cancel"]]
   [:div.atom-properties
    [:label [:span "Repeat label"]
     [:input {:auto-focus true :value label
              :on-change #(swap! app-state editor/preview-repeat {:label (.-value (.-target %))})}]]
    [:label [:span "Bracket shape"]
     [:select {:value (name shape)
               :on-change #(swap! app-state editor/preview-repeat {:shape (keyword (.-value (.-target %)))})}
      (when (= :mixed shape) [:option {:value "mixed"} "Mixed"])
      [:option {:value "square"} "Square"]
      [:option {:value "round"} "Round"]
      [:option {:value "curly"} "Curly"]]]
    [:label [:span "Connectivity"]
     [:select {:value (name connectivity)
               :on-change #(swap! app-state editor/preview-repeat {:connectivity (keyword (.-value (.-target %)))})}
      [:option {:value "head-to-tail"} "Head-to-tail"]
      [:option {:value "head-to-head"} "Head-to-head"]
      [:option {:value "either"} "Either or unknown"]]]]
   (when error [:p.atom-error {:role "alert"} error])
   [:div.atom-actions
    [:button {:type "button" :on-click #(finish-repeat! session false)} "Cancel"]
    [:button {:type "submit" :disabled (nil? preview)} "Apply"]]])

(defn drawing-style-editor [{:keys [app-state id-prefix] :as session} {:keys [fields error error-field]}]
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
    [:button {:type "button" :on-click #(finish-style! session false)} "Cancel"]
    [:button {:type "submit" :disabled (boolean error)} "Apply"]]])

(defn bond-editor [{:keys [app-state] :as session} {:keys [id base fields error error-field]}]
  (let [{:keys [order display display2 double-side dimensions]} fields
        {:keys [x zoom]} (:view @app-state)
        [a b] (map #(get-in base [:nodes % :pos]) (m/ends (get-in base [:bonds id])))
        left? (< (/ (+ (first a) (first b)) 2) (+ x (/ (first (:size @app-state)) (* 2 zoom))))
        displays (if (= 1 order) bond-display-options
                   (for [[type label] bond-display-options
                         :when (or (= display type) ((editor/multiple-bond-displays order) type))]
                     [type (if (and (= 2 order) (= type :wavy)) "Crossed (unknown E/Z)" label)]))
        crossed? (m/crossed-double? fields)]
    [:form.atom-editor.bond-editor
     {:role "dialog" :aria-label "Edit bond" :style (when left? {:left "auto" :right 16})
      :on-submit #(do (.preventDefault %) (finish-bond! session true))
      :on-key-down #(case (.-key %)
                      "Escape" (do (.preventDefault %) (.stopPropagation %) (finish-bond! session false))
                      "Enter" (when (= "SELECT" (.-tagName (.-target %)))
                                (.preventDefault %) (.stopPropagation %) (finish-bond! session true))
                      nil)}
     [:div.atom-editor-heading [:strong "Edit bond"] [:span "Enter to apply · Esc to cancel"]]
     [:div.atom-properties
      [bond-choice session :order "Order" order [[1 "Single"] [1.5 "Aromatic (1.5)"] [2 "Double"] [3 "Triple"]]]
      [bond-choice session :display "Stroke" display displays]
      (when (and (#{1.5 2} order) (not crossed?))
        [bond-choice session :double-side "Second stroke position" double-side
         [[nil "Automatic"] [-1 "Left of 1 → 2"] [0 "Centred"] [1 "Right of 1 → 2"]]])
      (when (and (= 2 order) (not crossed?))
        [bond-choice session :display2 "Second stroke" display2 [[nil "Inherit"] [:solid "Solid"] [:dash "Dashed"]]])]
     [bond-dimension-controls session base dimensions error-field]
     (when error [:p.atom-error {:role "alert"} error])
     [:div.atom-actions
      [:button {:type "button" :on-click #(finish-bond! session false)} "Cancel"]
      [:button {:type "submit" :disabled (boolean error)} "Apply"]]]))

(defn finish-arrow! [{:keys [app-state svg-element]} apply?]
  (if apply? (swap! app-state editor/apply-arrow) (swap! app-state dissoc :arrow-edit))
  (when-not (:arrow-edit @app-state) (some-> @svg-element .focus)))

(def arrowheads [[:none "None"] [:full "Full"] [:half-left "Half left"] [:half-right "Half right"]])

(defn arrow-choice [{:keys [app-state]} field label value options]
  [:label [:span label]
   [:select {:value (name value) :auto-focus (= field :head)
             :on-change #(swap! app-state editor/preview-arrow field (keyword (.-value (.-target %))))}
    (for [[choice label] options] ^{:key choice} [:option {:value (name choice)} label])]])

(defn arrow-dimension [{:keys [app-state]} field label value]
  [:label [:span label]
   [:input {:type "number" :step "any" :required true :value value
            :on-change #(swap! app-state editor/preview-arrow field (.-value (.-target %)))}]])

(defn arrow-editor [{:keys [app-state] :as session} {:keys [id base fields error]}]
  (let [{:keys [from to]} (get-in base [:objects id])
        {:keys [x zoom]} (:view @app-state)
        left? (< (/ (+ (first from) (first to)) 2) (+ x (/ (first (:size @app-state)) (* 2 zoom))))]
    [:form.atom-editor.arrow-editor {:role "dialog" :aria-label "Edit arrow"
                                    :style (when left? {:left "auto" :right 16})
                                    :on-submit #(do (.preventDefault %) (finish-arrow! session true))
                                    :on-key-down #(do (.stopPropagation %)
                                                      (when (= "Escape" (.-key %))
                                                        (.preventDefault %) (finish-arrow! session false)))}
     [:div.atom-editor-heading [:strong "Edit arrow"] [:span "Enter to apply · Esc to cancel"]]
     [:div.atom-properties
      [arrow-choice session :head "Head" (:head fields) arrowheads]
      [arrow-choice session :tail "Tail" (:tail fields) arrowheads]
      [arrow-choice session :head-type "Arrowhead fill" (:head-type fields) [[:solid "Solid"] [:hollow "Hollow"] [:open "Open"]]]
      [arrow-choice session :line-type "Shaft" (:line-type fields) [[:solid "Solid"] [:dash "Dashed"] [:bold "Bold"] [:wavy "Wavy"]]]
      [arrow-dimension session :line-width (if (= :bold (:line-type fields)) "Head scale (pt)" "Line width (pt)") (:line-width fields)]
      [arrow-choice session :no-go "No-reaction mark" (:no-go fields) [[:none "None"] [:cross "Cross"]]]
      (when (:equilibrium-ratio fields) [arrow-dimension session :equilibrium-ratio "Forward to reverse ratio" (:equilibrium-ratio fields)])
      (when (:shaft-spacing fields) [arrow-dimension session :shaft-spacing "Shaft gap (pt)" (:shaft-spacing fields)])]
     (when (:head-length fields)
       [:details.arrow-dimensions
        [:summary "Arrowhead dimensions"]
        [:div.atom-properties
         [arrow-dimension session :head-length "Head length (pt)" (:head-length fields)]
         [arrow-dimension session :head-center "Head inset (pt)" (:head-center fields)]
         [arrow-dimension session :head-width "Head half-width (pt)" (:head-width fields)]]])
     (when error [:p.atom-error {:role "alert"} error])
     [:div.atom-actions
      [:button {:type "button" :on-click #(finish-arrow! session false)} "Cancel"]
      [:button {:type "submit" :disabled (boolean error)} "Apply"]]]))

(defn apply-colour! [{:keys [app-state]} colour-name colour]
  (swap! app-state
         (fn [state]
           (let [document (editor/document state)
                 selection (m/expand-selection document (:selection state))]
             (if (seq selection)
               (-> state (editor/commit (m/style-items document selection {:color colour}))
                   (assoc :message (str "Applied " colour-name " to selection")))
               state)))))

(defn close-colours! [menu]
  (set! (.-open menu) false)
  (some-> (.querySelector menu "summary") .focus))

(defn colour-menu [title swatches disabled? choose!]
  [:details.drawing-colours
   {:on-key-down (fn [event]
                   (case (.-key event)
                     "Escape" (when (.-open (.-currentTarget event))
                                (.stopPropagation event)
                                (close-colours! (.-currentTarget event)))
                     ("Enter" " ") (.stopPropagation event)
                     nil))
    :on-blur (fn [event]
               (let [menu (.-currentTarget event)]
                 (when-not (.contains menu (.-relatedTarget event))
                   (set! (.-open menu) false))))}
   [:summary title]
   [:div.colour-options
    (when disabled? [:p "Select artwork to apply a colour."])
    (for [[label colour] swatches]
      ^{:key label}
      [:button {:type "button" :disabled disabled? :title colour
                :on-click (fn [event]
                            (close-colours! (.closest (.-currentTarget event) "details"))
                            (choose! label colour))}
       [:span.colour-swatch {:style {:background-color colour} :aria-hidden true}] label])]])

(defn editor-view [{:keys [app-state svg-element attach-canvas id-prefix] :as session} label]
  (let [state @app-state document (editor/document state)
        inspector? (or (:style-edit state) (:repeat-edit state) (:transform-edit state))
        export-format (:export-format state :svg)
        {:keys [x y zoom]} (:view state) [width height] (:size state)]
    [:div.molsketch-editor {:on-key-down #(key-down! session %)
                           :on-key-up #(key-up! session %)
                           :on-paste #(paste! session %)
                           :on-blur #(when-not (and (some-> (.-relatedTarget %) .-nodeType)
                                                      (.contains (.-currentTarget %) (.-relatedTarget %)))
                                       (leave-editor! app-state))
                           :on-pointer-down-capture #(when (:nudge @app-state) (swap! app-state editor/finish-nudge))}
     [:header [:div.brand "molsketch" [:span "a chemical drawing workspace"]]
      [:nav {:aria-label "Drawing files" :inert (when inspector? "")}
       [:button {:on-click #(new-drawing! session)} "New"]
       [:label.button "Open" [:input {:type "file" :accept ".cdx,.cdxml,.molsketch,.edn,.svg,.mol,.sdf,.smi,.smiles" :style {:display "none"}
                                      :on-change #(let [input (.-target %)]
                                                    (load-file! session (aget (.-files input) 0))
                                                    (set! (.-value input) ""))}]]
       [:button {:on-click #(copy! session)} "Copy SVG"]
       [:button {:on-click #(copy-smiles! session) :title "Copy SMILES (⌘/Ctrl-Shift-C)"} "Copy SMILES"]
       [:select {:aria-label "Export format" :value (name export-format)
                 :on-change #(swap! app-state assoc :export-format (keyword (.-value (.-target %))))}
        (for [[value label] [[:svg "SVG"] [:emf "EMF"] [:pdf "PDF"] [:cdx "CDX"] [:cdxml "CDXML"] [:mol "MOL"] [:sdf "SDF"] [:smiles "SMILES"]]]
          ^{:key value} [:option {:value (name value)} label])]
       (if (= :pdf export-format)
         [:button {:on-click #(print! session) :title "Print or save a vector PDF (⌘/Ctrl-P)"} "Print / PDF"]
         [:button {:on-click #(save! session export-format)} (str "Save " (str/upper-case (name export-format)))])
       [:button {:on-click #(save! session :native)} "Save drawing"]
       [:button {:on-click #(template-panel/open! app-state) :title "Drawing templates (Shift-T)"} "Templates…"]]]
     (if-let [draft (:reaction-edit state)]
       [reaction-panel/panel draft
        (fn [f & args] (apply swap! app-state update :reaction-edit f args))
        #(finish-reaction! session %) #(fit! session)]
       [:div.toolbar {:role "toolbar" :aria-label "Drawing tools" :inert (when inspector? "")}
      [tool-button session :select "Select" "V"] [tool-button session :lasso "Lasso" "U"] [tool-button session :bond "Bond" "B"]
      [tool-button session :chain "Chain" "J"]
      [tool-button session :ring "Ring" "6"] [tool-button session :bridge "Bridge" "Shift-B"] [tool-button session :arrow "Arrow" "A"]
      [tool-button session :curve "Curve" "Q"] [tool-button session :text "Text" "T"]
      (when (= :ring (:tool state))
        [:<> [:select {:aria-label "Ring size" :value (:ring-size state 6)
                       :on-change #(swap! app-state assoc :ring-size (js/parseInt (.-value (.-target %))))}
              (for [n (range 3 13)] ^{:key n} [:option {:value n} (str n " atoms")])]
         [:label.ring-alternating [:input {:type "checkbox" :checked (boolean (:alternating state))
                                          :on-change #(swap! app-state assoc :alternating (.-checked (.-target %)))}]
          "Alternating"]])
      (when (= :bridge (:tool state))
        [:<>
         [:select {:aria-label "Bridge length" :value (:bridge-length state 1)
                   :on-change #(swap! app-state editor/bridge-option :bridge-length (js/parseInt (.-value (.-target %))))}
          (for [n (range 1 (inc bridges/max-atoms))]
            ^{:key n} [:option {:value n} (str n (if (= 1 n) " bridge atom" " bridge atoms"))])]
         [:select {:aria-label "Bridge element" :value (name (:bridge-element state :C))
                   :on-change #(swap! app-state editor/bridge-option :bridge-element (keyword (.-value (.-target %))))}
          (for [element ["C" "N" "O" "S"]]
            ^{:key element} [:option {:value element} element])]
         [:button {:on-click #(swap! app-state editor/place-bridge)
                   :disabled (or (:gesture state) (not (get-in state [:bridge :result :document])))}
          "Place bridge"]])
      [:button {:on-click #(edit-atom! session) :title "Edit atom or label (Enter)"} "Atom…"]
      (when-let [id (editor/selected-bond (assoc state :hover nil))]
        [:button {:on-click #(swap! app-state editor/begin-bond-edit id)
                  :title "Edit the selected bond (Enter)"} "Bond…"])
      (when (and (seq (:selection state)) (seq (editor/stereo-selection state)))
        [:button {:on-click #(swap! app-state editor/begin-stereo-edit) :title "Edit stereo groups (Shift-S)"} "Stereo…"])
      (when-let [id (editor/selected-arrow (assoc state :hover nil))]
        [:button {:on-click #(swap! app-state editor/begin-arrow-edit)
                  :title "Edit the selected arrow (Enter)"}
         (if (= :equilibrium (get-in document [:objects id :arrow-type])) "Equilibrium…" "Arrow…")])
      (when (and (not (:atom-edit state)) (seq (m/selection-nodes document (:selection state))))
        [:<>
         [:button {:on-click #(swap! app-state editor/begin-condensation) :title "Condense selected fragment (Shift-E)"} "Condense…"]
         [:button {:on-click #(swap! app-state editor/begin-repeat) :title "Create or edit selected repeat unit (Shift-P)"} "Repeat unit…"]])
      (when (and (not (:atom-edit state)) (seq (abbreviations/expandable-ids document (:selection state))))
        [:button {:on-click #(swap! app-state editor/expand-abbreviations) :title "Expand selected abbreviations (E)"} "Expand"])
      [:select {:aria-label "Arrange selection" :value "" :disabled (empty? (:selection state))
                :on-change #(let [value (.-value (.-target %))
                                  [_ _ operation argument] (first (filter (fn [[key]] (= key value)) arrangement-options))]
                              (when operation (swap! app-state editor/arrange-selection operation argument)))}
       [:option {:value ""} "Arrange…"]
       (for [[key text] arrangement-options] ^{:key key} [:option {:value key} text])]
      (when (= :curve (:tool state))
        [:select {:aria-label "Curve shape" :value (name (:curve-shape state :circular))
                  :on-change #(swap! app-state assoc :curve-shape (keyword (.-value (.-target %))))}
         [:option {:value "circular"} "Circular"]
         [:option {:value "bezier"} "Bézier"]])
      (when (#{:arrow :curve} (:tool state))
        [:select {:aria-label "Arrow style" :value (name (:arrow-style state :normal))
                  :on-change #(swap! app-state assoc :arrow-style (keyword (.-value (.-target %))))}
         (for [[value label] [[:normal "Reaction"] [:both "Resonance"] [:equilibrium "Equilibrium"]
                              [:fishhook "Fishhook"] [:wavy "Wavy line"] [:no-go "No reaction"]]]
           ^{:key value} [:option {:value (name value)} label])])
      [:span.separator]
      [:button {:on-click #(swap! app-state editor/undo) :disabled (empty? (get-in state [:history :past]))} "Undo"]
      [:button {:on-click #(swap! app-state editor/redo) :disabled (empty? (get-in state [:history :future]))} "Redo"]
      [:button {:on-click #(fit! session)} "Fit"]
      [:button {:on-click #(swap! app-state editor/begin-style-edit)
                :disabled (boolean (:style-edit state)) :title "Drawing style (Shift-M)"} "Drawing style…"]
      [colour-menu "Colour…" m/drawing-colours (empty? (:selection state)) #(apply-colour! session %1 %2)]
      [colour-menu "Ring fill…" (conj ring-fills/palette ["Clear fill" nil]) false
       (fn [_ colour]
         (swap! app-state editor/arm-ring-fill colour)
         (some-> @svg-element .focus))]
      [:button {:on-click #(clean! session) :title "Clean up geometry (L)"} "Clean"]
      [:select {:aria-label "Aromatic depiction" :value ""
                :on-change #(depict-aromatic! session (keyword (.-value (.-target %))))}
       [:option {:value "" :disabled true} "Aromatic…"]
       [:option {:value "circle"} "Delocalised rings"]
       [:option {:value "bonds"} "Bond lines"]]
      [:button {:on-click #(swap! app-state assoc :structure-input {:value "" :position (insert-position session)})
                :title "Insert SMILES or chemical text (⌘/Ctrl-K)"} "Insert…"]
      (when (some (fn [[kind id]] (and (= kind :objects) (= :arrow (get-in document [:objects id :kind])))) (:selection state))
        [:button {:on-click #(swap! app-state editor/link-reaction) :title "Link selected reaction artwork (Shift-R)"} "Link reaction"])
      [:button {:on-click #(begin-reaction! session) :title "Edit reaction schemes (R)"} "Reaction…"]
      [:button {:on-click #(agent-panel/open! app-state) :title "Drawing commands (⌘/Ctrl-Shift-K)"} "Commands…"]
      (when (editor/import-placement? state)
        [:button {:aria-pressed (boolean (get-in state [:template :matched?]))
                  :class (when (get-in state [:template :matched?]) "active")
                  :title "Match bond dimensions and typography to this drawing (Shift-M)"
                  :on-click #(do (swap! app-state editor/toggle-import-style) (some-> @svg-element .focus))}
         "Match drawing style"])
      [:span.zoom (str (js/Math.round (* zoom 100)) "%")]])
     [:div.canvas-wrap
      [:svg.canvas {:ref attach-canvas :role "application" :aria-label (or label "Chemical structure editor")
                    :class (cond (= :transform (get-in state [:gesture :mode])) "transforming"
                                 (:reaction-edit state) "reaction-pick"
                                 (= :lasso (:tool state)) "lasso"
                                 (= :ring-fill (:tool state)) "ring-fill")
                    :style (when (or inspector? (:atom-edit state) (:bond-edit state) (:arrow-edit state) (:text-edit state))
                             {:pointer-events "none"})
                    :tab-index 0 :viewBox (str x " " y " " (/ width zoom) " " (/ height zoom))
                    :on-context-menu #(.preventDefault %)
                    :on-pointer-down #(do (.preventDefault %) (.focus (.-currentTarget %))
                                          (.setPointerCapture (.-currentTarget %) (.-pointerId %))
                                          (if (and (= :text (:tool @app-state)) (nil? (:reaction-edit @app-state)))
                                            (let [p (point session %) state @app-state]
                                              (swap! app-state editor/begin-caption p
                                                     (editor/caption-id (editor/document state) (editor/target state p))))
                                            (swap! app-state editor/pointer-down (point session %) (modifiers session %))))
                    :on-pointer-move #(swap! app-state editor/pointer-move (point session %) (modifiers session %))
                    :on-pointer-leave #(when-not (:gesture @app-state)
                                         (swap! app-state (fn [state]
                                                            (cond-> (assoc state :hover nil)
                                                              (not (editor/import-placement? state))
                                                              (dissoc :template-point :template-preview)))))
                    :on-pointer-up #(when (:gesture @app-state) (swap! app-state editor/pointer-up (point session %) (modifiers session %)))
                    :on-pointer-cancel #(swap! app-state editor/cancel)
                    :on-double-click #(let [target (editor/target @app-state (point session %))]
                                        (when (and (not (:reaction-edit @app-state)) (= :nodes (first target)))
                                          (let [document (current session)
                                                atoms (map (fn [id] [:nodes id]) (m/component document (second target)))
                                                component (m/expand-selection document (set atoms))]
                                            (swap! app-state update :selection (fn [selection]
                                                                                (if (.-shiftKey %) (into selection component) component))))))
                    :on-wheel #(let [p (point session %) factor (js/Math.exp (* -0.001 (.-deltaY %)))
                                     old-zoom (get-in @app-state [:view :zoom]) new-zoom (max 0.2 (min 20 (* old-zoom factor)))
                                     ratio (/ old-zoom new-zoom)]
                                 (.preventDefault %)
                                 (swap! app-state update :view
                                        (fn [{:keys [x y] :as view}]
                                          (assoc view :zoom new-zoom :x (+ (first p) (* (- x (first p)) ratio))
                                                 :y (+ (second p) (* (- y (second p)) ratio))))))
                    :on-drag-over #(.preventDefault %)
                    :on-drop #(drop! session %)}
       (let [preview (case (:tool state)
                       :template (:template-preview state)
                       :bridge (when-not (:gesture state) (get-in state [:bridge :result]))
                       nil)]
         [:<>
          (drawing/structure (or (:document preview) document))
          (when (and (= :template (:tool state)) (:template-point state) (nil? (:gesture state)) (nil? preview))
            (let [{:keys [fragment angle import-source]} (:template state)
                  positioned (if import-source templates/positioned-import templates/positioned)]
              [:g {:opacity 0.45 :pointer-events "none"}
               (drawing/structure (positioned fragment (:template-point state) angle))]))
          (cond
            (:reaction-edit state) [reaction-panel/overlay document (:reaction-edit state) zoom]
            (:bond-edit state) [bond-end-labels document (get-in state [:bond-edit :id]) zoom]
            :else [overlay document (cond-> state (:target preview) (assoc :hover (:target preview)))])])]
      (when (:atom-edit state) [atom-editor session])
      (when-let [edit (:bond-edit state)] [bond-editor session edit])
      (when-let [edit (:style-edit state)] [drawing-style-editor session edit])
      (when-let [edit (:repeat-edit state)] [repeat-editor session edit])
      (when-let [edit (:transform-edit state)] [transform-editor session edit])
      (when-let [edit (:arrow-edit state)] [arrow-editor session edit])
      (when (:agent-edit state) [agent-panel/panel app-state #(some-> @svg-element .focus)])
      (when-let [edit (:text-edit state)] [caption-editor session edit])
      (when (and (empty? (:nodes document)) (empty? (:objects document)) (not (editor/import-placement? state)))
        [:div.empty-hint "B — draw a bond. 6 — place a ring. Paste SMILES or drop a drawing."])]
     (when (:template-panel state) [template-panel/panel session])
     (when-let [edit (:stereo-edit state)] [stereo-editor session edit])
     (when-let [edit (:condense-edit state)] [condensation-dialog session edit])
     (when-let [{:keys [value position]} (:structure-input state)]
       [:div.dialog-shade
        [:form.structure-dialog {:role "dialog" :aria-label "Insert a structure"
                                  :on-submit #(do (.preventDefault %) (submit-structure! session value position false))}
         [:label {:for (str id-prefix "-chemical-input")} "Insert a structure"]
         [:textarea {:id (str id-prefix "-chemical-input") :auto-focus true :value value :placeholder "Paste SMILES, a MOL/SDF record, or molsketch SVG"
                     :on-change #(swap! app-state assoc-in [:structure-input :value] (.-value (.-target %)))
                     :on-key-down #(when (= "Escape" (.-key %))
                                     (.preventDefault %) (.stopPropagation %)
                                     (swap! app-state dissoc :structure-input) (some-> @svg-element .focus))}]
         [:div [:button {:type "button" :on-click #(do (swap! app-state dissoc :structure-input) (some-> @svg-element .focus))} "Cancel"]
          [:button {:type "button" :disabled (str/blank? value)
                    :on-click #(submit-structure! session value position true)} "Preview placement"]
          [:button {:type "submit" :disabled (str/blank? value)} "Insert"]]]])
     [:footer [:span {:role "status"} (or (editor/join-status state) (editor/transform-status state)
                                              (when (= :template (:tool state))
                                                (get-in state [:template-preview :error]))
                                              (when (= :bridge (:tool state))
                                                (or (get-in state [:gesture :bridge-result :error])
                                                    (get-in state [:bridge :result :error])))
                                              (:message state))]
      [:span (str (count (:nodes document)) (if (= 1 (count (:nodes document))) " atom · " " atoms · ")
                  (count (:bonds document)) (if (= 1 (count (:bonds document))) " bond" " bonds")
                  (when (seq (:objects document)) (str " · " (count (:objects document))
                                                       (if (= 1 (count (:objects document))) " object" " objects")))
                  (when-let [steps (seq (mapcat val (:schemes document)))]
                    (str " · " (count steps) (if (= 1 (count steps)) " reaction step" " reaction steps"))))]]]))
