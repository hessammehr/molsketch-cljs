(ns molsketch-cljs.item-menu
  (:require [clojure.string :as str]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.alternative-groups :as alternatives]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chairs :as chairs]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as reaction-edit]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.shortcuts :as shortcuts]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.tool-icons :as tool-icons]
            [molsketch-cljs.util :as v]))

(def elements
  [[:C "Carbon"] [:N "Nitrogen"] [:O "Oxygen"] [:S "Sulfur"] [:P "Phosphorus"]
   [:F "Fluorine"] [:Cl "Chlorine"] [:Br "Bromine"] [:I "Iodine"]])

(defn keyboard-target [state]
  (let [items (editor/active-selection state)]
    (when (= 1 (count items)) (first items))))

(defn- target-position [document [kind id]]
  (case kind
    :nodes (get-in document [:nodes id :pos])
    :bonds (when-let [bond (get-in document [:bonds id])]
             (let [[a b] (map #(get-in document [:nodes % :pos]) (m/ends bond))]
               (when (and a b) (v/scale (v/translate a b) 0.5))))
    :objects (when (get-in document [:objects id])
               (let [[left top right bottom] (drawing/bounds document [] [id])]
                 [(/ (+ left right) 2) (/ (+ top bottom) 2)]))
    nil))

(defn- branch-preview-box [document target]
  (when (and (= :nodes (first target)) (not (get-in document (into target [:abbreviation :ports]))))
    (try
      (let [{:keys [document bonds]} (editor/build-branches document (second target) {:allow-overlap? true})
            ink (keep #(drawing/bond-ink-box (drawing/bond document %)) bonds)]
        (when (seq ink) (v/points-box (mapcat v/box-corners ink))))
      (catch :default _ nil))))

(defn- nearby-crossings [document targets point view]
  (let [bonds (into #{} (keep (fn [[kind id]] (when (= kind :bonds) id))) targets)]
    (when (and point (> (count bonds) 1))
      (let [radius (min (/ 8 (:zoom view)) (/ (get-in document [:style :bond-length]) 3))]
        (filterv (fn [{:keys [over under at]}]
                   (and (bonds over) (bonds under) (<= (v/distance at point) radius)))
                 (drawing/bond-crossings document))))))

(defn open! [state targets point & [allow-overlap?]]
  (when (and (not (#{:bridge :template} (:tool @state)))
             (not-any? @state [:gesture :alignment :branch-edit :reaction-edit :reaction-extension :atom-edit :bond-edit :arrow-edit
                               :style-edit :text-edit :caption-format :math-edit :stereo-edit :repeat-edit :transform-edit :condense-edit
                               :template-panel :structure-input :import-request :structure-preview :alternative-edit :sdf-edit]))
    (let [snapshot @state]
      (if-let [mark (when point (editor/atom-mark-at snapshot point))]
        (do (swap! state assoc :item-menu {:atom-mark mark :anchor (:pos mark)}) true)
        (let [document (editor/document snapshot)
              targets (filterv #(get-in document %) targets)
              pointed (first targets)
              ring (when point
                     (:face (editor/ring-interior-at snapshot point pointed)))
              target (when-not ring pointed)
              circle-face (editor/circle-face-at snapshot point pointed ring)]
          (when (or target ring)
            (when-let [anchor (or point (target-position document target))]
              (swap! state assoc :item-menu {:target target :targets (when target targets) :ring ring :circle-face circle-face
                                            :ring-scopes (when ring (editor/ring-selection-scopes document ring))
                                            :allow-overlap? allow-overlap?
                                            :crossings (when target (nearby-crossings document targets point (:view snapshot)))
                                            :anchor anchor :branch-preview-box (branch-preview-box document target)})
              true)))))))

(defn open-keyboard! [state allow-overlap?]
  (let [snapshot @state
        mark (editor/selected-symbol snapshot)
        target (keyboard-target snapshot)
        point (editor/pointer-position snapshot)]
    (cond
      (:atom mark) (open! state [] (:pos mark) allow-overlap?)
      (and point (or (nil? target) (= target (:hover snapshot))))
      (open! state (editor/targets-at snapshot point) point allow-overlap?)
      target (open! state [target] nil allow-overlap?))))

(defn open-reaction-caption! [state point]
  (when-not (some @state [:gesture :text-edit])
    (when-let [id (editor/reaction-caption-at @state point)]
      (swap! state assoc :item-menu {:reaction-caption id :point point :anchor point})
      true)))

(defn- close! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :item-menu)
  (some-> @svg-element .focus))

(defn- choose! [{:keys [app-state svg-element]} selection change! dialog?]
  (swap! app-state #(cond-> (-> % (dissoc :item-menu) (assoc :hover nil))
                      selection (assoc :selection selection)))
  (change!)
  (when-not dialog? (some-> @svg-element .focus)))

(defn- allow-overlap! [app-state event]
  (when (= "Alt" (.-key event))
    (swap! app-state #(if (:item-menu %) (assoc-in % [:item-menu :allow-overlap?] (.-altKey event)) %))))

(defn- chemistry-shortcut [state event]
  (let [alt? (.-altKey event)
        key (shortcuts/drawing-key (.-key event) (.-code event) alt?)]
    (when-not (or (.-metaKey event) (.-ctrlKey event) (.-isComposing event)
                  (and alt? (not (#{"0" "1" "2" "3" "9"} key))))
      (let [[kind id :as target] (get-in state [:item-menu :target])
            shift? (.-shiftKey event)
            element (when (= :nodes kind) (shortcuts/atom-element key shift?))
            properties (shortcuts/bond-properties key shift?)
            side (when-not shift? (shortcuts/double-side key))
            charge (shortcuts/charge-delta key)
            item (get-in (editor/document state) target)]
        (case kind
          :nodes (cond element [editor/set-atom-key-element target element]
                       properties [editor/sprout-bond id properties alt?]
                       (= "0" key) [editor/sprout-bond id nil alt?]
                       (= "9" key) [editor/add-branches id alt?]
                       charge [editor/adjust-charge charge true]
                       (= "." key) [editor/cycle-radical])
          :bonds (cond properties [editor/set-bond-at id (get-in state [:item-menu :anchor]) properties]
                       (and (some? side) (m/positionable-double? item)) [editor/set-bond {:double-side side} [id]]
                       (= "9" key) [editor/graft-ring 6 false alt? target])
          :objects (when (and charge (= :bracket (:kind item))) [editor/adjust-charge charge true target])
          nil)))))

(defn- shortcut-button [root ^js event]
  (when-not (or (.-metaKey event) (.-ctrlKey event) (some-> event .-nativeEvent .-isComposing))
    (let [key (str/lower-case (.-key event))
          shift? (.-shiftKey event)
          alt? (.-altKey event)
          shortcut (cond
                     (and (not shift?) (not alt?) (#{"delete" "backspace"} key)) "Delete"
                     (and (not shift?) (not alt?) (= key "e")) "E"
                     (and (not shift?) (not alt?) (= key "t")) "T"
                     (and alt? (not shift?) (or (= key "s") (= "KeyS" (.-code event)))) "Alt+S"
                     (and shift? (not alt?) (= key "i")) "Shift+I")]
      (when shortcut
        (.querySelector root (str "button[aria-keyshortcuts='" shortcut "']"))))))

(defn- key-down! [{:keys [app-state open-shortcuts!] :as session} event]
  (.stopPropagation event)
  (allow-overlap! app-state event)
  (let [key (.-key event)
        root (.-currentTarget event)
        delta ({"ArrowDown" 1 "ArrowUp" -1 "ArrowRight" 1 "ArrowLeft" -1} key)
        button (shortcut-button root event)
        action (chemistry-shortcut @app-state event)]
    (cond
      (= "Escape" key) (do (.preventDefault event) (close! session))
      (and (= "?" key) (not (or (.-metaKey event) (.-ctrlKey event) (.-altKey event))) (open-shortcuts!))
      (.preventDefault event)
      button (do (.preventDefault event)
                 (when-not (.-repeat event) (.click button)))
      action (do (.preventDefault event)
                 (when-not (.-repeat event)
                   (choose! session #{(get-in @app-state [:item-menu :target])}
                            #(apply swap! app-state action) false)))
      (or delta (#{"Home" "End"} key))
      (let [buttons (vec (array-seq (.querySelectorAll root "button")))
            index (or (first (keep-indexed #(when (identical? %2 (.-target event)) %1) buttons)) 0)
            to (case key "Home" 0 "End" (dec (count buttons)) (mod (+ index delta) (count buttons)))]
        (.preventDefault event)
        (some-> (get buttons to) .focus)))))

(defn- menu-attrs [{:keys [app-state] :as session} style label context]
  {:role "menu" :aria-label label :style style :data-shortcut-context (some-> context name)
   :on-key-down #(key-down! session %)
   :on-key-up #(allow-overlap! app-state %)
   :on-mouse-down (fn [event]
                    (when (= 0 (.-button event))
                      (when-let [button (.closest (.-target event) "button")]
                        ;; WebKit can blur the menu at mouse-down without focusing the button.
                        (.preventDefault event)
                        (.focus button #js {:preventScroll true}))))
   :on-blur (fn [event]
              (let [root (.-currentTarget event)
                    to (.-relatedTarget event)]
                (when-not (and (instance? js/Element to)
                               (or (.contains root to)
                                   (and (.closest to ".shortcuts-list")
                                        (.contains (.closest root ".molsketch-editor") to))))
                  (swap! app-state dissoc :item-menu))))})

(defn atom-mark-panel [{:keys [app-state] :as session} {:keys [style atom-mark]}]
  (let [{:keys [atom symbol pos]} atom-mark
        state @app-state
        mark-name (annotations/mark-name symbol)
        choose (fn [edit! dialog?]
                 (choose! session nil #(swap! app-state (fn [state]
                                                          (let [selected (editor/select-symbol state atom-mark)]
                                                            (or (edit! selected) selected))))
                          dialog?))]
    [:div.item-menu (menu-attrs session style (str (str/capitalize mark-name) " options") nil)
     [:button {:type "button" :role "menuitem" :auto-focus true :title "T" :aria-keyshortcuts "T"
               :on-click #(choose (fn [state] (editor/begin-atom-edit (assoc state :hover [:nodes atom]) pos)) true)}
      "Edit atom label…"]
     (when (= :lone-pair symbol)
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose editor/reset-lone-pair-position false)}
        "Restore automatic position"])
     (when (and (= "charge" mark-name) (seq (editor/charge-notation-targets (editor/select-symbol state atom-mark))))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose editor/toggle-charge-notation false)}
        (if (annotations/circled-charge? (get-in (editor/document state) [:nodes atom]))
          "Use plain formal charge" "Use circled formal charge")])
     [:button {:type "button" :role "menuitem" :title "Delete" :aria-keyshortcuts "Delete"
               :on-click #(choose editor/delete-symbol false)}
      (str "Remove " mark-name)]]))

(defn- reaction-selection-actions [{:keys [app-state] :as session} document target]
  (let [{:keys [step route]} (reactions/artwork-scopes document target)
        open! (fn []
                (choose! session nil #(swap! app-state (fn [state] (or (editor/begin-linked-reaction state target) state))) false))
        pick! (fn [scope]
                (choose! session nil
                         #(swap! app-state (fn [state] (or (editor/select-reaction-artwork state target scope false) state)))
                         false))]
    [:<>
     (when route
       [:button {:type "button" :role "menuitem" :on-click open!}
        (if step "Edit reaction step…" "Edit reaction route…")])
     (when step
       [:button {:type "button" :role "menuitem"
                 :title (when (= :objects (first target)) "Space over the artwork")
                 :on-click #(pick! :step)}
        "Select reaction step"])
     (when (> (count route) 1)
       [:button {:type "button" :role "menuitem" :title "Shift+Space over the artwork"
                 :on-click #(pick! :route)}
        "Select reaction route"])]))

(defn- arrow-actions [{:keys [app-state] :as session} target autofocus? edit!]
  (let [id (second target)
        document (editor/document @app-state)
        selection (editor/selected-arrow-ids @app-state)
        {:keys [steps active] :as linked} (reactions/linked-step document id)
        step (get steps active)
        open-end (reaction-edit/open-participant-end document id)
        endpoints (for [end [:from :to]
                        :let [opening (when (= end (:end open-end)) open-end)
                              participant (or opening (reaction-geometry/reaction-end document id end))]
                        :when participant]
                    [end (if opening :connect-participant :replace-participant)
                     (str (if opening "Connect " "Replace ") (name (:side participant)) "…")])]
    [:<>
     [:button {:type "button" :role "menuitem" :title "Enter" :auto-focus autofocus?
               :on-click #(choose! session #{target} edit! true)}
      "Edit arrow…"]
     (when (and (next selection) (some #{id} selection))
       [:button {:type "button" :role "menuitem" :title "Enter over a selected arrow"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-selected-arrow-edit)) true)}
        "Edit selected arrows…"])
     (when (some (fn [[other object]] (and (not= id other) (= :arrow (:kind object)))) (:objects document))
       [:button {:type "button" :role "menuitem"
                 :title "Sample colour, width and shaft pattern from an arrow"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-arrow-stroke-match id)) false)}
        "Match arrow stroke…"])
     (when (and (nil? linked) (reaction-edit/linkable-arrow? document id))
       [:button {:type "button" :role "menuitem" :title "Review suggested molecules and conditions"
                 :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-reaction true)) false)}
        "Link reaction step…"])
     [reaction-selection-actions session document target]
     (when (seq endpoints)
       [:div.item-arrow-ends {:role "group" :aria-label "Reaction endpoints"}
        (for [[end operation label] endpoints]
          ^{:key end}
          [:button {:type "button" :role "menuitem"
                    :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-step-placement id operation end)) false)}
           label])])
     (when (and (seq (:reactants step)) (seq (:products step)))
       [:button {:type "button" :role "menuitem" :title "R, then 7 over the arrow"
                 :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-atom-maps id)) false)}
        "Map reaction atoms…"])
     (when (= id (reactions/single-participant-arrow document step))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-step-placement id :insert-intermediate)) false)}
        "Insert intermediate…"])
     (when (and (= id (reactions/participant-arrow document step))
                (reactions/unlinkable-step document id) (seq (reaction-geometry/removable-participants step)))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-step-placement id :unlink-participant)) false)}
        "Unlink participant…"])
     (when (and linked (reactions/unlinkable-step document id))
       [:button {:type "button" :role "menuitem" :title "Keep the arrow, molecules, and captions on the canvas"
                 :on-click #(choose! session #{target} (fn [] (swap! app-state editor/unlink-reaction-step id)) false)}
        "Unlink reaction step"])]))

(defn- bond-types [bond options previews set-type! & [edit selected-edit]]
  [:div.item-bond-types {:role "group" :class (when edit "item-common-bonds")
                         :aria-label (if edit "Common bond actions" "Other bond types")}
   selected-edit
   edit
   (for [[label properties shortcut] options]
     ^{:key label}
     [:button {:type "button" :role "menuitem"
               :aria-label label :aria-keyshortcuts shortcut :title (cond-> label shortcut (str " · " shortcut))
               :aria-current (when (= properties {:order (:order bond 1) :display (:display bond :solid)}) true)
               :on-click #(set-type! properties)}
      (previews label)])])

(defn bond-screen-angle [document bond]
  (let [[a b] (map #(get-in document [:nodes % :pos]) (m/ends bond))]
    (- (v/angle (v/displacement a b)))))

(defn second-stroke-icon [angle position]
  (if (nil? position) "Auto"
    [:svg.second-stroke-icon {:viewBox "0 0 28 24" :width 28 :height 24 :aria-hidden true}
     [:g {:transform (str "rotate(" angle " 14 12)") :stroke "currentColor" :stroke-width 1.6
          :stroke-linecap "round"}
      (for [[y inset] (if (zero? position) [[10 0] [14 0]] [[12 0] [(+ 12 (* 5 position)) 4]])]
        ^{:key y} [:line {:x1 (+ 5 inset) :x2 (- 23 inset) :y1 y :y2 y}])]]))

(defn- second-stroke-positions [app-state document target bond choose]
  (let [angle (bond-screen-angle document bond)
        preview! (fn [option] (swap! app-state #(if (:item-menu %) (assoc-in % [:item-menu :stroke-position] option) %)))]
    [:div.item-stroke-positions {:role "group" :aria-label "Second stroke position"
                                 :on-pointer-leave #(preview! nil)}
     (for [[position label shortcut] [[nil "Automatic placement"] [-1 "Left of bond" "L"]
                                       [0 "Centred on bond" "C"] [1 "Right of bond" "R"]]
           :let [option [target position]]]
       ^{:key label}
       [:button {:type "button" :role "menuitemradio" :aria-label label :aria-keyshortcuts shortcut
                 :title (cond-> label shortcut (str " · " shortcut))
                 :aria-checked (= position (:double-side bond))
                 :on-pointer-enter #(preview! option) :on-focus #(preview! option) :on-blur #(preview! nil)
                 :on-click #(choose (fn [state] (editor/set-bond state {:double-side position})))}
        (second-stroke-icon angle position)])]))

(defn- branch-sprout-action [app-state atom choose]
  (let [preview! (fn [show? alt?]
                   (swap! app-state
                          #(if (:item-menu %)
                             (cond-> (assoc-in % [:item-menu :add-branches?] show?)
                               (some? alt?) (assoc-in [:item-menu :allow-overlap?] alt?))
                             %)))]
    [:button {:type "button" :role "menuitem" :title "9 · Hold Alt to allow overlap" :aria-keyshortcuts "9 Alt+9"
              :on-pointer-enter #(preview! true (.-altKey %)) :on-focus #(preview! true nil)
              :on-pointer-leave #(preview! false nil) :on-blur #(preview! false nil)
              :on-click (fn [event]
                          (choose (fn [] (swap! app-state editor/add-branches atom (.-altKey event))) false))}
     "Add branches"]))

(defn- selection-preview-attrs [app-state items]
  (let [preview! (fn [items]
                   (swap! app-state #(cond-> % (:item-menu %) (assoc-in [:item-menu :selection-preview] items))))]
    {:on-pointer-enter #(preview! items) :on-focus #(preview! items)
     :on-pointer-leave #(preview! nil) :on-blur #(preview! nil)}))

(defn- ring-selection-actions [{:keys [app-state] :as session} document
                               {:keys [ring partial-ring? system]} selection]
  (let [selection (m/expand-selection document selection)
        add? (and (seq selection) (not-every? #(editor/in-selection? document selection %) ring))]
    [:<>
     (for [[label title items message]
           [["Select ring" "Select the atoms and bonds of this ring" (when partial-ring? ring) "Ring selected"]
            ["Add ring to selection" "Keep the existing selection and add this ring"
             (when add? (into selection ring)) "Ring added to selection"]
            ["Select ring system" "Select fused, spiro and bridged rings without their branches"
             system "Ring system selected"]]
           :when items]
       ^{:key label}
       [:button (assoc (selection-preview-attrs app-state items)
                       :type "button" :role "menuitem" :title title
                       :on-click #(choose! session nil
                                           (fn [] (swap! app-state editor/select-ring-items items message)) false))
        label])]))

(defn- chemical-match-actions [{:keys [app-state] :as session} document target selected]
  (when-let [matches (selection/chemical-matches document target)]
    (let [scoped (when (next selected) (selection/chemical-matches document target selected))
          atom? (= :nodes (first target))
          noun (if atom? "atoms" "bonds")
          criterion (if atom? (str "element " (name (get-in document (conj target :elem) :C))) "order and bond type")]
      [:<>
       (for [[items in-selection? label scope] [[matches false (str "Select matching " noun) "in the drawing"]
                                               [scoped true (str "Keep matching " noun " in selection") "in the selection"]]
             :when (and (seq items) (not= items selected)
                        (if in-selection? (and (items target) (not= matches scoped)) (next matches)))]
         ^{:key label}
         [:button (assoc (selection-preview-attrs app-state items)
                         :type "button" :role "menuitem"
                         :title (str (count items) " with the same " criterion " " scope)
                         :on-click #(choose! session nil (fn [] (swap! app-state editor/select-matching-chemistry target in-selection?)) false))
          label])])))

(defn- molecule-actions [{:keys [app-state] :as session} document target clean! properties! & [autofocus?]]
  (let [choose #(choose! session #{target} %1 %2)]
    [:<>
     [:button {:type "button" :role "menuitem" :class "item-inspector" :auto-focus autofocus?
               :title "Shift+V" :on-click #(choose (fn [] (swap! app-state editor/select-molecule target false)) false)}
      "Select molecule"]
     [reaction-selection-actions session document target]
     [:button {:type "button" :role "menuitem"
               :on-click #(choose! session nil (fn [] (properties! #{target})) true)}
      "Molecular properties…"]
     [:button {:type "button" :role "menuitem"
               :on-click #(choose (fn [] (swap! app-state editor/begin-sdf-edit target)) true)}
      "SDF data…"]
     (when (reaction-geometry/linked-reagent document target)
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/unlink-condition target)) false)}
        "Unlink reaction reagent"])
     (when (or (= :bonds (first target)) (seq (m/incident-bonds document (second target))))
       [:button {:type "button" :role "menuitem" :on-click #(choose clean! false)}
        "Clean up molecule…"])]))

(defn- atom-bond-actions [{:keys [app-state] :as session} target multiple? order-actions options previews edit! clean! branch-preview! stereo! cip! properties! chair!]
  (let [state @app-state
        document (editor/document state)
        atom? (= :nodes (first target))
        entity (get-in document target)
        abbreviation (when atom? (:abbreviation entity))
        counted (when abbreviation (abbreviations/counted-linker document (second target)))
        selection (:selection state)
        selected-edit (if atom?
                        (when (and (selection target) (< 1 (count (editor/selected-label-atoms state))))
                          ["Edit selected atoms…" editor/begin-atom-labels])
                        (when (editor/selected-bonds-at? state target)
                          ["Edit selected bonds…" editor/begin-selected-bond-edit]))
        branch (when-not atom?
                 (let [id (second target)
                       selected (m/selection-nodes document selection)]
                   (or (when (= 1 (count selected)) (arrange/branch-copy-side document id (first selected)))
                       (arrange/branch-copy-side document id nil))))
        stereocentre (when-not atom? (m/wedged-atom entity))
        center (editor/stereocentre-target document target)
        stereo-items (cond
                       (and (selection target) (< 1 (count selection))) selection
                       stereocentre #{[:nodes stereocentre]}
                       :else #{target})
        condense? (and (selection target) (< 1 (count (m/selection-nodes document selection))))
        choose #(choose! session #{target} %1 %2)
        edit-label (cond counted "Edit counted linker…"
                         abbreviation "Rename abbreviation…"
                         (:element-list entity) "Edit atom list…"
                         atom? "Edit atom…"
                         :else "Edit bond…")
        edit-key (cond (or abbreviation (and atom? selected-edit)) "T"
                       atom? "Enter or T" (not selected-edit) "Enter")
        edit [:button {:type "button" :role "menuitem" :aria-label edit-label
                       :aria-keyshortcuts (when atom? "T")
                       :title (cond-> edit-label edit-key (str " · " edit-key))
                       :auto-focus (not (or multiple? selected-edit)) :on-click #(choose edit! true)}
              (if atom? edit-label (tool-icons/icon :edit))]
        edit-selection (when-let [[label change] selected-edit]
                         [:button {:type "button" :role "menuitem" :aria-label label :title (str label " · Enter")
                                   :auto-focus (not multiple?)
                                   :on-click #(choose! session nil (fn [] (swap! app-state change)) true)}
                          (if atom? label (tool-icons/icon :overlap))])]
    [:<>
     (when atom? edit-selection)
     (when atom? edit)
     (when (and atom? (editor/text-sample-size document target))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-text-size-match)) false)}
        "Match text size…"])
     (cond
       (:ports abbreviation) nil
       atom?
       [:div.item-elements {:role "none"}
        (for [[element label] elements
              :let [shortcut (shortcuts/atom-key-labels element)]]
          ^{:key element}
          [:button {:type "button" :role "menuitem" :aria-label label :aria-keyshortcuts shortcut
                    :title (cond-> label shortcut (str " · " shortcut))
                    :aria-current (when (= element (:elem entity :C)) true)
                    :on-click #(choose (fn [] (swap! app-state editor/set-element element)) false)}
           (name element)])]
       :else (let [[common other] (split-at 5 options)
                   style! (fn [change] (choose #(swap! app-state change) false))
                   anchor (get-in state [:item-menu :anchor])
                   set-type! (fn [properties] (style! #(editor/set-bond-at % (second target) anchor properties)))]
               [:<>
                [bond-types entity common previews set-type! edit edit-selection]
                order-actions
                (when (m/positionable-double? entity)
                  [second-stroke-positions app-state document target entity style!])
                [bond-types entity other previews set-type!]]))
     (when (and atom? (nil? abbreviation) (atoms/simple-label? entity))
       [:div.item-charges {:role "none"}
        (for [[delta sign action] [[1 "+" "Increase charge"] [-1 "−" "Decrease charge"]]]
          ^{:key delta}
          [:button {:type "button" :role "menuitem" :aria-label action :title (str action " (" sign ")")
                    :on-click #(choose (fn [] (swap! app-state editor/adjust-charge delta)) false)}
           (str "Charge " sign)])])
     [chemical-match-actions session document target selection]
     (when (and atom? (not (:ports abbreviation)))
       [branch-sprout-action app-state (second target) choose])
     (when center
       [:<>
        [:button {:type "button" :role "menuitem" :title "Invert stereocentre · Shift+I" :aria-keyshortcuts "Shift+I"
                  :on-click #(choose (fn [] (stereo! center :invert)) false)}
         "Invert stereocentre"]
        [:button {:type "button" :role "menuitem"
                  :on-click #(choose (fn [] (stereo! center :unknown)) false)}
         "Mark stereochemistry unknown"]])
     (when (seq (m/stereo-targets document stereo-items))
       [:button {:type "button" :role "menuitem" :title "Stereo groups · Alt+S" :aria-keyshortcuts "Alt+S"
                 :on-click #(choose! session stereo-items (fn [] (swap! app-state editor/begin-stereo-edit)) true)}
        "Stereo groups…"])
     (let [cip-target (or (when center [:nodes center])
                          (when (or (:cip-label entity) (= 2 (:order entity))) target))]
       (when cip-target
         (let [shown? (boolean (get-in document (conj cip-target :cip-label)))]
           [:button {:type "button" :role "menuitem"
                     :on-click #(choose (fn [] (cip! #{cip-target} (not shown?))) false)}
            (if shown? "Hide stereochemistry" "Show stereochemistry")])))
     (when condense?
       [:button {:type "button" :role "menuitem" :title "Shift+E"
                 :on-click #(choose! session selection (fn [] (swap! app-state editor/begin-condensation)) true)}
        "Condense selection…"])
     (when (and atom? (alternatives/query-site? document (second target)))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-alternative-group (second target))) false)}
        "Define R-group…"])
     (when abbreviation
       [:<>
        [:button {:type "button" :role "menuitem" :title "E" :aria-keyshortcuts "E"
                  :on-click #(choose (fn [] (swap! app-state editor/expand-abbreviations)) false)}
         "Expand abbreviation"]
        (when (and counted (not multiple?))
          [:button {:type "button" :role "menuitem"
                    :on-click #(choose (fn [] (swap! app-state editor/begin-atom-edit (:pos entity) true)) true)}
           "Rename abbreviation…"])
        (when (abbreviations/replaceable? document (second target))
          [:button {:type "button" :role "menuitem"
                    :on-click #(choose (fn [] (swap! app-state editor/begin-group-replacement (second target))) true)}
           "Replace group…"])])
     [molecule-actions session document target clean! properties!]
     (when (and (not atom?) (chairs/site document (second target)))
       [:button {:type "button" :role "menuitem" :on-click #(choose! session nil (fn [] (chair! (second target))) false)}
        "Draw as chair…"])
     (when (and atom? (editor/positionable-atom document #{target}))
       [:button {:type "button" :role "menuitem" :title "Enter the atom’s exact X and Y coordinates"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-transform-edit :x true)) true)}
        "Position atom…"])
     (when (and atom? (or (seq (m/incident-bonds document (second target)))
                         (and (selection target) (< 1 (count selection)))))
       [:button {:type "button" :role "menuitem" :title "Rotate or scale with this atom as the pivot"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-atom-transform (second target))) true)}
        "Transform around this atom…"])
     (when atom?
       [:button {:type "button" :role "menuitem"
                 :on-click #(do (swap! app-state editor/begin-atom-alignment (second target))
                                (close! session))}
        "Align by this atom…"])
     (when-not atom?
       [:<>
        [:button {:type "button" :role "menuitem"
                  :on-click #(do (swap! app-state editor/begin-bond-alignment (second target))
                                 (close! session))}
         "Orient by this bond…"]
        [:button {:type "button" :role "menuitem"
                  :on-click #(do (swap! app-state editor/begin-bond-alignment (second target) :length)
                                 (close! session))}
         "Match bond length…"]
        [:button {:type "button" :role "menuitem"
                  :on-click #(do (swap! app-state editor/begin-bond-alignment (second target) :stroke-style)
                                 (close! session))}
         "Match bond stroke…"]])
     (when (and (not atom?) (arrange/insertion-site document (second target)))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-bond-insertion (second target))) false)}
        "Insert atom…"])
     (when (and atom? (arrange/linker-site document (second target)))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-linker-removal (second target))) false)}
        "Remove atom and reconnect…"])
     (when (and (not atom?) (seq (arrange/branch-sides document (second target))))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-branch-edit (second target))) false)}
        "Rotate branch…"])
     (when (and (not atom?) (seq (arrange/branch-reflection-sides document (second target))))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (branch-preview! (second target) :reflect)) false)}
        "Reflect branch…"])
     (when (and (not atom?) (seq (arrange/branch-cleanup-sides document (second target))))
       [:button {:type "button" :role "menuitem" :title "Regularise one side of the bond with both ends fixed"
                 :on-click #(choose (fn [] (branch-preview! (second target) :clean)) false)}
        "Clean up branch…"])
     (when branch
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/arm-branch-placement (second target) branch false)) false)}
        "Copy branch to atom…"])
     (when (templates/movable-branch? document (second target) branch)
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/arm-branch-placement (second target) branch true)) false)}
        "Move branch to atom…"])
     (when (and (not atom?) (seq (arrange/alkene-sides document (second target))))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (branch-preview! (second target) :flip-alkene)) false)}
        "Flip alkene geometry…"])]))

(defn- item-kind [document [kind :as item]]
  (case kind
    :nodes :atom
    :bonds :bond
    (get-in document (conj item :kind))))

(defn- atom-symbol [document id]
  (let [atom (get-in document [:nodes id])]
    (or (:label atom) (name (:elem atom :C)))))

(defn- target-label [document [kind id :as item]]
  (let [entity (get-in document item)]
    (case kind
      :nodes (str (atom-symbol document id) " atom")
      :bonds (let [[a b] (m/ends entity)
                   style (cond
                           (m/wedged-atom entity) "Stereobond"
                           (m/dative-bond? entity) "Coordinate"
                           :else (get {1 "Single" 1.5 "Aromatic" 2 "Double" 3 "Triple"} (:order entity 1) "Bond"))]
               (str style " " (atom-symbol document a) "–" (atom-symbol document b) " bond"))
      :objects (case (:kind entity)
                 :arrow "Arrow"
                 :text (or (not-empty (:text entity)) "Caption")
                 :plus "Plus sign"
                 :shape (case (:shape entity) :oval "Oval" :rectangle "Rectangle" "Closed curve")
                 :bracket "Bracket"
                 :svg-artwork "SVG artwork"
                 :raster-artwork "Image"
                 :math-formula "Math formula"
                 "Drawing object"))))

(defn- bond-direction [document [kind id]]
  (when (= :bonds kind)
    (let [[a b] (m/ends (get-in document [:bonds id]))
          pos #(get-in document [:nodes % :pos])
          [dx dy] (v/normalize (v/displacement (pos a) (pos b)) 7)]
      [:svg {:viewBox "0 0 18 18" :width 18 :height 18 :aria-hidden true}
       [:line {:x1 (- 9 dx) :y1 (- 9 dy) :x2 (+ 9 dx) :y2 (+ 9 dy)
               :stroke "currentColor" :stroke-width 1.5 :stroke-linecap "round"}]])))

(defn- crossing-actions [{:keys [app-state] :as session} document [_ id] crossings]
  (let [peers (filter #(or (= id (:over %)) (= id (:under %))) crossings)
        multiple? (boolean (next peers))]
    (for [{:keys [over under]} peers
          :let [in-front? (= over id)
                peer [:bonds (if in-front? under over)]
                label (if in-front? "Send bond behind" "Bring bond in front")]]
      ^{:key peer}
      [:button {:type "button" :role "menuitem"
                :title (str label (if in-front? " " " of ") (target-label document peer))
                :on-click #(do (close! session) (swap! app-state editor/set-crossing-order under over))}
       label
       (when multiple?
         [:<> (if in-front? " " " of ") (target-label document peer) (bond-direction document peer)])])))

(defn- target-choices [app-state document {:keys [target targets]}]
  (let [preview! (fn [item] (swap! app-state #(cond-> % (:item-menu %) (assoc-in [:item-menu :preview] item))))]
    [:div.item-targets {:role "group" :aria-label "Items at the pointer"
                        :on-pointer-leave #(preview! nil)}
     (for [item targets
           :let [label (target-label document item)]]
       ^{:key item}
       [:button {:type "button" :role "menuitemradio" :aria-checked (= target item) :title label
                 :data-target-id (second item) :auto-focus (= item (first targets))
                 :on-focus #(preview! item) :on-blur #(preview! nil)
                 :on-pointer-enter #(preview! item)
                 :on-click #(swap! app-state update :item-menu assoc :target item :preview item)}
        (bond-direction document item)
        [:span label]])]))

(defn- bracket-actions [{:keys [app-state] :as session} target repeat? autofocus?]
  (let [change (fn [action dialog?]
                 (choose! session (when-not repeat? #{target})
                          #(swap! app-state (fn [state] (action (assoc state :hover target)))) dialog?))]
    [:<>
     (when repeat?
       [:button {:type "button" :role "menuitem" :title "Enter" :auto-focus autofocus?
                 :on-click #(change (fn [state] (editor/begin-repeat state #{target})) true)}
        "Edit repeat unit…"])
     [:div.item-charges {:role "none"}
      (for [[delta sign action] [[1 "+" "Increase bracket charge"] [-1 "−" "Decrease bracket charge"]]]
        ^{:key delta}
        [:button {:type "button" :role "menuitem" :aria-label action :title (str action " (" sign ")")
                  :on-click #(change (fn [state] (editor/adjust-charge state delta)) false)}
         (str "Charge " sign)])]
     [:button {:type "button" :role "menuitem" :title "Toggle transition-state double dagger (Shift+G)"
               :on-click #(change editor/toggle-transition-state false)}
      "Toggle transition-state double dagger"]]))

(defn- shape-actions [{:keys [app-state] :as session} target shape autofocus?]
  (let [doubled? (:doubled? shape)
        actions (cond-> []
                  (or (not doubled?) (shapes/filled? shape)) (conj [:filled? "Fill shape" "Remove fill"])
                  (not doubled?) (conj [:dashed? "Use dashed outline" "Use solid outline"])
                  (seq (:beziers shape)) (conj [:doubled? "Use double outline" "Use single outline"])
                  true (conj [:bold? "Use bold outline" "Use regular outline"]))]
    [:<>
     (for [[i [flag label inverse]] (map-indexed vector actions)]
       ^{:key flag}
       [:button {:type "button" :role "menuitem" :auto-focus (and autofocus? (zero? i))
                 :on-click #(choose! session #{target} (fn [] (swap! app-state editor/toggle-shape-style target flag)) false)}
        (if (flag shape) inverse label)])]))

(defn reaction-caption-panel [{:keys [app-state] :as session} {:keys [reaction-caption point style]}]
  [:div.item-menu (menu-attrs session style "Reaction condition options" :text)
   [:button {:type "button" :role "menuitem" :auto-focus true :title "T" :aria-keyshortcuts "T"
             :on-click #(choose! session nil (fn [] (swap! app-state editor/edit-reaction-caption reaction-caption point)) true)}
    "Edit condition…"]])

(defn- saturated-carbon? [document id]
  (let [{:keys [elem charge radical valence hydrogen-count] :or {elem :C charge 0 radical 0}
         :as atom} (get-in document [:nodes id])
        bonds (m/incident-bonds document id)
        degree (count bonds)]
    (and (= :C elem) (atoms/simple-label? atom)
         (zero? charge) (zero? radical) (nil? valence)
         (<= degree 4) (or (nil? hydrogen-count) (= 4 (+ degree hydrogen-count)))
         (every? #(and (= 1 (:order % 1)) (not (:query-order %)) (not (m/dative-bond? %))) bonds))))

(defn panel [{:keys [app-state] :as session} {:keys [target targets style ring ring-scopes circle-face crossings] :as menu}
             options previews edit! clean! branch-preview! stereo! aromatic! cip! properties! chair!]
  (let [document (editor/document @app-state)
        selection (:selection @app-state)
        selected? (contains? (m/expand-selection document selection) (or target (when ring [:nodes (first ring)])))
        spacing? (and selected? (next selection) (arrange/spacing-available? document selection))
        kind (if ring :ring (item-kind document target))
        [_ id] target
        chair-bond (when ring (chairs/ring-bond document ring))
        aromatic-option? (and ring (or circle-face (not-any? (partial saturated-carbon? document) ring)))
        repeat? (seq (:bracket-members (get-in document target)))
        multiple? (boolean (next targets))
        basic? (#{:atom :bond :arrow :ring :bracket} kind)
        plus-link-count (when (and (= :objects (first target)) (reactions/plus-sign? (get-in document target)))
                          (count (reactions/plus-links document id)))
        label (case kind :atom "Atom options" :bond "Bond options" :arrow "Arrow options"
                    :ring "Ring options" :text "Caption options" :shape "Shape options" :math-formula "Math formula options"
                    :bracket "Bracket options" "Drawing object options")
        context (case kind (:atom :bond :arrow :text) kind :ring :bond :bracket :text nil)]
    [:div.item-menu (menu-attrs session style label context)
     (when multiple? [target-choices app-state document menu])
     (when circle-face
       [:button {:type "button" :role "menuitem" :title "Shift+Enter over the ring"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-circle-edit circle-face)) true)}
        "Edit delocalisation circle…"])
     (case kind
       (:atom :bond) [atom-bond-actions session target multiple? (when (= :bond kind) (crossing-actions session document target crossings))
                      options previews edit! clean! branch-preview! stereo! cip! properties! chair!]
       :arrow [arrow-actions session target (not multiple?) edit!]
       :ring [:<>
              (cond
                chair-bond
                [:button {:type "button" :role "menuitem" :auto-focus true
                          :on-click #(choose! session nil (fn [] (chair! chair-bond)) false)}
                 "Draw as chair…"]
                aromatic-option?
                [:button {:type "button" :role "menuitem" :title "M" :auto-focus true
                          :on-click #(do (close! session) (aromatic! ring))}
                 "Switch aromatic depiction"])
              [:button {:type "button" :role "menuitem" :title "Enter over the ring"
                        :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-ring-fill-edit ring)) true)}
               "Edit ring fill…"]
              [ring-selection-actions session document ring-scopes selection]
              [molecule-actions session document [:nodes (first ring)] clean! properties!
               (not (or chair-bond aromatic-option?))]]
       :bracket [bracket-actions session target repeat? (not multiple?)]
       :shape [shape-actions session target (get-in document target) (not multiple?)]
       :text [:<>
              [:button {:type "button" :role "menuitem" :auto-focus (not multiple?) :title "Enter or T" :aria-keyshortcuts "T"
                        :on-click #(choose! session #{target} edit! true)} "Edit caption…"]
              (when (and selected? (editor/size-match-caption? (get-in document target))
                         (next (editor/caption-size-targets document selection)))
                [:button {:type "button" :role "menuitem" :title "Enter over a selected caption"
                          :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-caption-format)) true)}
                 "Format selected captions…"])
              [reaction-selection-actions session document target]
              (when (editor/size-match-caption? (get-in document target))
                [:button {:type "button" :role "menuitem"
                          :on-click #(choose! session #{target}
                                              (fn [] (swap! app-state editor/begin-text-size-match)) false)}
                 "Match caption size…"])
              (when (reaction-geometry/linked-caption document (second target))
                [:button {:type "button" :role "menuitem"
                          :on-click #(choose! session #{target} (fn [] (swap! app-state editor/unlink-condition target)) false)}
                 "Unlink reaction condition"])]
       :math-formula [:button {:type "button" :role "menuitem" :auto-focus (not multiple?)
                                :on-click #(choose! session #{target} edit! true)} "Edit formula…"]
       (:svg-artwork :raster-artwork)
       [:button {:type "button" :role "menuitem" :auto-focus (not multiple?) :title "Enter"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-artwork-size target)) true)}
        "Size artwork…"]
       nil)
     (when selected?
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/arrange-selection :align-to nil)) false)}
        "Align to artwork…"])
     (when spacing?
       [:button {:type "button" :role "menuitem" :title "Preview equal gaps between selected items"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-spacing-edit :x)) true)}
        "Space selection…"])
     (when (pos? (or plus-link-count 0))
       [:<>
        (when-not (= :text kind) [reaction-selection-actions session document target])
        [:button {:type "button" :role "menuitem"
                  :on-click #(choose! session #{target} (fn [] (swap! app-state editor/unlink-plus id)) false)}
         (if (= 1 plus-link-count) "Unlink plus sign" (str "Unlink plus sign from " plus-link-count " steps"))]])
     (when-let [items (m/artwork-layer-items document #{target})]
       (for [[label direction] [["Bring to front" :front] ["Send to back" :back]]]
         ^{:key direction}
         [:button {:type "button" :role "menuitem"
                   :on-click #(choose! session items
                                       (fn [] (swap! app-state editor/arrange-selection :layer direction)) false)}
          label]))
     (when (and (not repeat?) (or multiple? (not basic?)))
       [:button {:type "button" :role "menuitem" :auto-focus (not (or multiple? basic? (#{:text :shape :math-formula :svg-artwork :raster-artwork} kind)))
                 :on-click #(choose! session #{target} (fn [] (swap! app-state assoc :tool :select)) false)}
        (str "Select this " (case kind :atom "atom" :bond "bond" :arrow "arrow" :text "caption" :shape "shape"
                                   :math-formula "formula" "item"))])]))
