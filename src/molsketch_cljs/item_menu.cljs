(ns molsketch-cljs.item-menu
  (:require [molsketch-cljs.events :as events]
            [clojure.string :as str]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.alternative-groups :as alternatives]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as reaction-edit]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.repeat-units :as repeat-units]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.selection :as selection]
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

(defn- select-item? [{:keys [selection tool]} document target targets]
  (or (next targets)
      (not (#{:select :lasso} tool))
      (and (not= #{target} selection)
           (or (not (m/layerable-artwork? (get-in document target)))
               (contains? (groups/parent-index (:groups document)) target)
               (:route (reactions/artwork-scopes document target))))))

(defn- selection-with-bonds [document items]
  (let [items (groups/roots (:groups document) items)]
    (into items (map #(vector :bonds %)) (m/bonds-in-selection document items))))

(defn- select-molecule? [{:keys [selection tool symbol-selection]} document picked]
  (or symbol-selection (not (#{:select :lasso} tool))
      (not= (selection-with-bonds document picked) (selection-with-bonds document selection))))

(defn- ring-choices [document {:keys [ring partial-ring? system]} selection]
  (let [scope (selection-with-bonds document selection)
        expanded (m/expand-selection document selection)
        add? (and (seq expanded) (not-every? #(editor/in-selection? document expanded %) ring))]
    (filter (fn [[_ _ items]] (and items (not= scope (selection-with-bonds document items))))
            [["Select ring" "Select the atoms and bonds of this ring" (when partial-ring? ring) "Ring selected"]
             ["Add ring to selection" "Keep the existing selection and add this ring"
              (when add? (selection/add-members document expanded ring)) "Ring added to selection"]
             ["Select ring system" "Select fused, spiro and bridged rings without their branches"
              system "Ring system selected"]])))

(defn- ring-actions? [state document face scopes]
  (let [target [:nodes (first face)]]
    (or (seq (ring-choices document scopes (:selection state)))
        (select-molecule? state document (editor/molecule-selection document target))
        (:route (reactions/artwork-scopes document target))
        (reaction-geometry/linked-reagent document target))))

(defn- pointed-repeat-removal? [{:keys [selection tool]} document target]
  (when-let [peers (seq (get-in document (conj target :bracket-peers)))]
    (or (not (#{:select :lasso} tool))
        (not= #{(set peers)} (repeat-units/removable-units document (m/expand-selection document selection))))))

(defn- pointed-actions? [state document target targets remove-repeat?]
  (let [{:keys [kind] :as object} (get-in document target)
        id (second target)]
    (or (select-item? state document target targets)
        (case kind
          :arrow (:route (reactions/artwork-scopes document target))
          :text (or (:route (reactions/artwork-scopes document target))
                    (reaction-geometry/linked-caption document id)
                    (and (reactions/plus-sign? object) (seq (reactions/plus-links document id))))
          :bracket remove-repeat?
          (not (m/layerable-artwork? object))))))

(defn- targets-with-ring [state document point targets]
  (if-not point
    targets
    (let [face (:face (editor/ring-interior-at state point (first targets)))
          artwork (filter #(m/layerable-artwork? (get-in document %)) targets)
          painted (when (seq artwork) (:face (ring-fills/painted-shape-at document point)))
          overlapping (when painted
                        (filter #(selection/selected-object-ink-at document point #{%}) artwork))]
      (cond
        (and face (seq overlapping)) (into [[:ring-face face]] overlapping)
        face [[:ring-face face]]
        (seq overlapping) (conj targets [:ring-face painted])
        :else targets))))

(defn ring-overlap-pair? [targets]
  (and (= 2 (count targets)) (some #(= :ring-face (first %)) targets)))

(defn overlap-at-pointer? [{:keys [hover ring-interior-hover tool pointer-modifiers] :as state}]
  (when (and (or hover (:colour ring-interior-hover)) (#{:select :lasso} tool)
             (not-any? state [:item-menu :touch :symbol-hover :space])
             (not (:pan pointer-modifiers))
             (not (editor/editing? state)))
    (when-let [point (editor/pointer-position state)]
      (boolean (next (targets-with-ring state (editor/document state) point
                                        (editor/targets-at state point hover)))))))

(defn- target-details [state document target]
  {:target target
   :remove-repeat? (pointed-repeat-removal? state document target)
   :branch-preview-box (branch-preview-box document target)})

(defn open! [state targets point & [allow-overlap?]]
  (when (and (not (#{:bridge :template} (:tool @state)))
             (not-any? @state [:gesture :alignment :branch-edit :reaction-edit :reaction-extension :atom-edit :bond-edit :arrow-edit
                               :style-edit :text-edit :caption-format :math-edit :stereo-edit :repeat-edit :transform-edit :condense-edit
                               :template-panel :structure-input :import-request :structure-preview :alternative-edit :sdf-edit]))
    (let [snapshot @state]
      (if-let [mark (when point (editor/atom-mark-at snapshot point))]
        (do (swap! state assoc :item-menu {:atom-mark mark :anchor (:pos mark)}) true)
        (let [document (editor/document snapshot)
              targets (targets-with-ring snapshot document point (filterv #(get-in document %) targets))
              [kind id :as target] (first targets)
              details (when target (target-details snapshot document target))]
          (when (and target
                     (or (next targets)
                         (if (= :ring-face kind)
                           (ring-actions? snapshot document id (editor/ring-selection-scopes document id))
                           (pointed-actions? snapshot document target targets (:remove-repeat? details)))))
            (when-let [anchor (or point (target-position document target))]
              (swap! state assoc :item-menu
                     (assoc details :targets targets :anchor anchor :allow-overlap? allow-overlap?
                            :crossings (nearby-crossings document targets point (:view snapshot))))
              true)))))))

(defn open-keyboard! [state allow-overlap?]
  (let [snapshot @state
        mark (editor/selected-symbol snapshot)
        target (keyboard-target snapshot)
        point (editor/pointer-position snapshot)]
    (cond
      (:atom mark) (open! state [] (:pos mark) allow-overlap?)
      (and point (or (nil? target) (= target (:hover snapshot)) (:ring-interior-hover snapshot)))
      (open! state (editor/targets-at snapshot point) point allow-overlap?)
      target (open! state [target] nil allow-overlap?))))

(defn open-reaction-caption! [state point]
  (when-not (some @state [:gesture :text-edit])
    (when-let [id (editor/reaction-caption-at @state point)]
      (swap! state assoc :item-menu {:reaction-caption id :point point :anchor point})
      true)))

(defn- close! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :item-menu)
  (events/focus-canvas! @svg-element))

(defn- choose! [{:keys [app-state svg-element]} selection change! dialog?]
  (swap! app-state #(cond-> (-> % (dissoc :item-menu) (assoc :hover nil))
                      selection (assoc :selection selection)))
  (change!)
  (when-not dialog? (events/focus-canvas! @svg-element)))

(defn- choose-mark! [{:keys [app-state] :as session} mark action dialog?]
  (choose! session nil
           #(swap! app-state (fn [state]
                               (let [selected (editor/select-symbol state mark)]
                                 (or (action selected) selected))))
           dialog?))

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
                       (= "." key) [editor/cycle-radical]
                       (and (= "e" (str/lower-case key)) (not shift?) (:abbreviation item))
                       [editor/expand-abbreviations])
          :bonds (cond properties [editor/set-bond-at id (get-in state [:item-menu :anchor]) properties]
                       (and (some? side) (m/positionable-double? item)) [editor/set-bond {:double-side side} [id]]
                       (= "9" key) [editor/graft-ring 6 false alt? target])
          :objects (when (= :bracket (:kind item))
                     (cond charge [editor/adjust-charge charge true target]
                           (or (= "‡" key) (and shift? (= "g" (str/lower-case key))))
                           [editor/toggle-transition-state target]))
          nil)))))

(defn- browse-section! [app-state section]
  (swap! app-state (fn [state]
                     (if-let [menu (:item-menu state)]
                       (assoc state :item-menu (-> menu
                                                   (assoc :section section :returned-from (:section menu))
                                                   (dissoc :preview :selection-preview :add-branches?)))
                       state))))

(defn- pointed-stereo-key! [{:keys [app-state invert-pointed-stereo!] :as session} ^js event target]
  (when (and target (not (or (.-metaKey event) (.-ctrlKey event) (some-> event .-nativeEvent .-isComposing))))
    (let [key (str/lower-case (.-key event))
          alt? (.-altKey event)
          shift? (.-shiftKey event)
          document (editor/document @app-state)]
      (cond
        (and invert-pointed-stereo! shift? (not alt?) (= key "i"))
        (when-let [centre (editor/stereocentre-target document target)]
          (when-not (.-repeat event) (choose! session nil #(invert-pointed-stereo! centre) false))
          true)

        (and alt? (not shift?) (or (= key "s") (= "KeyS" (.-code event))))
        (when-let [id (editor/stereo-atom document target)]
          (when (or (get-in document [:nodes id :stereo-group]) (editor/stereocentre-target document target))
            (when-not (.-repeat event) (choose! session nil #(swap! app-state editor/begin-stereo-edit #{id}) true))
            true))))))

(defn- key-down! [{:keys [app-state open-shortcuts! edit-pointed!] :as session} ^js event]
  (.stopPropagation event)
  (allow-overlap! app-state event)
  (let [key (.-key event)
        root (.-currentTarget event)
        delta ({"ArrowDown" 1 "ArrowUp" -1 "ArrowRight" 1 "ArrowLeft" -1} key)
        section (get-in @app-state [:item-menu :section])
        section-trigger (some-> (.-target event) (.getAttribute "data-item-section"))
        action (chemistry-shortcut @app-state event)
        mark (get-in @app-state [:item-menu :atom-mark])
        target (get-in @app-state [:item-menu :target])
        plain? (not (or (.-metaKey event) (.-ctrlKey event) (.-altKey event) (.-shiftKey event)
                        (some-> event .-nativeEvent .-isComposing)))
        text-key? (and plain? (#{"t" "T"} key))
        button (when text-key? (.querySelector root "button[aria-keyshortcuts='T']"))
        edit? (and text-key?
                   (or mark (and edit-pointed! (or (= :nodes (first target))
                                                  (editor/caption-id (editor/document @app-state) target)))))]
    (cond
      (and section (#{"Escape" "ArrowLeft"} key))
      (do (.preventDefault event) (browse-section! app-state nil))
      (= "Escape" key) (do (.preventDefault event) (close! session))
      (and (= "?" key) (not (or (.-metaKey event) (.-ctrlKey event) (.-altKey event))) (open-shortcuts!))
      (.preventDefault event)
      button (do (.preventDefault event)
                 (when-not (.-repeat event) (.click button)))
      (and (or mark (#{:nodes :bonds :objects} (first target))) plain? (#{"Delete" "Backspace"} key))
      (do (.preventDefault event)
          (when-not (or (.-repeat event) (get-in @app-state [:item-menu :selection-preview]))
            (choose! session nil
                     #(swap! app-state (if mark editor/delete-symbol editor/delete-pointed-item) (or mark target))
                     false)))
      edit? (do (.preventDefault event)
                (when-not (.-repeat event)
                  (if mark
                    (choose-mark! session mark #(editor/begin-atom-edit (assoc % :hover [:nodes (:atom mark)]) (:pos mark)) true)
                    (choose! session #{target} edit-pointed! true))))
      (pointed-stereo-key! session event target) (.preventDefault event)
      action (do (.preventDefault event)
                 (when-not (.-repeat event)
                   (choose! session #{(get-in @app-state [:item-menu :target])}
                            #(apply swap! app-state action) false)))
      (and section-trigger (= "ArrowRight" key))
      (do (.preventDefault event) (.click (.-target event)))
      (or delta (#{"Home" "End"} key))
      (let [buttons (vec (array-seq (.querySelectorAll root "button")))
            index (or (first (keep-indexed #(when (identical? %2 (.-target event)) %1) buttons))
                      (if (= -1 delta) 0 -1))]
        (.preventDefault event)
        (when (seq buttons)
          (let [to (case key "Home" 0 "End" (dec (count buttons)) (mod (+ index delta) (count buttons)))]
            (.focus (buttons to))))))))

(defn- menu-focus? [menu node]
  (and (instance? js/Element node)
       (or (.contains menu node)
           (and (.closest node ".shortcuts-list")
                (.contains (.closest menu ".molsketch-editor") node)))))

(defn- menu-attrs [{:keys [app-state position-menu!] :as session} label context & [{:keys [section returned-from target]}]]
  {:role "menu" :aria-label label :tab-index -1 :data-shortcut-context (some-> context name)
   :ref (fn [menu]
          (when menu (position-menu! menu))
          (when (and menu (not (menu-focus? menu (.-activeElement (.-ownerDocument menu)))))
            (let [return-button (when returned-from
                                  (.querySelector menu (str "[data-item-section='" (name returned-from) "']")))
                  first-action (when section (.querySelector menu ".item-section-actions button"))
                  first-button (.querySelector menu "button:not(:disabled)")]
              (cond
                return-button (.focus return-button)
                first-action (do (set! (.-scrollTop menu) 0) (.focus first-action))
                ;; Keep the precise target highlighted until the user actually explores a larger scope.
                (and target (some-> first-button (.hasAttribute "data-selection-scope")))
                (.focus menu #js {:preventScroll true})
                :else (.focus (or first-button menu) #js {:preventScroll true})))))
   :on-key-down #(key-down! session %)
   :on-key-up #(allow-overlap! app-state %)
   :on-pointer-down-capture (fn [_]
                              (when (get-in @app-state [:item-menu :awaiting-press?])
                                (swap! app-state update :item-menu dissoc :awaiting-press?)))
   :on-click-capture (fn [event]
                       ;; A long-press can release through a button that was not present on pointerdown.
                       (when (and (pos? (.-detail event)) (get-in @app-state [:item-menu :awaiting-press?]))
                         (.preventDefault event)
                         (.stopPropagation event)))
   :on-mouse-down (fn [event]
                    (when (= 0 (.-button event))
                      (when-let [button (.closest (.-target event) "button")]
                        ;; WebKit can blur the menu at mouse-down without focusing the button.
                        (.preventDefault event)
                        (.focus button #js {:preventScroll true}))))
   :on-blur (fn [event]
              (when-not (menu-focus? (.-currentTarget event) (.-relatedTarget event))
                (swap! app-state dissoc :item-menu)))})

(def ^:private section-labels
  {:branch "Branch" :atom-position "Atom position" :reaction-links "Reaction links"})

(defn- section-button [app-state section actions]
  (when (some some? actions)
    [:button.item-submenu {:type "button" :role "menuitem" :aria-haspopup "menu" :data-item-section (name section)
                           :on-click #(browse-section! app-state section)}
     (section-labels section)
     [:span {:aria-hidden true} "›"]]))

(defn- section-panel [app-state menu-label actions]
  [:<>
   [:button.item-submenu-back {:type "button" :role "menuitem"
                               :on-click #(browse-section! app-state nil)}
    [:span {:aria-hidden true} "‹"]
    (str "Back to " (str/lower-case menu-label))]
   (into [:div.item-section-actions {:role "none"}] actions)])

(defn atom-mark-panel [{:keys [app-state] :as session} {:keys [atom-mark]}]
  (let [{:keys [atom symbol]} atom-mark
        mark-name (annotations/mark-name symbol)]
    [:div.item-menu (menu-attrs session (str (str/capitalize mark-name) " options") nil)
     (when (not= atom-mark (editor/selected-symbol @app-state))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose-mark! session atom-mark identity false)}
        (str "Select this " mark-name)])
     [:button {:type "button" :role "menuitem" :title "T edits the owning atom label"
               :on-click #(choose-mark! session atom-mark
                                        (fn [state] (-> state (dissoc :symbol-selection :symbol-hover)
                                                        (assoc :selection #{[:nodes atom]})))
                                        false)}
      "Select owning atom"]]))

(defn- selection-preview-attrs [app-state items]
  (let [preview! (fn [items]
                   (swap! app-state #(cond-> % (:item-menu %) (assoc-in [:item-menu :selection-preview] items))))]
    {:data-selection-scope true :on-pointer-enter #(preview! items) :on-focus #(preview! items)
     :on-pointer-leave #(preview! nil) :on-blur #(preview! nil)}))

(defn- reaction-scope-buttons [{:keys [app-state] :as session} document target {:keys [step route]} short?]
  (let [{:keys [selection tool]} @app-state
        selected (when (#{:select :lasso} tool) (m/expand-selection document selection))]
    (for [[scope steps label text hint]
          [[:step step "Select reaction step" "Step" (when (= :objects (first target)) "Space over the artwork")]
           [:route (when (next route) route) "Select reaction route" "Route" "Shift+Space over the artwork"]]
          :when (seq steps)
          :let [items (m/expand-selection document (reactions/scoped-items document steps))]
          :when (not= selected items)]
      ^{:key scope}
      [:button (assoc (selection-preview-attrs app-state
                                              (into items (m/molecular-items document (m/selection-nodes document items))))
                      :type "button" :role "menuitem" :aria-label label
                      :title (if hint (str label " · " hint) label)
                      :on-click #(choose! session nil
                                          (fn [] (swap! app-state (fn [state]
                                                                   (or (editor/select-reaction-artwork state target scope false) state))))
                                          false))
       (if short? text label)])))

(defn- edit-pointed-reaction [{:keys [app-state] :as session} target {:keys [step route]}]
  (when route
    [:button {:type "button" :role "menuitem"
              :on-click #(choose! session nil
                                  (fn [] (swap! app-state (fn [state]
                                                           (or (editor/begin-linked-reaction state target) state))))
                                  false)}
     (if step "Edit reaction step…" "Edit reaction route…")]))

(defn- reaction-selection-actions [session document target]
  (when-let [scopes (reactions/artwork-scopes document target)]
    [:<>
     (reaction-scope-buttons session document target scopes false)
     (edit-pointed-reaction session target scopes)]))

(defn- reaction-link-actions [{:keys [app-state] :as session} document [_ id :as target]]
  (let [{:keys [steps active] :as linked} (reactions/linked-step document id)
        step (get steps active)
        open-end (reaction-edit/open-participant-end document id)
        endpoints (for [end [:from :to]
                        :let [opening (when (= end (:end open-end)) open-end)
                              participant (or opening (reaction-geometry/reaction-end document id end))]
                        :when participant]
                    [end (if opening :connect-participant :replace-participant)
                     (str (if opening "Connect " "Replace ") (name (:side participant)) "…")])]
    [(when (seq endpoints)
       [:div.item-arrow-ends {:role "group" :aria-label "Reaction endpoints"}
        (for [[end operation label] endpoints]
          ^{:key end}
          [:button {:type "button" :role "menuitem"
                    :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-step-placement id operation end)) false)}
           label])])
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

(defn- arrow-actions [{:keys [app-state] :as session} document {:keys [target targets section]}]
  (let [state @app-state
        id (second target)
        same-shaft? (= #{target} (m/expand-selection document (:selection state)))
        scopes (reactions/artwork-scopes document target)
        links (reaction-link-actions session document target)
        scope-buttons (reaction-scope-buttons session document target scopes true)
        select-arrow? (select-item? state document target targets)]
    (if section
      [section-panel app-state "Arrow options" links]
      [:<>
       (when (or select-arrow? (seq scope-buttons))
         [:div.item-arrow-scopes {:role "group" :aria-label "Selection scope"}
          [:span {:aria-hidden true} "Select"]
          (when select-arrow?
            [:button {:type "button" :role "menuitem" :aria-label "Select this arrow" :title "Select this arrow"
                      :on-click #(choose! session nil (fn [] (swap! app-state editor/select-item target)) false)}
             "Arrow"])
          scope-buttons])
       (section-button app-state :reaction-links links)
       (when-not same-shaft? (edit-pointed-reaction session target scopes))
       (when (and (not same-shaft?) (nil? (reactions/linked-step document id))
                  (reaction-edit/linkable-arrow? document id))
         [:button {:type "button" :role "menuitem" :title "Review suggested molecules and conditions"
                   :on-click #(choose! session #{target} (fn [] (swap! app-state editor/begin-reaction true)) false)}
          "Link reaction step…"])])))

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

(defn- ring-selection-actions [{:keys [app-state] :as session} document scopes selection]
  [:<>
   (for [[label title items message] (ring-choices document scopes selection)]
     ^{:key label}
     [:button (assoc (selection-preview-attrs app-state items)
                     :type "button" :role "menuitem" :title title
                     :on-click #(choose! session nil
                                         (fn [] (swap! app-state editor/select-ring-items items message)) false))
      label])])

(defn- selected-attachments [state document]
  (when (#{:select :lasso} (:tool state))
    (editor/selected-reaction-attachments document (:selection state))))

(defn- selected-condition-scope? [state document kind {:keys [path role entry entries]}]
  (= (set (get (selected-attachments state document) kind))
     (into #{} (map #(hash-map :path path :role role :entry %)) (or entries [entry]))))

(defn- molecule-actions [{:keys [app-state] :as session} document target]
  (let [picked (editor/molecule-selection document target)
        preview (m/molecular-items document (m/selection-nodes document picked))]
    [:<>
     (when (select-molecule? @app-state document picked)
       [:button (assoc (selection-preview-attrs app-state preview)
                       :type "button" :role "menuitem" :class "item-inspector" :title "Shift+V"
                       :on-click #(choose! session nil (fn [] (swap! app-state editor/select-molecule target false)) false))
        "Select molecule"])
     [reaction-selection-actions session document target]
     (when-let [link (reaction-geometry/linked-reagent document target)]
       (when-not (selected-condition-scope? @app-state document :reagents link)
         [:button {:type "button" :role "menuitem"
                   :on-click #(choose! session nil (fn [] (swap! app-state editor/unlink-condition target)) false)}
          "Unlink reaction reagent"]))]))

(defn- branch-actions [app-state document selection bond-id choose branch-preview!]
  (let [selected (m/selection-nodes document selection)
        branch (or (when (= 1 (count selected)) (arrange/branch-copy-side document bond-id (first selected)))
                   (arrange/branch-copy-side document bond-id nil))]
    [(when (seq (arrange/branch-sides document bond-id))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-branch-edit bond-id)) false)}
        "Rotate branch…"])
     (when (seq (arrange/branch-reflection-sides document bond-id))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (branch-preview! bond-id :reflect)) false)}
        "Reflect branch…"])
     (when (seq (arrange/branch-cleanup-sides document bond-id))
       [:button {:type "button" :role "menuitem" :title "Regularise one side of the bond with both ends fixed"
                 :on-click #(choose (fn [] (branch-preview! bond-id :clean)) false)}
        "Clean up branch…"])
     (when branch
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/arm-branch-placement bond-id branch false)) false)}
        "Copy branch to atom…"])
     (when (templates/movable-branch? document bond-id branch)
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/arm-branch-placement bond-id branch true)) false)}
        "Move branch to atom…"])
     (when (seq (arrange/alkene-sides document bond-id))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (branch-preview! bond-id :flip-alkene)) false)}
        "Flip alkene geometry…"])]))

(defn- atom-position-actions [{:keys [app-state] :as session} document selection target abbreviation choose]
  (let [id (second target)]
    [(when (editor/positionable-atom document #{target})
       [:button {:type "button" :role "menuitem" :title "Enter the atom’s exact X and Y coordinates"
                 :on-click #(choose! session nil
                              (fn [] (swap! app-state editor/begin-transform-edit :x {:items #{target} :atom-id id})) true)}
        "Position atom…"])
     (when (or (seq (m/incident-bonds document id)) (and (selection target) (< 1 (count selection))))
       [:button {:type "button" :role "menuitem" :title "Rotate or scale with this atom as the pivot"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/begin-atom-transform id)) true)}
        "Transform around this atom…"])
     (when-not (:ports abbreviation) [branch-sprout-action app-state id choose])]))

(defn- atom-bond-actions [{:keys [app-state] :as session} {:keys [target section]} menu-label order-actions
                         branch-preview!]
  (let [state @app-state
        document (editor/document state)
        atom? (= :nodes (first target))
        entity (get-in document target)
        abbreviation (when atom? (:abbreviation entity))
        selection (:selection state)
        choose #(choose! session #{target} %1 %2)
        sections (if atom?
                   {:atom-position (atom-position-actions session document selection target abbreviation choose)}
                   {:branch (branch-actions app-state document selection (second target) choose branch-preview!)})]
    (if section
      [section-panel app-state menu-label (sections section)]
      [:<>
       order-actions
       (when-not atom?
         (let [[{:keys [face]} other] (vals (ring-fills/edge-faces document (m/ends entity)))]
           (when (and face (not other))
             [ring-selection-actions session document (editor/ring-selection-scopes document face) selection])))
       [molecule-actions session document target]
       (if atom?
         (section-button app-state :atom-position (sections :atom-position))
         [:<>
          (section-button app-state :branch (sections :branch))
          [:button {:type "button" :role "menuitem"
                    :on-click #(do (swap! app-state editor/begin-bond-alignment (second target))
                                   (close! session))}
           "Orient by this bond…"]])
       (when atom?
         [:button {:type "button" :role "menuitem"
                   :on-click #(do (swap! app-state editor/begin-atom-alignment (second target))
                                  (close! session))}
          "Align by this atom…"])
       (when (and atom? (alternatives/query-site? document (second target)))
         [:button {:type "button" :role "menuitem"
                   :on-click #(choose (fn [] (swap! app-state editor/begin-alternative-group (second target))) false)}
          "Define R-group…"])
       (when (and (not atom?) (arrange/insertion-site document (second target)))
         [:button {:type "button" :role "menuitem"
                   :on-click #(choose (fn [] (swap! app-state editor/begin-bond-insertion (second target))) false)}
          "Insert atom…"])
       (when (and atom? (arrange/linker-site document (second target)))
         [:button {:type "button" :role "menuitem"
                   :on-click #(choose (fn [] (swap! app-state editor/begin-linker-removal (second target))) false)}
          "Remove atom and reconnect…"])])))

(defn- item-kind [document [kind :as item]]
  (case kind
    :nodes :atom
    :bonds :bond
    :ring-face :ring
    (get-in document (conj item :kind))))

(defn- atom-symbol [document id]
  (let [atom (get-in document [:nodes id])]
    (or (:label atom) (name (:elem atom :C)))))

(defn target-label [document [kind id :as item]]
  (let [entity (get-in document item)]
    (case kind
      :nodes (str (atom-symbol document id) " atom")
      :ring-face (if (get-in document [:ring-fills id]) "Filled ring" "Ring")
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
                        :data-ring-overlap (when (ring-overlap-pair? targets) true)
                        :on-pointer-leave #(preview! nil)}
     (for [item targets
           :let [label (target-label document item)]]
       ^{:key item}
       [:button {:type "button" :role "menuitemradio" :aria-checked (= target item) :title label
                 :data-target-id (when-not (= :ring-face (first item)) (second item))
                 :auto-focus (= item (first targets))
                 :on-focus #(preview! item) :on-blur #(preview! nil)
                 :on-pointer-enter #(preview! item)
                 :on-click #(swap! app-state (fn [state]
                                               (update state :item-menu merge
                                                       (target-details state document item) {:preview item})))}
        (bond-direction document item)
        [:span label]])]))

(defn reaction-caption-panel [{:keys [app-state] :as session} {:keys [reaction-caption point]}]
  [:div.item-menu (menu-attrs session "Reaction condition options" :text)
   [:button {:type "button" :role "menuitem" :auto-focus true :title "T" :aria-keyshortcuts "T"
             :on-click #(choose! session nil (fn [] (swap! app-state editor/edit-reaction-caption reaction-caption point)) true)}
    "Edit condition…"]])

(defn panel [{:keys [app-state] :as session} {:keys [target targets crossings section remove-repeat?] :as menu}
             branch-preview!]
  (let [{:keys [selection] :as state} @app-state
        document (editor/document state)
        kind (item-kind document target)
        [_ id] target
        multiple? (boolean (next targets))
        plus-link-count (when (and (= :objects (first target)) (reactions/plus-sign? (get-in document target)))
                          (count (reactions/plus-links document id)))
        label (case kind :atom "Atom options" :bond "Bond options" :arrow "Arrow options"
                    :ring "Ring options" :text "Caption options" :shape "Shape options" :math-formula "Math formula options"
                    :bracket "Bracket options" "Drawing object options")
        context (case kind (:atom :bond :arrow :text) kind :ring :bond :bracket :text nil)]
    [:div.item-menu (menu-attrs session (get section-labels section label) context menu)
     (when (and (not section) multiple?) [target-choices app-state document menu])
     (when (and (not section) target (not (#{:arrow :ring} kind))
                (select-item? state document target targets))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose! session nil (fn [] (swap! app-state editor/select-item target)) false)}
        (str "Select this " (case kind :atom "atom" :bond "bond" :text "caption" :shape "shape"
                                   :math-formula "formula" :bracket "bracket"
                                   (:svg-artwork :raster-artwork) "graphic" "item"))])
     (case kind
       (:atom :bond) [atom-bond-actions session menu label (when (= :bond kind) (crossing-actions session document target crossings))
                      branch-preview!]
       :arrow [arrow-actions session document menu]
       :bracket (when remove-repeat?
                  [:button {:type "button" :role "menuitem" :title "Remove repeat brackets and keep the atoms and bonds"
                            :on-click #(choose! session nil (fn [] (swap! app-state editor/remove-repeat #{target})) false)}
                   "Remove repeat unit"])
       :ring [:<>
              [ring-selection-actions session document (editor/ring-selection-scopes document id) selection]
              [molecule-actions session document [:nodes (first id)]]]
       :text [:<>
              [reaction-selection-actions session document target]
              (when-let [link (reaction-geometry/linked-caption document id)]
                (when-not (selected-condition-scope? state document :conditions link)
                  [:button {:type "button" :role "menuitem"
                            :on-click #(choose! session nil (fn [] (swap! app-state editor/unlink-condition target)) false)}
                   "Unlink reaction condition"]))]
       nil)
     (when (pos? (or plus-link-count 0))
       [:<>
        (when-not (= :text kind) [reaction-selection-actions session document target])
        (when-not (= #{id} (:pluses (selected-attachments state document)))
          [:button {:type "button" :role "menuitem"
                    :on-click #(choose! session nil (fn [] (swap! app-state editor/unlink-plus id)) false)}
           (if (= 1 plus-link-count) "Unlink plus sign" (str "Unlink plus sign from " plus-link-count " steps"))])])]))
