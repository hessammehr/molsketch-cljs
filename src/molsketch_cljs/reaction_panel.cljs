(ns molsketch-cljs.reaction-panel
  (:require [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as edit]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.tool-icons :as icons]))

(def role-controls
  [[:reactants "Reactants" "#367d80" "Click a reactant molecule" :reactants]
   [:products "Products" "#21773F" "Click a product molecule" :products]
   [:above "Above arrow" "#536876" "Click a caption or molecule above the arrow" :above-arrow]
   [:below "Below arrow" "#536876" "Click a caption or molecule below the arrow" :below-arrow]
   [:pluses "Plus signs" "#536876" "Click a plus sign" :formal-plus]
   [:arrows "Arrows" "#355CAB" "Click an arrow to add or remove it from this step" :reaction-arrow]
   [:atom-map "Atom maps" "#784F86" "Click or drag a pair · M suggests maps" :atom-map]])

(def shortcuts
  (into {} (map-indexed (fn [i [role]] [(str (inc i)) role]) role-controls)))

(defn pressed [value] {:aria-pressed value :class (when value "active")})

(defn- tool-button [icon label tooltip action attrs]
  [:button (merge {:type "button" :aria-label label :title tooltip :on-click action} attrs)
   [icons/icon icon]])

(defn destination-status [{:keys [choices] :as choice} error]
  (let [candidate (edit/destination-candidate choice)
        index (first (keep-indexed #(when (= candidate (first %2)) %1) choices))]
    (or error
        (cond
          (= candidate :merge) "Both schemes highlighted · Enter joins"
          index (str "Scheme " (inc index) " of " (count choices) " · Enter joins")
          :else "Click a highlighted arrow or browse with ← / →"))))

(defn destination-controls [{:keys [merge-schemes keep-existing?] :as choice} style {:keys [browse! choose! focus-pressed!]}]
  (let [candidate (edit/destination-candidate choice)]
    [:section.inline-text-tools.reaction-placement-tools {:aria-label "Choose reaction scheme" :style style
                                                          :on-mouse-down focus-pressed!}
     [:div.caption-controls.floating-formatting-toolbar {:role "toolbar" :aria-label "Reaction scheme choices"}
      (when-not keep-existing?
        [:<>
         [tool-button :previous "Previous scheme" "Previous scheme · ←" #(browse! -1) {:aria-keyshortcuts "ArrowLeft"}]
         [tool-button :next "Next scheme" "Next scheme · →" #(browse! 1) {:aria-keyshortcuts "ArrowRight"}]])
      [tool-button :reaction-arrow "Keep separate" (if keep-existing? "Keep the schemes separate"
                                                    "Keep this step in a separate scheme") #(choose! :separate) {}]
      [tool-button :cancel (if (:draft? choice) "Back to step review" "Cancel")
       (if (:draft? choice) "Back to step review · Esc" "Cancel · Esc") #(choose! nil) {:aria-keyshortcuts "Escape"}]
      (when-not keep-existing?
        [tool-button :apply "Join selected scheme" "Join selected scheme · Enter" #(choose! candidate)
         {:aria-keyshortcuts (when (and candidate (not= candidate :merge)) "Enter")
          :disabled (or (nil? candidate) (= :merge candidate))}])
      (when (seq merge-schemes)
        [tool-button :apply-all "Join both schemes" (if (= candidate :merge) "Join both schemes · Enter" "Join both schemes") #(choose! :merge)
         (cond-> (pressed (= candidate :merge))
           (= candidate :merge) (assoc :aria-keyshortcuts "Enter"))])]]))

(defn destination-overlay [document {:keys [choices merge-schemes] :as choice} zoom]
  [:g {:pointer-events "none" :aria-hidden true}
   (for [[scheme ids] choices
         :let [candidate (edit/destination-candidate choice)
               active? (if (= candidate :merge) (some #{scheme} merge-schemes) (= candidate scheme))]]
     ^{:key scheme}
     [:g {:data-reaction-scheme-candidate scheme :data-reaction-scheme-active (when active? true)}
      (for [id ids
            :let [arrow (get-in document [:objects id])
                  style (drawing/style document arrow)]
            :when (= :arrow (:kind arrow))]
        ^{:key id}
        [:g {:data-reaction-scheme-shaft id}
         (arrows/render arrow (assoc style :color (if active? "#147376" "#5B8D89")
                                           :line-width (max (:line-width style) (/ (if active? 3 2) zoom))))])])])

(defn- map-atom-label [document id]
  (let [{:keys [elem isotope] :or {elem :C}} (get-in document [:nodes id])]
    (str isotope (name elem))))

(defn- action-items [menu]
  (vec (array-seq (.querySelectorAll menu "button[role=menuitem]:not(:disabled)"))))

(defn- open-actions! [menu last?]
  (set! (.-open menu) true)
  (some-> ((if last? peek first) (action-items menu)) .focus))

(defn- action-menu-key! [picker-key! close-menu! ^js event]
  (let [menu (.-currentTarget event)
        key (.-key event)
        arrow ({"ArrowDown" 1 "ArrowUp" -1} key)]
    (if (.-open menu)
      (do
        (.stopPropagation event)
        (cond
          (= key "Escape") (do (.preventDefault event) (close-menu! menu))
          (= key "Tab") (close-menu! menu)
          (or arrow (#{"Home" "End"} key))
          (let [items (action-items menu)
                index (.indexOf (to-array items) (.-target event))]
            (.preventDefault event)
            (when (seq items)
              (let [to (case key "Home" 0 "End" (dec (count items))
                             (if (neg? index)
                               (if (pos? arrow) 0 (dec (count items)))
                               (mod (+ index arrow) (count items))))]
                (.focus (items to)))))))
      (if arrow
        (do (.preventDefault event) (.stopPropagation event) (open-actions! menu (neg? arrow)))
        (picker-key! event)))))

(defn- action-menu
  [{:keys [base steps active role bond-review layout-error copy-feedback merge-schemes] :as draft}
   {:keys [change! finish! fit! undo! redo! picker-key! review! focus! copy! help!
           close-menu! focus-pressed! menu-height]}]
  (let [step (edit/current-step draft)
        pairs (when step (reactions/mapped-pairs step))
        route? (> (count steps) 1)
        copy-disabled? (or (not step) layout-error (:pending? copy-feedback))
        action (fn [label run disabled?]
                 [:button {:type "button" :role "menuitem" :tab-index -1 :disabled (boolean disabled?)
                           :on-click (fn [event]
                                       (close-menu! (.closest (.-currentTarget event) "details"))
                                       (run))}
                  label])]
    [:details.toolbox-menu.scheme-action-menu
     {:on-key-down #(action-menu-key! picker-key! close-menu! %)
      :on-toggle (fn [event]
                   (let [menu (.-currentTarget event)]
                     (.setAttribute (.querySelector menu "summary") "aria-expanded" (str (.-open menu)))))
      :on-blur (fn [event]
                 (let [menu (.-currentTarget event)
                       target (.-relatedTarget event)]
                   (when-not (and (instance? js/Node target) (.contains menu target))
                     (set! (.-open menu) false))))}
     [:summary {:role "button" :aria-label "Reaction step actions" :title "Reaction step actions"
                :aria-haspopup "menu" :aria-expanded false
                :on-click (fn [event]
                            (.preventDefault event)
                            (let [menu (.-parentElement (.-currentTarget event))]
                              (if (.-open menu) (close-menu! menu) (open-actions! menu false))))}
      [icons/icon :more]]
     [:div.toolbox-popover.scheme-action-list
      {:role "menu" :aria-label "Reaction step actions" :style {"--toolbox-room" (str menu-height "px")}
       :on-mouse-down focus-pressed!}
      (action "Undo draft edit" undo! (not (edit/undo-available? draft)))
      (action "Redo draft edit" redo! (not (edit/redo-available? draft)))
      (when step
        [:<>
         (action "Move earlier" #(change! edit/move-step -1) (zero? active))
         (action "Move later" #(change! edit/move-step 1) (= active (dec (count steps))))
         (when (edit/reversible-route? draft)
           (action "Reverse route" #(change! edit/reverse-route) false))
         (action "Remove step" #(change! edit/remove-step) false)
         (action "Group fragments (Shift-G)" #(do (change! edit/start-fragment-edit :group) (focus!))
                 (not (edit/member-roles role)))
         (action "Separate fragments (Shift-U)" #(do (change! edit/start-fragment-edit :split) (focus!))
                 (not (edit/member-roles role)))
         (action "Suggest atom maps (M)" #(change! edit/suggest-maps) (not (edit/mappable? step)))])
      (when route?
        [:<>
         (action "Suggest maps for all steps (Shift-M)" #(change! edit/suggest-all-maps) (not-any? edit/mappable? steps))
         (action "Review bond changes for all steps" #(review! :scheme) (not-any? edit/reviewable? steps))])
      (when (and (= role :atom-map) (seq pairs))
        [:div.scheme-action-section {:role "group" :aria-label "Remove atom map"}
         [:h3 {:aria-hidden true} "Remove atom map"]
         (for [[index [a b :as pair]] (map-indexed vector pairs)]
           ^{:key pair}
           (action (str "Pair " (inc index) " · " (map-atom-label base a) " → " (map-atom-label base b))
                   #(change! edit/remove-map pair) false))])
      (when route? (action "Fit route" #(fit! :route) false))
      (when merge-schemes (action "Keep schemes separate" #(finish! true nil :separate) layout-error))
      (action "Fit drawing" #(fit! :drawing) false)
      [:div.scheme-action-section {:role "group" :aria-label "Copy draft"}
       [:h3 {:aria-hidden true} "Copy draft"]
       (action "Copy step artwork" #(copy! :step :svg) copy-disabled?)
       (action "Copy step for ChemDraw" #(copy! :step :cdxml) copy-disabled?)
       (when route?
         [:<>
          (action "Copy route artwork" #(copy! :route :svg) copy-disabled?)
          (action "Copy route for ChemDraw" #(copy! :route :cdxml) copy-disabled?)])]
      (action "Keyboard shortcuts…" help! false)]]))

(defn- step-change-message [{:keys [changes compared unchecked]}]
  (let [counts (frequencies (map :kind changes))
        descriptions (keep (fn [[kind label]]
                             (when-let [n (counts kind)]
                               (str n " " (if (and (= kind :order-changed) (> n 1)) "order changes" label))))
                           [[:formed "formed"] [:broken "broken"] [:order-changed "order change"]])]
    (str (cond
           (seq descriptions) (str/join " · " descriptions)
           (zero? compared) "Map both ends of a bond to review it"
           (= compared unchecked) "Mapped bond orders need review"
           :else "No changes among the checked bonds")
         (when (pos? unchecked) (str " · " unchecked " unchecked")))))

(defn- bond-review-message [{:keys [steps bond-review] :as draft}]
  (let [{:keys [pending? error scope results]} bond-review]
    (cond
      pending? (if (= :scheme scope) "Checking mapped steps…" "Checking mapped bond changes…")
      error error
      :else (let [checked (count results)
                  total (count steps)]
              (str (when (= :scheme scope)
                     (if (= checked total)
                       (str "Reviewed all " total " steps · ")
                       (str "Reviewed " checked " of " total " steps · ")))
                   (if-let [result (edit/active-bond-review draft)]
                     (step-change-message result)
                     "Map at least two atom pairs to review this step"))))))

(defn- map-drag-hint [{:keys [map-preview edge-pan drag-pan]}]
  (let [{:keys [action replaced error]} map-preview]
    (if drag-pan
      "Panning · Release Space to resume the drag"
      (case action
        :add "Release to add an atom pair"
        :remove "Release to remove this atom pair"
        :replace (str "Release to replace " (count replaced) " atom " (if (next replaced) "pairs" "pair"))
        :blocked error
        (if (:active? edge-pan) "Panning at canvas edge" "Drag to an atom on the other side of the step")))))

(defn- role-pick-hint [{:keys [action slot index message]}]
  (case action
    :blocked message
    :step (str "Click to select Step " (inc index))
    :new-step (str "Click to add Step " (inc index))
    :open-scheme "Click to open the linked scheme"
    :pick-fragment "Click to include these atoms in the group"
    :unpick-fragment "Click to remove these atoms from the group preview"
    :split-participant "Click to separate this participant into connected fragments"
    :move (case slot
            :reactants "Click to make this molecule a reactant"
            :products "Click to make this molecule a product"
            :above "Click to assign this condition above the arrow"
            :below "Click to assign this condition below the arrow")
    (:add :remove)
    (str "Click to " (name action) " this "
         (case slot :reactants "reactant" :products "product" :arrows "arrow" :pluses "plus sign" "condition"))
    nil))

(defn panel [{:keys [steps active role error map-start map-hover caption-hover scheme layout? layout-error layout-offset suggestion
                     attachment-warning bond-review role-preview copy-feedback fragment-edit merge-schemes choose-scheme?] :as draft}
             gesture {:keys [change! finish! fit! picker-key! review! focus! caption! guide] :as controls}]
  (let [step (edit/current-step draft)
        caption-target (edit/caption-target draft)
        pairs (when step (reactions/mapped-pairs step))
        mark-count (count (edit/reviewed-centres draft))
        act (fn [action] (fn [event] (action) (when (pos? (.-detail event)) (focus!))))
        message (or layout-error (:message copy-feedback) error (when bond-review (bond-review-message draft))
                    (when merge-schemes "Both schemes highlighted · Enter joins")
                    (when choose-scheme? "Several schemes share a participant · Enter to choose")
                    attachment-warning)
        [apply-label apply-text] (cond merge-schemes ["Join both schemes" "Join"]
                                       choose-scheme? ["Choose scheme…" "Choose"]
                                       :else ["Apply scheme" "Apply"])
        grouping? (= :group (:mode fragment-edit))
        group-ready? (next (:picked fragment-edit))
        shifted? (and layout-offset (not= [0 0] layout-offset))
        role-hint (role-pick-hint role-preview)
        prompt (cond
                 message message
                 grouping? (if group-ready? "Click to pick more, or apply the scheme"
                               "Pick two or more fragments for one participant · Esc cancels the picks")
                 fragment-edit "Click a grouped participant in this role · Esc cancels"
                 (= role :new-step) "Click an arrow to add a step"
                 map-start (if (some #(some #{map-start} %) (:reactants step))
                             "Click the corresponding product atom · Esc clears the pick"
                             "Click the corresponding reactant atom · Esc clears the pick")
                 shifted? "Shifted to clear nearby artwork · Apply scheme to keep it"
                 suggestion suggestion
                 layout? "Arrangement preview · Apply scheme to keep it"
                 :else (nth (first (filter #(= role (first %)) role-controls)) 3 nil))
        pointer-hint (cond
                       (and (= role :atom-map) (:map-dragged? gesture)) (map-drag-hint gesture)
                       layout-error nil
                       caption-hover "Click to edit condition · T"
                       (or (= :step (:action role-preview)) (#{:arrows :pluses :new-step} role)) role-hint
                       fragment-edit role-hint
                       message nil
                       (= :source (:action map-hover)) (str "Click or drag from this "
                                                           (if (= :reactants (:side map-hover)) "reactant" "product") " atom")
                       (or map-start shifted?) nil
                       :else role-hint)]
    [:section.reaction-panel.reaction-scheme {:aria-label "Reaction scheme editor"}
     [:div.reaction-row
      [:div.scheme-steps
       [:select {:aria-label "Reaction step" :value (if step (str active) "") :disabled (empty? steps)
                 :title "Use Left and Right on the canvas to switch steps"
                 :on-key-down picker-key!
                 :on-change #(change! edit/choose-step (js/parseInt (.-value (.-target %))))}
        (when-not step [:option {:value ""} "No step"])
        (for [i (range (count steps))]
          ^{:key i} [:option {:value (str i)} (str "Step " (inc i))])]]
      (when step
        [:div.reaction-roles {:role "group" :aria-label "Assign reaction roles"}
         (for [[index [slot label colour hint icon]] (map-indexed vector role-controls)
               :let [shortcut (str (inc index))
                     assigned (count (if (= slot :atom-map) pairs (get step slot)))]]
           ^{:key slot}
           [tool-button icon label (str label " (" shortcut ") · " assigned " assigned\n" hint)
            (act #(change! edit/choose-role slot))
            (assoc (pressed (= role slot)) :aria-keyshortcuts shortcut :style {:--role-colour colour})])])
      [:div.reaction-actions
       [tool-button :add-reaction-step "Add step" "Add step · Click its arrow"
        (act #(change! edit/choose-role :new-step)) (pressed (= role :new-step))]
       (when (or step (edit/undo-available? draft) (edit/redo-available? draft))
         [action-menu draft controls])
       (when step
         [:<>
          (if (= role :atom-map)
            [tool-button :suggest-maps "Suggest atom maps" "Suggest atom maps (M)"
             (act #(change! edit/suggest-maps)) {:disabled (not (edit/mappable? step)) :aria-keyshortcuts "M"}]
            [tool-button :suggest-roles "Suggest roles" "Suggest roles (G)"
             (act #(change! edit/suggest-roles))
             {:disabled (not-any? edit/unassigned? steps) :aria-keyshortcuts "G"}])
          [tool-button :bond-changes "Bond changes" "Review bonds with both ends mapped"
           (act #(review! :step))
           (assoc (pressed (boolean bond-review)) :disabled (not (or bond-review (edit/reviewable? step))))]
          (when caption-target
            [tool-button :text "Add condition…" (str "Add condition " (name (:side caption-target)) " the arrow (T)")
             #(caption!) {:aria-keyshortcuts "T"}])
          [tool-button :fit-step "Fit step" "Fit the active reaction step (Shift+F)"
           (act #(fit! :step)) {:aria-keyshortcuts "Shift+F"}]])
       (when (seq steps)
         [tool-button :arrange-reaction "Arrange reaction" "Preview an arrangement of the reaction (L)"
          (act #(change! edit/toggle-layout)) (assoc (pressed (boolean layout?)) :aria-keyshortcuts "L")])
       [:div.scheme-finish
        (if map-start
          [tool-button :cancel "Cancel atom pick" "Cancel the pending atom pick (Esc)"
           (act #(change! edit/cancel-map-pick)) {:aria-keyshortcuts "Escape"}]
          [tool-button :cancel "Cancel" "Cancel scheme (Esc)" #(finish! false) {:aria-keyshortcuts "Escape"}])
        [:button.scheme-apply {:type "button" :aria-label apply-label :title (str apply-label " (Enter)")
                               :aria-keyshortcuts "Enter"
                               :disabled (or (some? layout-error) (and (empty? steps) (nil? scheme)))
                               :on-click #(finish! true)}
         [icons/icon (if merge-schemes :apply-all :apply)] [:span apply-text]]]]]
     (when-let [feedback (or pointer-hint prompt)]
       [:div.reaction-feedback
        [:p.reaction-prompt {:role "status" :title feedback} [:span feedback]]
        (cond
          grouping?
          [:button {:type "button" :disabled (not group-ready?) :title "Group the picked fragments and continue editing"
                    :on-click (act #(change! edit/finish-fragment-group))}
           "Group picked"]
          (pos? mark-count)
          [:button {:type "button" :aria-label "Apply scheme and mark bond changes"
                    :title (if (= :scheme (:scope bond-review)) "Apply the scheme and annotate unmarked bonds in the reviewed steps"
                               "Apply the scheme and annotate unmarked, changed bonds in this step")
                    :disabled (boolean layout-error) :on-click #(finish! true true)}
           (str "Apply and mark " mark-count (if (= 1 mark-count) " bond" " bonds"))])])
     guide]))

(defn- entry-items [role entry]
  (case role
    (:reactants :products) (mapv #(vector :nodes %) entry)
    (:above :below) (if-let [atoms (:atoms entry)] (mapv #(vector :nodes %) atoms) [[:objects (:object entry)]])
    (:arrows :pluses) [[:objects entry]]
    []))

(def ^:private change-colours {:formed "#21773F" :broken "#784F86" :order-changed "#367d80"})

(defn overlay [document {:keys [role map-start map-hover role-preview caption-hover fragment-edit merge-schemes] :as draft} zoom gesture]
  (let [step (edit/current-step draft)
        pad (/ 5 zoom)
        point #(get-in document [:nodes % :pos])
        automatic (set (:auto-map step))
        dragging? (:map-dragged? gesture)
        source (point (or (:map-atom gesture) map-start))
        preview (if dragging? (:map-preview gesture) map-hover)
        target (point (if dragging? (:map-target gesture) (:target preview)))
        replaced (set (:replaced preview))
        map-colour (if (= :blocked (:action preview)) "#A86B00" "#784F86")
        role-colour (some (fn [[slot _ colour]] (when (= slot role) colour)) role-controls)]
    [:g {:pointer-events "none" :aria-hidden true :stroke-width (/ 1.4 zoom)}
     (when merge-schemes
       [destination-overlay document
        {:choices (mapv (fn [id] [id (distinct (mapcat :arrows (get-in document [:schemes id])))]) merge-schemes)
         :merge-schemes merge-schemes :candidate :merge}
        zoom])
     (for [[slot _ color] role-controls
           :when (not= :atom-map slot)
           [i entry] (map-indexed vector (get step slot))
           :let [[left top right bottom] (arrange/bounds document (set (entry-items slot entry)))
                 selected? (= role slot)]]
       ^{:key [slot i]}
       [:rect {:x (- left pad) :y (- top pad) :width (+ (- right left) (* 2 pad))
               :height (+ (- bottom top) (* 2 pad)) :rx (/ 4 zoom)
               :stroke color :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom))
               :fill (if selected? color "none") :fill-opacity 0.048 :opacity (if selected? 0.95 0.55)
               :data-reaction-role (name slot)}])
     (for [atoms (:picked fragment-edit)
           :let [[l t r b] (drawing/bounds document atoms [])]]
       ^{:key atoms}
       [:rect {:x (- l pad) :y (- t pad) :width (+ (- r l) (* 2 pad)) :height (+ (- b t) (* 2 pad))
               :rx (/ 4 zoom) :stroke role-colour :fill role-colour :fill-opacity 0.13
               :data-reaction-group-pick true}])
     (when-let [{:keys [action slot entry]} role-preview]
       (let [caution? (#{:remove :blocked :unpick-fragment} action)
             colour (if caution? "#A86B00"
                        (some (fn [[role _ colour]] (when (= slot role) colour)) role-controls))
             attrs {:data-reaction-role-preview (name action)}]
         (if (= slot :arrows)
           (let [arrow (get-in document [:objects entry])]
             [:g attrs (arrows/render arrow (assoc (drawing/style document arrow) :color colour))])
           (let [[left top right bottom] (arrange/bounds document (set (entry-items slot entry)))
                 inset (/ 8 zoom)]
             [:rect (assoc attrs :x (- left inset) :y (- top inset) :width (+ (- right left) (* 2 inset))
                           :height (+ (- bottom top) (* 2 inset)) :rx (/ 4 zoom)
                           :stroke colour :fill (if caution? "none" colour) :fill-opacity 0.07
                           :stroke-dasharray (when caution? (str (/ 3 zoom) " " (/ 2 zoom))))]))))
     (when caption-hover
       [:g {:data-reaction-condition-hover caption-hover :fill "#367d80" :fill-opacity 0.12}
        (map-indexed (fn [index corners]
                       ^{:key index} [:polygon {:points (drawing/points corners)}])
                     (drawing/caption-line-corners document (get-in document [:objects caption-hover])))])
     (for [{:keys [kind bonds]} (:changes (edit/active-bond-review draft))
           id bonds
           :let [[a b] (m/ends (get-in document [:bonds id]))
                 [[x y] [u v]] (or (drawing/visible-bond-axis document a b) [(point a) (point b)])]
           :when (and x u)]
       ^{:key [kind id]}
       [:line {:x1 x :y1 y :x2 u :y2 v :stroke (change-colours kind) :stroke-width (/ 7 zoom)
               :stroke-dasharray (when (= :broken kind) (str (/ 3 zoom) " " (/ 4 zoom)))
               :stroke-opacity 0.48 :stroke-linecap "round" :data-reaction-bond-change (name kind)}])
     (when (= :atom-map role)
       [:g {:font-family "sans-serif" :font-size (/ 10 zoom) :text-anchor "middle"}
        (when (and source (or dragging? (and target (not= :source (:action preview)))))
          (drawing/line source (or target (:last gesture))
                        {:stroke map-colour :stroke-dasharray (str (/ 4 zoom) " " (/ 3 zoom))
                         :data-map-preview (name (:action preview :aim))}))
        (for [[i pair] (map-indexed vector (reactions/mapped-pairs step))
              atom pair :let [[x y] (point atom) auto? (automatic pair)] :when x]
          ^{:key [i atom]}
          [:g {:transform (str "translate(" (+ x (/ 9 zoom)) " " (- y (/ 9 zoom)) ")")
               :opacity (when (replaced pair) 0.4) :data-map-replaced (when (replaced pair) true)
               :data-atom-map (if auto? "automatic" "existing")}
           [:circle {:r (/ 7 zoom) :fill (if auto? "#3B7E88" "#784F86")}]
           [:text {:y (/ 3.2 zoom) :fill "white"} (inc i)]])
        (when-let [[x y] source]
          [:circle {:cx x :cy y :r (/ 7 zoom) :fill "none" :stroke "#784F86" :data-map-source true}])
        (when-let [[x y] target]
          [:circle {:cx x :cy y :r (/ 7 zoom) :fill "none" :stroke map-colour
                    :stroke-dasharray (when (= :source (:action preview)) (str (/ 3 zoom) " " (/ 2 zoom)))
                    :data-map-target (name (:action preview :aim))}])])]))
