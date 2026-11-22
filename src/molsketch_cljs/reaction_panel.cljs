(ns molsketch-cljs.reaction-panel
  (:require [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as edit]
            [molsketch-cljs.reactions :as reactions]))

(def role-controls
  [[:reactants "Reactants" "#367d80" "Click a reactant molecule"]
   [:products "Products" "#21773F" "Click a product molecule"]
   [:above "Above arrow" "#536876" "Click a caption or molecule above the arrow"]
   [:below "Below arrow" "#536876" "Click a caption or molecule below the arrow"]
   [:pluses "Plus signs" "#536876" "Click a plus sign"]
   [:arrows "Arrows" "#355CAB" "Click an arrow to add or remove it from this step"]
   [:atom-map "Atom maps" "#784F86" "Pick one atom per side or drag between them. M suggests maps."]])

(def shortcuts
  (into {} (map-indexed (fn [i [role]] [(str (inc i)) role]) role-controls)))

(def primary-roles #{:reactants :products :above :below})

(defn pressed [value] {:aria-pressed value :class (when value "active")})

(defn- map-atom-label [document id]
  (let [{:keys [elem isotope] :or {elem :C}} (get-in document [:nodes id])]
    (str isotope (name elem))))

(defn- bond-review-message [{:keys [pending? error result]}]
  (cond
    pending? "Checking mapped bond changes…"
    error error
    result (let [{:keys [changes compared unchecked]} result
                 counts (frequencies (map :kind changes))
                 descriptions (keep (fn [[kind label]]
                                      (when-let [n (counts kind)] (str n " " (if (and (= kind :order-changed) (> n 1))
                                                                                 "order changes" label))))
                                    [[:formed "formed"] [:broken "broken"] [:order-changed "order change"]])]
             (str (cond
                    (seq descriptions) (str/join " · " descriptions)
                    (zero? compared) "Map both ends of a bond to review it"
                    (= compared unchecked) "Mapped bond orders need review"
                    :else "No changes among the checked bonds")
                  (when (pos? unchecked) (str " · " unchecked " unchecked"))))))

(defn- map-drag-hint [{:keys [action replaced error]}]
  (case action
    :add "Release to add an atom pair"
    :remove "Release to remove this atom pair"
    :replace (str "Release to replace " (count replaced) " atom " (if (next replaced) "pairs" "pair"))
    :blocked error
    "Drag to an atom on the other side of the step"))

(defn panel [{:keys [base steps active role error map-start scheme layout? layout-error layout-offset suggestion attachment-warning bond-review] :as draft}
             gesture change! finish! fit! review!]
  (let [step (edit/current-step draft)
        pairs (when step (reactions/mapped-pairs step))
        map-drag? (and (= role :atom-map) (:map-dragged? gesture))
        prompt (cond
                 (or error layout-error) (or error layout-error)
                 bond-review (bond-review-message bond-review)
                 attachment-warning attachment-warning
                 (= role :new-step) "Click an arrow to add a step"
                 map-start (if (some #(some #{map-start} %) (:reactants step))
                             "Click the corresponding product atom"
                             "Click the corresponding reactant atom")
                 (and layout-offset (not= [0 0] layout-offset)) "Shifted to clear nearby artwork · Apply scheme to keep it"
                 suggestion suggestion
                 :else (nth (first (filter #(= role (first %)) role-controls)) 3 nil))]
    [:section.reaction-panel {:aria-label "Reaction scheme editor"}
     [:div.reaction-row
      [:select {:aria-label "Reaction step" :value (if step (str active) "") :disabled (empty? steps)
                :title "Use Left and Right on the canvas to switch steps"
                :on-change #(change! edit/choose-step (js/parseInt (.-value (.-target %))))}
       (when-not step [:option {:value ""} "No step"])
       (for [i (range (count steps))]
         ^{:key i} [:option {:value (str i)} (str "Step " (inc i))])]
      [:button (merge (pressed (= role :new-step)) {:on-click #(change! edit/choose-role :new-step)}) "Add step"]
      (when step
        [:<>
         [:div.reaction-roles {:role "group" :aria-label "Assign reaction roles"}
          (for [[slot label _ hint] role-controls :when (primary-roles slot)]
            ^{:key slot}
            [:button (merge (pressed (= role slot))
                            {:type "button" :title hint :on-click #(change! edit/choose-role slot)})
             label])]
         [:select {:aria-label "Pick reaction role" :value (if (= role :new-step) "" (name role))
                   :title "Press 1–7 on the canvas to change the role"
                   :on-change #(change! edit/choose-role (keyword (.-value (.-target %))))}
          (when (= role :new-step) [:option {:value ""} "Choose role"])
          (for [[slot label] role-controls
                :let [n (count (if (= slot :atom-map) pairs (get step slot)))]]
            ^{:key slot} [:option {:value (name slot)} (str label " · " n)])]
         [:select {:aria-label "Reaction step actions" :value ""
                   :on-change (fn [event]
                                (let [action (.-value (.-target event))]
                                  (case action
                                    "earlier" (change! edit/move-step -1)
                                    "later" (change! edit/move-step 1)
                                    "remove" (change! edit/remove-step)
                                    "suggest" (change! edit/suggest-roles)
                                    "maps" (change! edit/suggest-maps)
                                    "all-maps" (change! edit/suggest-all-maps)
                                    "fit" (fit!)
                                    (when-let [[_ index] (re-matches #"remove-map-(\d+)" action)]
                                      (when-let [pair (get pairs (js/parseInt index 10))]
                                        (change! edit/remove-map pair))))))}
          [:option {:value ""} "Step actions…"]
          [:option {:value "earlier" :disabled (zero? active)} "Move earlier"]
          [:option {:value "later" :disabled (= active (dec (count steps)))} "Move later"]
          [:option {:value "remove"} "Remove step"]
          [:option {:value "suggest" :disabled (not-any? edit/unassigned? steps)} "Suggest roles (G)"]
          [:option {:value "maps" :disabled (not (edit/mappable? step))} "Suggest atom maps (M)"]
          (when (> (count steps) 1)
            [:option {:value "all-maps" :disabled (not-any? edit/mappable? steps)} "Suggest maps for all steps (Shift-M)"])
          (when (and (= role :atom-map) (seq pairs))
            [:optgroup {:label "Remove atom map"}
             (for [[index [a b :as pair]] (map-indexed vector pairs)]
               ^{:key pair} [:option {:value (str "remove-map-" index)}
                             (str "Pair " (inc index) " · " (map-atom-label base a) " → " (map-atom-label base b))])])
          [:option {:value "fit"} "Fit drawing"]]
         [:button {:type "button" :title "G" :disabled (not-any? edit/unassigned? steps)
                   :on-click #(change! edit/suggest-roles)}
          "Suggest roles"]])
      [:div.reaction-actions
       (when step
         [:button (merge (pressed (boolean bond-review))
                         {:type "button" :title "Review bonds with both ends mapped"
                          :disabled (< (count pairs) 2) :on-click review!}) "Bond changes"])
       (when (seq steps)
         [:button (merge (pressed (boolean layout?))
                         {:title "Preview an arrangement of the reaction (L)"
                          :on-click #(change! edit/toggle-layout)}) "Arrange reaction"])
       [:button {:on-click #(finish! false)} "Cancel"]
       [:button {:disabled (or (some? layout-error) (and (empty? steps) (nil? scheme)))
                 :on-click #(finish! true)} "Apply scheme"]]]
     (when prompt
       [:p.reaction-prompt {:role "status"}
        [:span {:aria-hidden (when map-drag? true)} prompt]
        (when map-drag? [:span.reaction-drag-hint (map-drag-hint (:map-preview gesture))])])]))

(defn role-items [step role]
  (case role
    (:reactants :products) (map #(mapv (fn [id] [:nodes id]) %) (get step role))
    (:above :below) (map (fn [{:keys [atoms object]}]
                          (if atoms (mapv #(vector :nodes %) atoms) [[:objects object]])) (get step role))
    (:arrows :pluses) (map #(vector [:objects %]) (get step role))
    []))

(def ^:private change-colours {:formed "#21773F" :broken "#784F86" :order-changed "#367d80"})

(defn overlay [document {:keys [role map-start map-hover bond-review] :as draft} zoom gesture]
  (let [step (edit/current-step draft)
        pad (/ 5 zoom)
        point #(get-in document [:nodes % :pos])
        automatic (set (:auto-map step))
        dragging? (:map-dragged? gesture)
        source (point (or (:map-atom gesture) map-start))
        preview (if dragging? (:map-preview gesture) map-hover)
        target (point (if dragging? (:map-target gesture) (:target preview)))
        replaced (set (:replaced preview))
        map-colour (if (= :blocked (:action preview)) "#A86B00" "#784F86")]
    [:g {:pointer-events "none" :aria-hidden true :stroke-width (/ 1.4 zoom)}
     (for [[slot _ color] role-controls
           [i items] (map-indexed vector (role-items step slot))
           :let [[left top right bottom] (arrange/bounds document (set items))
                 selected? (= role slot)]]
       ^{:key [slot i]}
       [:rect {:x (- left pad) :y (- top pad) :width (+ (- right left) (* 2 pad))
               :height (+ (- bottom top) (* 2 pad)) :rx (/ 4 zoom)
               :stroke color :stroke-dasharray (str (/ 3 zoom) " " (/ 2 zoom))
               :fill (if selected? color "none") :fill-opacity 0.048 :opacity (if selected? 0.95 0.55)
               :data-reaction-role (name slot)}])
     (for [{:keys [kind bonds]} (get-in bond-review [:result :changes])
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
        (when (and source (or target dragging?))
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
          [:circle {:cx x :cy y :r (/ 7 zoom) :fill "none" :stroke "#784F86"}])
        (when-let [[x y] target]
          [:circle {:cx x :cy y :r (/ 7 zoom) :fill "none" :stroke map-colour
                    :data-map-target (name (:action preview :aim))}])])]))
