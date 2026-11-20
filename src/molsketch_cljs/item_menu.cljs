(ns molsketch-cljs.item-menu
  (:require [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.alternative-groups :as alternatives]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.events :as events]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reactions :as reactions]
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
    :objects (let [{:keys [kind from to]} (get-in document [:objects id])]
               (when (= kind :arrow) (v/scale (v/translate from to) 0.5)))
    nil))

(defn- position-style [canvas [client-x client-y]]
  (let [box (.getBoundingClientRect canvas)
        width (.-width box) height (.-height box)
        x (- client-x (.-left box)) y (min height (max 0 (- client-y (.-top box))))
        above? (> y (/ height 2))]
    {(if above? :bottom :top) (+ 5 (if above? (- height y) y))
     :left (max 6 (min (+ x 5) (- width 250)))
     :max-height (max 48 (- (if above? y (- height y)) 11))}))

(defn open! [state canvas target client-point]
  (when (and canvas (not (#{:bridge :template} (:tool @state)))
             (not-any? @state [:gesture :alignment :branch-edit :reaction-edit :reaction-extension :atom-edit :bond-edit :arrow-edit
                               :style-edit :text-edit :stereo-edit :repeat-edit :transform-edit :condense-edit
                               :template-panel :structure-input :import-request :cleanup-edit :alternative-edit]))
    (when-let [[x y] (target-position (editor/document @state) target)]
      (let [p (.matrixTransform (js/DOMPoint. x y) (.getScreenCTM (events/canvas-layer canvas)))]
        (swap! state assoc :item-menu
               {:target target :style (position-style canvas (or client-point [(.-x p) (.-y p)]))})
        true))))

(defn- close! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :item-menu)
  (some-> @svg-element .focus))

(defn- choose! [{:keys [app-state svg-element]} selection change! dialog?]
  (swap! app-state #(-> % (dissoc :item-menu) (assoc :selection selection :hover nil)))
  (change!)
  (when-not dialog? (some-> @svg-element .focus)))

(defn- key-down! [session event]
  (.stopPropagation event)
  (let [key (.-key event)
        delta ({"ArrowDown" 1 "ArrowUp" -1 "ArrowRight" 1 "ArrowLeft" -1} key)]
    (cond
      (= "Escape" key) (do (.preventDefault event) (close! session))
      (or delta (#{"Home" "End"} key))
      (let [buttons (vec (array-seq (.querySelectorAll (.-currentTarget event) "button")))
            index (or (first (keep-indexed #(when (identical? %2 (.-target event)) %1) buttons)) 0)
            to (case key "Home" 0 "End" (dec (count buttons)) (mod (+ index delta) (count buttons)))]
        (.preventDefault event)
        (some-> (get buttons to) .focus)))))

(defn- menu-attrs [{:keys [app-state] :as session} style label]
  {:role "menu" :aria-label label :style style
   :on-key-down #(key-down! session %)
   :on-blur #(when-not (and (some-> (.-relatedTarget %) .-nodeType)
                            (.contains (.-currentTarget %) (.-relatedTarget %)))
               (swap! app-state dissoc :item-menu))})

(defn- arrow-panel [{:keys [app-state] :as session} {:keys [target style]} edit!]
  (let [id (second target)
        linked (reactions/linked-step (editor/document @app-state) id)
        pick! (fn [scope]
                (choose! session #{target}
                         #(swap! app-state (fn [state] (or (editor/select-reaction-artwork state id scope false) state)))
                         false))]
    [:div.item-menu (menu-attrs session style "Arrow options")
     (when linked
       [:button {:type "button" :role "menuitem" :auto-focus true :title "Space over the arrow"
                 :on-click #(pick! :step)}
        "Select reaction step"])
     (when (> (count (:steps linked)) 1)
       [:button {:type "button" :role "menuitem" :title "Shift+Space over the arrow"
                 :on-click #(pick! :route)}
        "Select reaction route"])
     [:button {:type "button" :role "menuitem" :title "Enter" :auto-focus (not linked)
               :on-click #(choose! session #{target} edit! true)}
      "Edit arrow…"]]))

(defn- atom-bond-panel [{:keys [app-state] :as session} {:keys [target style]} options previews edit! clean! flip! stereo!]
  (let [state @app-state
        document (editor/document state)
        atom? (= :nodes (first target))
        entity (get-in document target)
        abbreviation (when atom? (:abbreviation entity))
        selection (:selection state)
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
        choose #(choose! session #{target} %1 %2)]
    [:div.item-menu (menu-attrs session style (if atom? "Atom options" "Bond options"))
     (cond
       (:ports abbreviation) nil
       atom?
       [:div.item-elements {:role "none"}
        (for [[i [element label]] (map-indexed vector elements)]
          ^{:key element}
          [:button {:type "button" :role "menuitem" :aria-label label :title label
                    :aria-current (when (= element (:elem entity :C)) true)
                    :auto-focus (zero? i)
                    :on-click #(choose (fn [] (swap! app-state editor/set-element element)) false)}
           (name element)])]
       :else (for [[i [label properties _]] (map-indexed vector options)]
         ^{:key label}
         [:button {:type "button" :role "menuitem" :auto-focus (zero? i)
                   :aria-current (when (= properties {:order (:order entity 1) :display (:display entity :solid)}) true)
                   :on-click #(choose (fn [] (swap! app-state editor/set-bond properties)) false)}
          [:span.brush-type (previews label) label]]))
     (when (and atom? (nil? abbreviation) (atoms/simple-label? entity))
       [:div.item-charges {:role "none"}
        (for [[delta sign action] [[1 "+" "Increase charge"] [-1 "−" "Decrease charge"]]]
          ^{:key delta}
          [:button {:type "button" :role "menuitem" :aria-label action :title (str action " (" sign ")")
                    :on-click #(choose (fn [] (swap! app-state editor/adjust-charge delta)) false)}
           (str "Charge " sign)])])
     (when center
       [:<>
        [:button {:type "button" :role "menuitem" :title "Shift+I"
                  :on-click #(choose (fn [] (stereo! center :invert)) false)}
         "Invert stereocentre"]
        [:button {:type "button" :role "menuitem"
                  :on-click #(choose (fn [] (stereo! center :unknown)) false)}
         "Mark stereochemistry unknown"]])
     (when (seq (m/stereo-targets document stereo-items))
       [:button {:type "button" :role "menuitem" :title "Shift+S"
                 :on-click #(choose! session stereo-items (fn [] (swap! app-state editor/begin-stereo-edit)) true)}
        "Stereo groups…"])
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
        [:button {:type "button" :role "menuitem" :title "E" :auto-focus (boolean (:ports abbreviation))
                  :on-click #(choose (fn [] (swap! app-state editor/expand-abbreviations)) false)}
         "Expand abbreviation"]
        [:button {:type "button" :role "menuitem" :title "T"
                  :on-click #(choose edit! true)}
         "Rename abbreviation…"]
        (when (abbreviations/replaceable? document (second target))
          [:button {:type "button" :role "menuitem"
                    :on-click #(choose (fn [] (swap! app-state editor/begin-group-replacement (second target))) true)}
           "Replace group…"])])
     [:button {:type "button" :role "menuitem" :class "item-inspector"
               :title "Shift+V" :on-click #(choose (fn [] (swap! app-state editor/select-molecule target false)) false)}
      "Select molecule"]
     (when (reaction-geometry/linked-reagent document target)
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/unlink-reagent target)) false)}
        "Unlink reaction reagent"])
     (when (or (not atom?) (seq (m/incident-bonds document (second target))))
       [:button {:type "button" :role "menuitem" :on-click #(choose clean! false)}
        "Clean up molecule…"])
     (when (and (not atom?) (seq (arrange/branch-sides document (second target))))
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/begin-branch-edit (second target))) false)}
        "Rotate branch…"])
     (when branch
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose (fn [] (swap! app-state editor/arm-branch-copy (second target) branch)) false)}
        "Copy branch to atom…"])
     (when (and (not atom?) (seq (arrange/alkene-sides document (second target))))
       [:button {:type "button" :role "menuitem" :on-click #(choose (fn [] (flip! (second target))) false)}
        "Flip alkene geometry…"])
     (when-not abbreviation
       [:button {:type "button" :role "menuitem"
                 :on-click #(choose edit! true)}
        (cond (:element-list entity) "Edit atom list…" atom? "Edit atom…" :else "Edit bond…")])]))

(defn panel [session menu options previews edit! clean! flip! stereo!]
  (if (= :objects (first (:target menu)))
    [arrow-panel session menu edit!]
    [atom-bond-panel session menu options previews edit! clean! flip! stereo!]))
