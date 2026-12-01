(ns molsketch-cljs.search-panel
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.events :as events]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.structure-search :as search]
            [molsketch-cljs.tool-icons :as icons]
            [molsketch-cljs.util :as v]))

(defn- canvas-bounds [{:keys [view size]}]
  (into [(:x view) (:y view)] (editor/view-point view size)))

(defn- reveal [{:keys [view size] :as state} bounds]
  (if (and bounds (not (every? (partial selection/inside-box? (canvas-bounds state)) (v/box-corners bounds))))
    (let [{:keys [zoom]} (editor/fitted-view bounds size)]
      (editor/change-view state (editor/centered-view (v/box-center bounds) (min (:zoom view) zoom) size) size))
    state))

(defn- submit! [app-state]
  (let [{:keys [base selection text]} (:structure-search @app-state)
        token (js/Object.)
        update-search (fn [state result]
                        (if (and (identical? token (get-in state [:structure-search :token]))
                                 (identical? base (editor/document state)))
                          (update state :structure-search merge result) state))]
    (swap! app-state update :structure-search
           #(-> % (assoc :token token :pending? true :result nil :error nil) (dissoc :hover-index)))
    (-> (search/find-matches base selection text)
        (.then (fn [{:keys [matches smiles] :as result}]
                 (swap! app-state
                        (fn [state]
                          (let [updated (update-search state {:pending? false :result result :index 0
                                                              :text (if (str/blank? text) (or smiles "") text)})]
                            (if (identical? updated state) state
                              (reveal updated (:bounds (first matches)))))))))
        (.catch (fn [error]
                  (swap! app-state update-search {:pending? false :error (.-message error)}))))))

(defn open! [app-state]
  (let [{:keys [selection view] :as state} @app-state
        base (editor/document state)]
    (when (and (seq (:nodes base)) (not (editor/editing? state)) (not (:agent-edit state)))
      (swap! app-state assoc :item-menu nil :molecular-properties nil
             :structure-search {:base base :selection selection :view view :text ""})
      (when (seq (m/selection-nodes base selection)) (submit! app-state)))))

(defn- move! [app-state direction]
  (swap! app-state
         (fn [state]
           (let [{:keys [index result]} (:structure-search state)
                 matches (:matches result)]
             (if (seq matches)
               (let [index (mod (+ index direction) (count matches))]
                 (reveal (update state :structure-search #(-> % (assoc :index index) (dissoc :hover-index)))
                         (:bounds (matches index))))
               state)))))

(defn finish! [{:keys [app-state svg-element]} choice]
  (swap! app-state
         (fn [{:keys [size] :as state}]
           (if-let [{:keys [base view result]} (:structure-search state)]
             (let [matches (:matches result)
                   items (if (= :all choice) (into #{} (mapcat :items) matches)
                             (when (some? choice) (:items (get matches choice))))
                   state (dissoc state :structure-search)]
               (cond
                 (not (identical? base (editor/document state))) state
                 (seq items)
                 (assoc (editor/pointer-leave state) :selection (groups/member-selection (:groups base) items)
                        :symbol-selection nil :tool :select
                        :message (if (= :all choice) "Matching fragments selected" "Matching fragment selected"))
                 :else (editor/change-view state view size)))
             state)))
  (events/focus-canvas! @svg-element))

(defn key! [{:keys [app-state] :as session} ^js event]
  (when-not (.-isComposing (.-nativeEvent event))
    (let [{:keys [index result]} (:structure-search @app-state)
          command (or (.-metaKey event) (.-ctrlKey event))]
      (when-let [action (case (.-key event)
                         "Escape" #(finish! session nil)
                         "ArrowDown" #(move! app-state 1)
                         "ArrowUp" #(move! app-state -1)
                         "Enter" (when (and command (seq (:matches result))) #(finish! session index))
                         nil)]
        (.preventDefault event)
        (.stopPropagation event)
        (action)
        true))))

(defn panel [{:keys [app-state] :as session} {:keys [text pending? error result index]}]
  (let [{:keys [matches limited? skipped drawn-query?]} result
        n (count matches)
        submit-query! (fn [event]
                        (.preventDefault event)
                        ;; The controlled field can still be displaying the previous value.
                        (when-not (str/blank? (get-in @app-state [:structure-search :text]))
                          (submit! app-state)))
        status (cond
                 pending? "Finding matches…"
                 error error
                 result (str (if (pos? n) (str (inc index) " of " n " matches") "No matches")
                             (when limited? " · More possible matches")
                             (when (pos? skipped) (str " · " skipped " unresolved"))))]
    [:section.structure-search {:role "search" :aria-label "Find structure" :on-key-down #(key! session %)}
     [:form.structure-search-bar {:on-submit submit-query!}
      [:input {:type "text" :aria-label "Find structure by SMILES"
               :placeholder (if drawn-query? "Drawn query" "Find SMILES")
               :spell-check false :auto-complete "off" :auto-focus true :value text
               :on-key-down (fn [^js event]
                              (when (and (= "Enter" (.-key event))
                                         (not (or (.-metaKey event) (.-ctrlKey event) (.-isComposing (.-nativeEvent event)))))
                                (submit-query! event)))
               :on-change #(swap! app-state update :structure-search
                                 (fn [search]
                                   (-> search (assoc :text (.. % -target -value))
                                       (dissoc :token :pending? :error :result :hover-index))))}]
      [:button {:type "submit" :aria-label "Find" :title "Find · Enter" :disabled (str/blank? text)
                :on-mouse-down #(.preventDefault %)} (icons/icon :search)]
      [:button {:type "button" :aria-label "Previous match" :title "Previous match · ↑" :disabled (< n 2)
                :on-mouse-down #(.preventDefault %)
                :on-click #(move! app-state -1)} (icons/icon :previous)]
      [:button {:type "button" :aria-label "Next match" :title "Next match · ↓" :disabled (< n 2)
                :on-mouse-down #(.preventDefault %)
                :on-click #(move! app-state 1)} (icons/icon :next)]
      [:button {:type "button" :aria-label "Select match" :disabled (zero? n) :title "Select match · ⌘/Ctrl+Enter"
                :on-click #(finish! session index)} (icons/icon :apply)]
      [:button {:type "button" :aria-label "Select all matches" :title "Select all matches" :disabled (< n 2)
                :on-click #(finish! session :all)} (icons/icon :apply-all)]
      [:button {:type "button" :aria-label "Close structure search" :title "Close · Esc"
                :on-click #(finish! session nil)} (icons/icon :cancel)]]
     [:p.structure-search-status {:aria-live "polite" :title status} status]]))

(defn- padded-bounds [[left top right bottom] pad]
  [(- left pad) (- top pad) (+ right pad) (+ bottom pad)])

(defn- visible-matches [state pad]
  (let [visible (canvas-bounds state)]
    (keep-indexed (fn [i {:keys [bounds] :as match}]
                    (when (v/boxes-intersect? visible bounds)
                      [i match (padded-bounds bounds pad)]))
                  (get-in state [:structure-search :result :matches]))))

(defn- match-at [{:keys [view structure-search] :as state} point]
  (let [{:keys [base index]} structure-search
        pad (/ 6 (:zoom view))
        candidates (filter (fn [[_ _ box]] (selection/inside-box? box point)) (visible-matches state pad))]
    (if (next candidates)
      (let [distances (into {} (map (fn [[distance id]] [id distance]))
                            (selection/bond-hits base point (* 2 pad) true))
            distance (fn [[kind id]]
                       (case kind
                         :bonds (get distances id js/Infinity)
                         :nodes (let [{[a b] :box} (drawing/label-layout base id)]
                                  (selection/box-distance (into a b) point))
                         js/Infinity))]
        (ffirst (sort-by (fn [[i {:keys [items bounds]}]]
                          [(reduce min js/Infinity (map distance items))
                           (if (= i index) 0 1) (v/distance-squared point (v/box-center bounds)) i])
                        candidates)))
      (ffirst candidates))))

(defn- event-match [state event]
  (when-let [point (events/svg-point (.-currentTarget event) event)]
    (match-at state point)))

(defn- set-hover [state index]
  (if-let [search (:structure-search state)]
    (if (= index (:hover-index search)) state
      (assoc state :structure-search (if (some? index) (assoc search :hover-index index)
                                        (dissoc search :hover-index))))
    state))

(defn overlay [{:keys [app-state] :as session} {:keys [view structure-search] :as state}]
  (let [{:keys [index hover-index]} structure-search
        pad (/ 6 (:zoom view))]
    [:g {:class "structure-search-matches"
         :on-pointer-move #(swap! app-state (fn [state] (set-hover state (event-match state %))))
         :on-pointer-leave #(swap! app-state set-hover nil)
         :on-click #(when-let [i (event-match @app-state %)] (finish! session i))}
     (for [[i _ [l t r b]] (visible-matches state pad)
           :let [active? (= i index)
                 hovered? (= i hover-index)]]
       ^{:key i}
       [:rect {:x l :y t :width (- r l) :height (- b t)
               :rx pad :stroke-width (/ (if (or active? hovered?) 2 1) (:zoom view))
               :data-structure-match i :data-active-match (when active? true)
               :data-hover-match (when hovered? true) :aria-hidden true}])]))
