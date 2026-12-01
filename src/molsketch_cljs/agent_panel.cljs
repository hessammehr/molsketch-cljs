(ns molsketch-cljs.agent-panel
  (:require [molsketch-cljs.agent :as agent]
            [molsketch-cljs.agent-preview :as preview]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.tool-icons :as icons]
            [reagent.core :as r]))

(defn- context [state]
  (agent/selection-context (get-in state [:history :present]) (:selection state)))

(defn- capture [state & [draft]]
  (let [[document selection :as context] (context state)
        snapshot (agent/inspect document selection)
        starter (agent/json {:version 1 :base (:revision snapshot) :commands []})]
    (assoc state :agent-edit {:snapshot (agent/json snapshot)
                              :context context :starter starter :input (or draft starter)})))

(defn- refresh [state]
  (let [{:keys [input starter]} (:agent-edit state)]
    (capture state (when (not= input starter) input))))

(defn- stale? [state]
  (not= (context state) (get-in state [:agent-edit :context])))

(defn blocked-bonds [state]
  (when-let [bonds (seq (get-in state [:agent-edit :unpainted-bonds]))]
    (when-not (stale? state) bonds)))

(defn open! [state]
  (swap! state #(cond (:agent-edit %) %
                     (agent/ready? %) (capture %)
                     :else (assoc % :message "Finish or cancel the current edit before opening commands"))))

(defn preview! [state]
  (let [current @state]
    (if-not (agent/ready? current)
      (swap! state assoc-in [:agent-edit :error] "Finish or cancel the current edit before previewing commands")
      (let [input (get-in current [:agent-edit :input])
            [document selection :as base] (context current)
            request (js-obj)
            current? #(identical? request (get-in @state [:agent-edit :request]))]
        (swap! state update :agent-edit #(-> % (dissoc :error :unpainted-bonds :result :comparison :before? :whole?) (assoc :request request)))
        (-> (js/Promise.resolve input)
            (.then (fn [input]
                     (let [plan (agent/parse input)]
                       (-> (agent/apply-plan document selection plan)
                           (.then #(assoc % :base (:base plan) :command-count (count (:commands plan))))))))
            (.then (fn [result]
                     (when (current?)
                       (agent/require! (and (agent/ready? @state) (= base (context @state)))
                                       "The drawing or selection changed during preview. Refresh the snapshot and revise the plan.")
                       (let [comparison (assoc (preview/frames document (:document result) (:selection result))
                                               :original document
                                               :reaction-changes (preview/reaction-changes document (:document result))
                                               :snapshot (agent/json (agent/inspect (:document result) (:selection result))))]
                         (swap! state update :agent-edit #(-> % (dissoc :request)
                                                             (assoc :result result :comparison comparison)))))))
            (.catch (fn [error]
                      (when (current?)
                        (let [bonds (filterv #(drawing/bond-ink-box (drawing/bond document %))
                                             (:unpainted-bonds (ex-data error)))]
                          (swap! state update :agent-edit #(-> % (dissoc :request)
                                                                (assoc :error (.-message error) :unpainted-bonds bonds))))))))))))

(defn apply! [state]
  (try
    (let [{:keys [result]} (:agent-edit @state)]
      (agent/require! (some? result) "Preview the commands first")
      (swap! state #(let [changed? (not= (first (context %)) (:document result))]
                     (-> % (agent/apply-result (:base result) result) capture
                         (assoc :message (if changed? (str "Applied " (:command-count result) " commands · one undo step")
                                             "Selection updated"))))))
    (catch :default error (swap! state assoc-in [:agent-edit :error] (.-message error)))))

(defn- reaction-change-list [label entries]
  [:ul {:role "list" :aria-label label}
   (for [[index change] (map-indexed vector entries)]
     ^{:key index} [:li change])])

(defn- reaction-summary [changes]
  (let [[first-rows more] (split-at 2 changes)]
    [:div.command-reaction-changes
     [reaction-change-list "Reaction changes" first-rows]
     (when (seq more)
       [:details
        [:summary (str (count more) " more reaction " (if (next more) "changes" "change"))]
        [reaction-change-list "More reaction changes" more]])]))

(defn- comparison-view [state {:keys [result comparison before? whole?]}]
  (let [{:keys [whole focus original snapshot reaction-changes]} comparison
        document (if before? original (:document result))
        [l t r b] (if whole? whole focus)]
    [:div.command-preview
     (when (seq reaction-changes) [reaction-summary reaction-changes])
     [:div.command-preview-controls
      [:button {:aria-pressed (boolean before?) :on-click #(swap! state assoc-in [:agent-edit :before?] true)} "Before"]
      [:button {:aria-pressed (not before?) :on-click #(swap! state assoc-in [:agent-edit :before?] false)} "After"]
      (when (not= whole focus)
        [:button {:aria-pressed (boolean whole?) :on-click #(swap! state update-in [:agent-edit :whole?] not)} "Whole drawing"])]
     [:svg {:role "img" :aria-label (if before? "Before commands" "After commands")
            :viewBox (str (- l 6) " " (- t 6) " " (+ 12 (- r l)) " " (+ 12 (- b t)))}
      (drawing/structure document)]
     (for [[index notice] (map-indexed vector (:notices result))]
       ^{:key index} [:p notice])
     [:details
      [:summary "Preview snapshot"]
      [:textarea {:aria-label "Preview snapshot" :value snapshot :read-only true :rows 5}]]]))

(defn panel [state focus!]
  (r/with-let [body (volatile! nil)
               attach #(vreset! body %)
               last-result (volatile! nil)]
    (let [current @state
          {:keys [snapshot input error request result] :as edit} (:agent-edit current)
          outdated? (stale? current)
          ready? (agent/ready? current)
          visible-result (or error (when outdated? :stale) result)
          close! #(do (swap! state dissoc :agent-edit) (focus!))]
      (when-not (identical? @last-result visible-result)
        (vreset! last-result visible-result)
        (when visible-result
          (r/after-render #(when-let [element @body] (set! (.-scrollTop element) 0)))))
      [:aside.command-panel {:role "dialog" :aria-label "Drawing commands"
                             :on-key-down #(when (= "Escape" (.-key %)) (.stopPropagation %) (close!))}
       [:div.command-heading
        [:strong "Commands"]
        [:button {:type "button" :on-click #(swap! state refresh) :disabled (not ready?)
                  :aria-label "Refresh snapshot" :title "Refresh snapshot"} [icons/icon :reset]]
        [:button {:type "button" :on-click #(preview! state) :aria-label "Preview commands" :aria-busy (boolean request)
                  :disabled (or (some? request) outdated? (not ready?))}
         (if request "Preparing…" "Preview")]
        [:button.command-apply {:type "button" :on-click #(apply! state) :aria-label "Apply commands"
                                :disabled (or (nil? result) outdated? (not ready?))} "Apply"]
        [:button {:type "button" :on-click close! :aria-label "Close drawing commands" :title "Close · Esc"
                  :aria-keyshortcuts "Escape"} [icons/icon :cancel]]]
       [:div.command-body {:ref attach}
        (when outdated?
          [:p {:aria-live "polite"} "Drawing or selection changed. Refresh the snapshot and review the plan."])
        (when error [:p.atom-error {:role "alert"} error])
        (when (and result (not outdated?)) [comparison-view state edit])
        [:label [:span "Command plan"]
         [:textarea {:aria-label "Command plan" :value input :rows 8 :spell-check false :auto-focus true
                     :on-change #(let [value (.-value (.-target %))]
                                   (swap! state update :agent-edit
                                          (fn [panel] (-> panel (dissoc :result :comparison :error :unpainted-bonds :request)
                                                          (assoc :input value)))))}]]
        [:label [:span "Drawing snapshot"]
         [:textarea {:aria-label "Drawing snapshot" :value snapshot :read-only true :rows 3}]]]])))
