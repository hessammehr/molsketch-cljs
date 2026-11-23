(ns molsketch-cljs.agent-panel
  (:require [molsketch-cljs.agent :as agent]
            [molsketch-cljs.agent-preview :as preview]
            [molsketch-cljs.drawing :as drawing]))

(defn- committed [state] (get-in state [:history :present]))

(defn capture [state]
  (let [snapshot (agent/inspect (committed state) (:selection state))]
    (assoc state :agent-edit {:snapshot (agent/json snapshot)
                              :input (agent/json {:version 1 :base (:revision snapshot) :commands []})})))

(defn open! [state]
  (swap! state #(if (agent/ready? %) (capture %)
                 (assoc % :message "Finish or cancel the current edit before opening commands"))))

(defn preview! [state]
  (let [current @state]
    (if-not (agent/ready? current)
      (swap! state assoc-in [:agent-edit :error] "Finish or cancel the current edit before previewing commands")
      (let [input (get-in current [:agent-edit :input])
            document (committed current)
            selection (:selection current)
            request (js-obj)
            current? #(identical? request (get-in @state [:agent-edit :request]))]
        (swap! state update :agent-edit #(-> % (dissoc :error :result :comparison :before? :whole?) (assoc :request request)))
        (-> (js/Promise.resolve input)
            (.then (fn [input]
                     (let [plan (agent/parse input)]
                       (-> (agent/apply-plan document selection plan)
                           (.then #(assoc % :base (:base plan) :command-count (count (:commands plan))))))))
            (.then (fn [result]
                     (when (current?)
                       (agent/require! (and (agent/ready? @state)
                                            (= document (committed @state)) (= selection (:selection @state)))
                                       "The drawing or selection changed during preview. Refresh the snapshot and revise the plan.")
                       (let [comparison (assoc (preview/frames document (:document result) (:selection result))
                                               :original document
                                               :snapshot (agent/json (agent/inspect (:document result) (:selection result))))]
                         (swap! state update :agent-edit #(-> % (dissoc :request)
                                                             (assoc :result result :comparison comparison)))))))
            (.catch (fn [error]
                      (when (current?)
                        (swap! state update :agent-edit #(-> % (dissoc :request) (assoc :error (.-message error))))))))))))

(defn apply! [state]
  (try
    (let [{:keys [result]} (:agent-edit @state)]
      (agent/require! (some? result) "Preview the commands first")
      (swap! state #(let [changed? (not= (committed %) (:document result))]
                     (-> % (agent/apply-result (:base result) result) capture
                         (assoc :message (if changed? (str "Applied " (:command-count result) " commands · one undo step")
                                             "Selection updated"))))))
    (catch :default error (swap! state assoc-in [:agent-edit :error] (.-message error)))))

(defn- comparison-view [state {:keys [result comparison before? whole?]}]
  (let [{:keys [whole focus original snapshot changed-steps]} comparison
        document (if before? original (:document result))
        [l t r b] (if whole? whole focus)]
    [:div.command-preview
     [:div.command-preview-controls
      [:button {:aria-pressed (boolean before?) :on-click #(swap! state assoc-in [:agent-edit :before?] true)} "Before"]
      [:button {:aria-pressed (not before?) :on-click #(swap! state assoc-in [:agent-edit :before?] false)} "After"]
      (when (not= whole focus)
        [:button {:aria-pressed (boolean whole?) :on-click #(swap! state update-in [:agent-edit :whole?] not)} "Whole drawing"])]
     [:svg {:role "img" :aria-label (if before? "Before commands" "After commands")
            :viewBox (str (- l 6) " " (- t 6) " " (+ 12 (- r l)) " " (+ 12 (- b t)))}
      (drawing/structure document)]
     (when (pos? changed-steps)
       [:p (if (= 1 changed-steps) "1 reaction step changed" (str changed-steps " reaction steps changed"))])
     (for [[index notice] (map-indexed vector (:notices result))]
       ^{:key index} [:p notice])
     [:details
      [:summary "Preview snapshot"]
      [:textarea {:aria-label "Preview snapshot" :value snapshot :read-only true :rows 5}]]]))

(defn panel [state focus!]
  (let [{:keys [snapshot input error request result] :as edit} (:agent-edit @state)]
    [:aside.command-panel {:role "dialog" :aria-label "Drawing commands"
                           :on-key-down #(when (= "Escape" (.-key %)) (.stopPropagation %) (swap! state dissoc :agent-edit) (focus!))}
     [:div.command-heading [:strong "Drawing commands"]
      [:button {:on-click #(do (swap! state dissoc :agent-edit) (focus!)) :aria-label "Close drawing commands"} "Close"]]
     [:label [:span "Drawing snapshot"]
      [:textarea {:aria-label "Drawing snapshot" :value snapshot :read-only true :rows 3}]]
     [:button {:on-click #(swap! state capture)} "Refresh snapshot"]
     [:label [:span "Command plan"]
      [:textarea {:aria-label "Command plan" :value input :rows 10 :spell-check false :auto-focus true
                  :on-change #(let [value (.-value (.-target %))]
                                (swap! state update :agent-edit
                                       (fn [panel] (-> panel (dissoc :result :comparison :error :request) (assoc :input value)))))}]]
     (when error [:p.atom-error {:role "alert"} error])
     (when result [comparison-view state edit])
     [:div.atom-actions
      [:button {:on-click #(preview! state) :disabled (some? request)} (if request "Preparing…" "Preview commands")]
      [:button {:on-click #(apply! state) :disabled (nil? result)} "Apply commands"]]]))
