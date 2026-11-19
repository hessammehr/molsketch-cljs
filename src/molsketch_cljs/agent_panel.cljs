(ns molsketch-cljs.agent-panel
  (:require [molsketch-cljs.agent :as agent]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.drawing :as drawing]))

(defn capture [state]
  (let [snapshot (agent/inspect (editor/document state) (:selection state))]
    (assoc state :agent-edit {:snapshot (agent/json snapshot)
                              :input (agent/json {:version 1 :base (:revision snapshot) :commands []})})))

(defn open! [state]
  (swap! state #(if (some % [:gesture :atom-edit :bond-edit :arrow-edit :stereo-edit :text-edit])
                 (assoc % :message "Finish or cancel the current edit before opening commands") (capture %))))

(defn preview! [state]
  (let [input (get-in @state [:agent-edit :input])
        document (editor/document @state) selection (:selection @state)]
    (swap! state update :agent-edit #(-> % (dissoc :error :result) (assoc :busy true)))
    (-> (js/Promise.resolve input)
        (.then agent/parse)
        (.then #(agent/apply-plan document selection %))
        (.then (fn [result]
                 (when (= input (get-in @state [:agent-edit :input]))
                   (agent/require! (= (agent/revision document selection)
                                      (agent/revision (editor/document @state) (:selection @state)))
                                   "The drawing or selection changed during preview. Refresh the snapshot and revise the plan.")
                   (swap! state update :agent-edit #(-> % (dissoc :busy) (assoc :result result))))))
        (.catch (fn [error]
                  (when (= input (get-in @state [:agent-edit :input]))
                    (swap! state update :agent-edit #(-> % (dissoc :busy :result) (assoc :error (.-message error))))))))))

(defn apply! [state]
  (try
    (let [{:keys [input result]} (:agent-edit @state) plan (agent/parse input)]
      (agent/require! (some? result) "Preview the commands first")
      (swap! state #(let [changed? (not= (editor/document %) (:document result))]
                     (-> % (agent/apply-result (:base plan) result) capture
                         (assoc :message (if changed? (str "Applied " (count (:commands plan)) " commands · one undo step")
                                             "Selection updated"))))))
    (catch :default error (swap! state assoc-in [:agent-edit :error] (.-message error)))))

(defn panel [state focus!]
  (let [{:keys [snapshot input error busy result]} (:agent-edit @state)
        document (:document result)
        [l t r b] (when document (drawing/bounds document))]
    [:aside.command-panel {:role "dialog" :aria-label "Drawing commands"
                           :on-key-down #(when (= "Escape" (.-key %)) (.stopPropagation %) (swap! state dissoc :agent-edit) (focus!))}
     [:div.command-heading [:strong "Drawing commands"]
      [:button {:on-click #(do (swap! state dissoc :agent-edit) (focus!)) :aria-label "Close drawing commands"} "Close"]]
     [:p "Read the current drawing, preview a command plan, then apply it as one undoable edit."]
     [:label [:span "Drawing snapshot"]
      [:textarea {:aria-label "Drawing snapshot" :value snapshot :read-only true :rows 5}]]
     [:button {:on-click #(swap! state capture)} "Refresh snapshot"]
     [:label [:span "Command plan"]
      [:textarea {:aria-label "Command plan" :value input :rows 10 :spell-check false
                  :on-change #(let [value (.-value (.-target %))]
                                (swap! state update :agent-edit (fn [panel] (-> panel (dissoc :result :error :busy) (assoc :input value)))))}]]
     (when error [:p.atom-error {:role "alert"} error])
     (when result
       [:div.command-preview
        [:svg {:role "img" :aria-label "Command preview" :viewBox (str (- l 6) " " (- t 6) " " (+ 12 (- r l)) " " (+ 12 (- b t)))}
         (drawing/structure document)]
        [:p (str (count (:nodes document)) " atoms · " (count (:bonds document)) " bonds · " (count (:objects document)) " objects")]])
     [:div.atom-actions
      [:button {:on-click #(preview! state) :disabled (boolean busy)} (if busy "Preparing…" "Preview commands")]
      [:button {:on-click #(apply! state) :disabled (or (nil? result) (boolean busy))} "Apply commands"]]]))
