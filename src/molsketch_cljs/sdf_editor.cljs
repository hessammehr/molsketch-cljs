(ns molsketch-cljs.sdf-editor
  (:require [molsketch-cljs.events :as events]
            [molsketch-cljs.editor :as editor]))

(defn panel [{:keys [app-state svg-element]} {:keys [title fields components error]}]
  (let [change! (fn [path value]
                  (swap! app-state update :sdf-edit #(assoc-in (dissoc % :error) path value)))
        finish! (fn [apply?]
                  (swap! app-state editor/finish-sdf-edit apply?)
                  (when-not (:sdf-edit @app-state) (events/focus-canvas! @svg-element)))]
    [:form.atom-editor.sdf-editor {:role "dialog" :aria-label "SDF data"
                                   :on-submit (fn [event] (.preventDefault event) (finish! true))
                                   :on-key-down (fn [event]
                                                  (.stopPropagation event)
                                                  (when (= "Escape" (.-key event))
                                                    (.preventDefault event)
                                                    (finish! false)))}
     [:div.atom-editor-heading [:strong "SDF data"]]
     (when (> components 1) [:p.molecular-scope (str components " connected components in this record")])
     [:label [:span "Record title"]
      [:input {:type "text" :value title :placeholder "molsketch" :auto-focus true
               :on-change #(change! [:title] (.. % -target -value))}]]
     (for [[index [key value]] (map-indexed vector fields)]
       ^{:key index}
       [:div.sdf-field
        [:input {:type "text" :aria-label (str "Field " (inc index) " name") :placeholder "Field name"
                 :auto-focus (empty? key) :value key :on-change #(change! [:fields index 0] (.. % -target -value))}]
        [:button {:type "button" :aria-label (str "Remove field " (inc index)) :title "Remove field"
                  :on-click #(change! [:fields] (into (subvec fields 0 index) (subvec fields (inc index))))} "×"]
        [:textarea {:rows 2 :aria-label (str "Field " (inc index) " value") :placeholder "Value"
                    :value value :on-change #(change! [:fields index 1] (.. % -target -value))}]])
     [:button.sdf-add-field {:type "button" :on-click #(change! [:fields] (conj fields ["" ""]))} "Add field"]
     (when error [:p.atom-error {:role "alert"} error])
     [:div.atom-actions
      [:button {:type "button" :on-click #(finish! false)} "Cancel"]
      [:button {:type "submit"} "Apply"]]]))
