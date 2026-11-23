(ns molsketch-cljs.math-editor
  (:require [clojure.string :as str]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.math-formula :as formula]))

(defn- finish! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/request-math-apply editor/cancel))
  (when-not (:math-edit @app-state) (some-> @svg-element .focus)))

(defn- preview! [{:keys [app-state svg-element]} token artwork error]
  (let [active (.-activeElement js/document)
        focus? (and (= :apply (get-in @app-state [:math-edit :finish-after-preview]))
                    (some-> @svg-element (.closest ".molsketch-editor") (.contains active)))
        next (swap! app-state editor/finish-math-preview token artwork error)]
    (when (and focus? (not (:math-edit next))) (some-> @svg-element .focus))))

(defn- change! [{:keys [app-state] :as session} field value]
  (let [token (js-obj)
        {{:keys [tex size]} :math-edit} (swap! app-state editor/change-math field value token)]
    (if (str/blank? tex)
      (swap! app-state editor/finish-math-preview token nil nil)
      (-> (formula/typeset tex (js/Number size))
          (.then #(preview! session token % nil)
                 #(preview! session token nil (ex-message %)))))))

(defn- handle-key! [session ^js event]
  (when-not (.-isComposing (.-nativeEvent event))
    (let [key (.-key event)
          apply? (and (= "Enter" key)
                      (or (.-metaKey event) (.-ctrlKey event)
                          (and (not (.-shiftKey event)) (= "TEXTAREA" (.-tagName (.-target event))))))]
      (when (or apply? (= "Escape" key))
        (.preventDefault event)
        (.stopPropagation event)
        (finish! session apply?)))))

(defn panel [{:keys [app-state] :as session} {:keys [previous tex size pending error settings? finish-after-preview]}
             {:keys [entry controls]}]
  (let [action (if previous "Apply" "Place")
        style (select-keys entry [:left :top :width :height :line-height :font-size :font-family :padding-top])]
    [:form.inline-text-editor.math-formula-editor
     {:role "dialog" :aria-label (if previous "Edit math formula" "Place math formula")
      :on-submit #(do (.preventDefault %) (finish! session true))
      :on-key-down #(handle-key! session %)}
     [:textarea.inline-entry.caption-input.formula-source
      {:aria-label "LaTeX" :value tex :auto-focus true :spell-check false :wrap "soft"
       :placeholder "LaTeX" :style style
       :on-change #(change! session :tex (.. % -target -value))}]
     [:div.inline-text-tools.caption-tools {:style controls}
      [:div.caption-controls {:role "group" :aria-label "Formula formatting"}
       [:button {:type "button" :aria-label "Formula settings" :aria-expanded (boolean settings?) :title "Formula settings"
                 :on-mouse-down #(.preventDefault %)
                 :on-click #(swap! app-state update-in [:math-edit :settings?] not)} "⋯"]
       [:button {:type "submit" :aria-label action :title (str action " · Enter")
                 :disabled (or (str/blank? tex) (boolean error) (and pending (boolean finish-after-preview)))}
        [:span {:aria-hidden true} (if (and pending finish-after-preview) "…" "✓")]]]
      (when settings?
        [:div.caption-settings
         [:label.caption-size "Size (pt)"
          [:input {:type "number" :aria-label "Formula size in points" :step "any" :min 0.1
                   :value size :on-change #(change! session :size (.. % -target -value))}]]])
      (when error [:p.atom-error {:role "alert"} error])]]))
