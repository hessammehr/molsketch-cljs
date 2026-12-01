(ns molsketch-cljs.math-editor
  (:require [molsketch-cljs.events :as events]
            [clojure.string :as str]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.math-formula :as formula]))

(defn- finish! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/request-math-apply editor/cancel))
  (when-not (:math-edit @app-state) (events/focus-canvas! @svg-element)))

(defn- preview! [{:keys [app-state svg-element]} save! token artwork error]
  (let [state @app-state
        {:keys [pending finish-after-preview base]} (:math-edit state)
        finishing? (and (identical? token pending) finish-after-preview)
        focus? (and finishing?
                    (some-> @svg-element (.closest ".molsketch-editor") (.contains (.-activeElement js/document))))
        save? (and finishing? (= :save finish-after-preview) artwork (= base (get-in state [:history :present])))
        next (swap! app-state editor/finish-math-preview token artwork error)]
    (when-not (:math-edit next)
      (when focus? (events/focus-canvas! @svg-element))
      (when (and save? @svg-element) (save!)))))

(defn- change! [{:keys [app-state] :as session} save! field value]
  (let [token (js-obj)
        {{:keys [tex size]} :math-edit} (swap! app-state editor/change-math field value token)]
    (if (str/blank? tex)
      (swap! app-state editor/finish-math-preview token nil nil)
      (-> (formula/typeset tex (js/Number size))
          (.then #(preview! session save! token % nil)
                 #(preview! session save! token nil (ex-message %)))))))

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
             {:keys [entry controls drawer-up?]} save!]
  (let [action (if previous "Apply" "Place")
        style (select-keys entry [:left :top :width :height :line-height :font-size :font-family :padding-top])]
    [:form.inline-text-editor.math-formula-editor
     {:role "dialog" :aria-label (if previous "Edit math formula" "Place math formula")
      :on-submit #(do (.preventDefault %) (finish! session true))
      :on-key-down #(handle-key! session %)}
     [:textarea.inline-entry.caption-input.formula-source
      {:aria-label "LaTeX" :value tex :auto-focus true :spell-check false :wrap "soft"
       :placeholder "LaTeX" :style style
       :on-change #(change! session save! :tex (.. % -target -value))}]
     [:div.inline-text-tools.caption-tools {:style controls :data-drawer-up (when drawer-up? true)}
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
                   :value size :on-change #(change! session save! :size (.. % -target -value))}]]])
      (when error [:p.atom-error {:role "alert"} error])]]))
