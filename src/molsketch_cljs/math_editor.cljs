(ns molsketch-cljs.math-editor
  (:require [clojure.string :as str]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.math-formula :as formula]))

(defn- finish! [{:keys [app-state svg-element]} apply?]
  (swap! app-state (if apply? editor/apply-math editor/cancel))
  (when-not (:math-edit @app-state) (some-> @svg-element .focus)))

(defn- change! [app-state field value]
  (let [token (js-obj)
        {{:keys [tex size]} :math-edit} (swap! app-state editor/change-math field value token)]
    (if (str/blank? tex)
      (swap! app-state editor/finish-math-preview token nil nil)
      (-> (formula/typeset tex (js/Number size))
          (.then #(swap! app-state editor/finish-math-preview token % nil)
                 #(swap! app-state editor/finish-math-preview token nil (ex-message %)))))))

(defn- position [{:keys [view size]} [x y]]
  (let [[width height] size
        screen-x (* (:zoom view) (- x (:x view)))
        screen-y (* (:zoom view) (- y (:y view)))
        below? (< screen-y (- height 145))]
    {:left (max 6 (min (- screen-x 108) (- width 286)))
     (if below? :top :bottom)
     (max 6 (+ 36 (if below? screen-y (- height screen-y))))}))

(defn panel [{:keys [app-state] :as session} {:keys [previous center tex size pending error]}]
  [:form.inline-text-editor
   {:role "dialog" :aria-label (if previous "Edit math formula" "Place math formula")
    :on-submit #(do (.preventDefault %) (finish! session true))
    :on-key-down (fn [event]
                   (let [key (.-key event)]
                     (when (or (= "Escape" key) (and (= "Enter" key) (not (.-shiftKey event))
                                                     (= "TEXTAREA" (.-tagName (.-target event)))))
                       (.preventDefault event)
                       (.stopPropagation event)
                       (finish! session (= "Enter" key)))))}
   [:div.inline-text-tools.math-editor {:style (position @app-state center)}
    [:textarea {:aria-label "LaTeX" :value tex :rows 2 :auto-focus true :spell-check false
                :placeholder "\\Delta G = -RT \\ln K"
                :on-change #(change! app-state :tex (.. % -target -value))}]
    [:div.math-editor-actions
     [:label {:title "Formula font size in points"}
      [:input {:type "number" :aria-label "Formula size in points" :step "any" :min 0.1
               :value size :on-change #(change! app-state :size (.. % -target -value))}]
      " pt"]
     [:button {:type "button" :on-click #(finish! session false)} "Cancel"]
     [:button {:type "submit" :disabled (boolean (or pending error (str/blank? tex)))}
      (if pending "Typesetting…" "Apply")]]
    (when error [:div.math-editor-error {:role "alert"} error])]])
