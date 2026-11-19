(ns molsketch-cljs.template-panel
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.events :as events]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.templates :as templates]))

(defn restored-library [storage-key]
  (try
    (let [stored (reader/read-string (or (when storage-key (.getItem js/localStorage storage-key)) "{}"))]
      (into (sorted-map) (keep (fn [[name data]]
                                (try (when (and (string? name) (string? data)) [name (native/read data)])
                                     (catch :default _ nil)))) stored))
    (catch :default _ (sorted-map))))

(defn persist! [{:keys [app-state library template-storage-key]} drawings message]
  (try
    (when template-storage-key
      (.setItem js/localStorage template-storage-key (pr-str (update-vals drawings native/write))))
    (reset! library drawings)
    (swap! app-state assoc :template-name "" :template-message message)
    (catch :default _ (swap! app-state assoc :template-message "Could not save the template library in this browser."))))

(defn open! [state]
  (swap! state #(-> % editor/cancel (assoc :template-panel true :template-name "" :template-message nil))))

(defn close! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :template-panel)
  (some-> @svg-element .focus))

(defn select-template! [{:keys [app-state svg-element]} template]
  (swap! app-state #(-> % (dissoc :template-panel) (editor/arm-template template)))
  (some-> @svg-element .focus))

(defn save-selection! [{:keys [app-state library] :as session}]
  (let [{:keys [selection template-name] :as snapshot} @app-state
        name (str/trim template-name)]
    (cond
      (or (str/blank? name) (empty? selection)) nil
      (contains? @library name) (swap! app-state assoc :template-message "A saved template already has that name.")
      :else (let [fragment (m/selected-document (editor/document snapshot) selection)]
              (persist! session (assoc @library name fragment) (str "Saved " name))))))

(defn thumbnail [fragment]
  (let [{:keys [left top width height]} (drawing/export-frame fragment)]
    [:svg {:viewBox (str left " " top " " width " " height) :aria-hidden true}
     (drawing/structure fragment)]))

(defn clicked-site [fragment event]
  (when-let [svg (.closest (.-target event) "svg")]
    (let [point (events/svg-point svg event)
          [kind id] (editor/hit fragment point (/ 7 (.-a (.getScreenCTM svg))))]
      (case kind :nodes {:anchor id} :bonds {:edge id} {}))))

(defn card [{:keys [library] :as session} {:keys [name fragment] :as template} saved?]
  [:div.template-card
   [:button.template-shape {:type "button" :on-click #(select-template! session (merge template (clicked-site fragment %)))}
    (thumbnail fragment) [:span name]]
   (when saved?
     [:button.template-remove {:type "button" :aria-label (str "Remove " name)
                               :on-click #(persist! session (dissoc @library name) (str "Removed " name))}
      "Remove"])])

(defn panel [{:keys [app-state library] :as session}]
  (let [{:keys [selection template-name template-message] :as snapshot} @app-state
        style (:style (editor/document snapshot))]
    [:div.dialog-shade
     [:section.template-dialog {:role "dialog" :aria-modal true :aria-label "Drawing templates"
                                :on-key-down (fn [event]
                                               (.stopPropagation event)
                                               (when (= "Escape" (.-key event))
                                                 (.preventDefault event)
                                                 (close! session)))}
      [:div.template-heading [:strong "Templates"]
       [:button {:type "button" :aria-label "Close templates" :auto-focus true
                 :on-click #(close! session)} "Close"]]
      [:p "Click a template atom or bond to choose where it joins."]
      [:div.template-grid
       (for [{:keys [id] :as definition} templates/catalog]
         ^{:key id} [card session (templates/catalog-entry definition style) false])]
      (when (seq @library)
        [:<> [:div.template-section-label "Saved"]
         [:div.template-grid
          (for [[name fragment] @library]
            ^{:key name} [card session {:name name :fragment fragment} true])]])
      [:form.template-save {:on-submit #(do (.preventDefault %) (save-selection! session))}
       [:input {:aria-label "Template name" :placeholder "Name for selected artwork"
                :value template-name :disabled (empty? selection) :max-length 80
                :on-change #(swap! app-state assoc :template-name (.-value (.-target %)))}]
       [:button {:type "submit" :disabled (or (empty? selection) (str/blank? template-name))}
        "Save selection"]]
      (when template-message [:div.template-message {:role "status"} template-message])]]))
