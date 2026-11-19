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

(defn thumbnail [fragment & [attrs targets]]
  (let [{:keys [left top width height]} (drawing/export-frame fragment)]
    [:svg (merge {:viewBox (str left " " top " " width " " height) :aria-hidden true} attrs)
     [drawing/structure fragment] targets]))

(defn import-sites [{:keys [fragment anchor edge]} choose!]
  (let [ids (sort (keys (:nodes fragment)))
        index (zipmap ids (iterate inc 1))
        radius (* 0.23 (:bond-length (drawing/style fragment {})))
        site (fn [[kind id :as item] label shape]
               (with-meta
                 [:g.import-site {:role "button" :tab-index 0 :aria-label label
                                  :aria-pressed (if (= kind :nodes) (= id anchor) (= id edge))
                                  :on-click #(choose! item)
                                  :on-key-down (fn [event]
                                                 (when (#{"Enter" " "} (.-key event))
                                                   (.preventDefault event)
                                                   (.stopPropagation event)
                                                   (choose! item)))}
                  [:title label] shape]
                 {:key (str (name kind) id)}))]
    (concat
     (for [[id bond] (sort-by key (:bonds fragment))
           :when (templates/fusion-site? fragment id)
           :let [[a b] (m/ends bond)]]
       (site [:bonds id] (str "Ring bond " (index a) "–" (index b))
             (drawing/line (get-in fragment [:nodes a :pos]) (get-in fragment [:nodes b :pos])
                           {:stroke-width radius :stroke-linecap "round"})))
     (for [id ids :when (templates/attachment-site? fragment id true)
           :let [{[x y] :pos :keys [elem]} (get-in fragment [:nodes id])]]
       (site [:nodes id] (str (name (or elem :C)) " atom " (index id))
             [:circle {:cx x :cy y :r radius :stroke-width (/ radius 4)}])))))

(defn import-site-picker [{:keys [app-state svg-element]} {:keys [fragment] :as template}]
  (let [finish! (fn [f & args]
                  (apply swap! app-state f args)
                  (some-> @svg-element .focus))
        close! #(finish! update :template dissoc :site-picker?)
        choose! #(finish! editor/choose-import-site %)]
    [:div.dialog-shade
     [:section.template-dialog.import-site-dialog
      {:role "dialog" :aria-modal true :aria-label "Imported join site"
       :on-key-down (fn [event]
                      (.stopPropagation event)
                      (when (= "Escape" (.-key event))
                        (.preventDefault event)
                        (close!)))}
      [:div.template-heading [:strong "Join site"]
       [:button {:type "button" :auto-focus true :on-click close!} "Cancel"]]
      [:p "Pick an atom to attach, or a ring bond to fuse."]
      [thumbnail fragment {:aria-hidden nil :role "group" :aria-label "Imported molecule"} (import-sites template choose!)]
      [:button {:type "button" :on-click #(choose! nil)} "Automatic site"]]]))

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
