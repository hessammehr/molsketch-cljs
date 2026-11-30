(ns molsketch-cljs.template-panel
  (:require [molsketch-cljs.events :as events]
            ["react-dom" :refer [flushSync]]
            [cljs.reader :as reader]
            [clojure.string :as str]
            [reagent.core :as r]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.tool-icons :as icons]
            [molsketch-cljs.util :as v]))

(defn restored-library [storage-key]
  (try
    (let [stored (reader/read-string (or (when storage-key (.getItem js/localStorage storage-key)) "{}"))]
      (into (sorted-map) (keep (fn [[name data]]
                                (try (when (and (string? name) (string? data)) [name (native/read data)])
                                     (catch :default _ nil)))) stored))
    (catch :default _ (sorted-map))))

(defn persist! [{:keys [app-state library template-storage-key]} drawings message & [query]]
  (try
    (when template-storage-key
      (.setItem js/localStorage template-storage-key (pr-str (update-vals drawings native/write))))
    (reset! library drawings)
    (swap! app-state (fn [{:keys [template-preset] :as state}]
                       (cond-> (assoc state :template-message message)
                         query (assoc :template-query query :template-name "")
                         (and (:saved-template? template-preset) (not (contains? drawings (:name template-preset))))
                         editor/forget-library-template)))
    true
    (catch :default _
      (swap! app-state assoc :template-message "Could not save the template library in this browser.")
      false)))

(defn open! [state]
  (swap! state #(-> % editor/cancel (assoc :template-panel true :template-query "" :template-name "" :template-message nil))))

(defn close! [{:keys [app-state svg-element]}]
  (swap! app-state dissoc :template-panel)
  (events/focus-canvas! @svg-element))

(defn select-template! [{:keys [app-state svg-element]} template]
  (swap! app-state #(-> % (dissoc :template-panel) (editor/arm-library-template template)))
  (events/focus-canvas! @svg-element))

(defn- scroll-results-to-start! [dialog]
  (when-let [results (.querySelector dialog ".template-library-results")]
    (set! (.-scrollTop results) 0)))

(defn save-selection! [{:keys [app-state library] :as session} ^js event]
  (.preventDefault event)
  (let [form (.-currentTarget event)
        field (.namedItem (.-elements form) "template-name")
        name (str/trim (.-value field))
        {:keys [selection] :as snapshot} @app-state]
    (cond
      (or (str/blank? name) (empty? selection)) nil
      (contains? @library name) (swap! app-state assoc :template-message "A saved template already has that name.")
      :else (let [fragment (m/copy-document (editor/document snapshot) selection)]
              (when (persist! session (assoc @library name fragment) (str "Saved " name) name)
                (.reset form)
                (let [dialog (.closest form ".template-library-dialog")
                      search (.querySelector dialog ".template-search")]
                  (set! (.-value search) name)
                  (scroll-results-to-start! dialog)))))))

(defn thumbnail [fragment & [attrs targets]]
  (let [{:keys [left top width height]} (drawing/export-frame fragment)]
    [:svg (merge {:viewBox (str left " " top " " width " " height) :aria-hidden true} attrs)
     [drawing/structure fragment nil nil {:thumbnail? true}] targets]))

(defn- bond-site-mark [from to radius]
  (let [axis (v/displacement from to)
        [x y] (v/translate from (v/scale axis 0.5))
        length (v/len axis)
        half-length (* length 0.22)
        half-width (min (* length 0.12) (/ radius 2))]
    [:<>
     (drawing/line from to {:class "join-site-segment" :stroke-width radius
                            :stroke-linecap "round" :pointer-events "stroke"})
     [:rect.join-site-mark {:x (- x half-length) :y (- y half-width)
                            :width (* 2 half-length) :height (* 2 half-width) :rx half-width
                            :transform (str "rotate(" (v/angle axis) " " x " " y ")")}]]))

(defn- atom-site-mark [fragment id [x y] radius]
  (let [{[[left top] [right bottom]] :box :keys [runs]} (drawing/label-layout fragment id)]
    [:<>
     (when (and (seq runs) (< left right) (< top bottom))
       [:rect.join-site-hit {:x left :y top :width (- right left) :height (- bottom top)}])
     [:circle.join-site-hit {:cx x :cy y :r radius}]
     [:circle.join-site-mark {:cx x :cy y :r (* 0.75 radius)}]]))

(defn join-sites [{:keys [fragment anchor edge]} choose!]
  (let [ids (sort (keys (:nodes fragment)))
        index (zipmap ids (iterate inc 1))
        radius (* 0.23 (:bond-length (drawing/style fragment {})))
        site (fn [[kind id :as item] label shape]
               (with-meta
                 [:g.join-site {:role "button" :tab-index 0 :aria-label label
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
             (bond-site-mark (get-in fragment [:nodes a :pos]) (get-in fragment [:nodes b :pos]) radius)))
     (for [id ids :when (templates/attachment-site? fragment id)
           :let [{:keys [pos elem]} (get-in fragment [:nodes id])]]
       (site [:nodes id] (str (name (or elem :C)) " atom " (index id))
             (atom-site-mark fragment id pos radius))))))

(def ^:private site-directions
  {"ArrowLeft" [-1 0] "ArrowRight" [1 0] "ArrowUp" [0 -1] "ArrowDown" [0 1]})

(defn- site-centre [button]
  (let [box (.getBoundingClientRect (.querySelector button ".join-site-mark"))]
    [(+ (.-x box) (/ (.-width box) 2)) (+ (.-y box) (/ (.-height box) 2))]))

(defn- next-join-site [dialog target direction]
  (let [sites (array-seq (.querySelectorAll dialog ".join-site"))]
    (if (.matches target ".join-site")
      (let [origin (site-centre target)
            perpendicular [(- (second direction)) (first direction)]]
        (->> sites
             (keep (fn [site]
                     (let [delta (v/displacement origin (site-centre site))
                           across (v/inner-product delta perpendicular)]
                       (when (> (v/inner-product delta direction) 1)
                         [(+ (v/len-squared delta) (* 2 across across)) site]))))
             (sort-by first) first second))
      (or (.querySelector dialog ".join-site[aria-pressed=true]") (first sites)))))

(defn- join-site-keys! [event close!]
  (.stopPropagation event)
  (let [dialog (.-currentTarget event) target (.-target event) key (.-key event)]
    (cond
      (= "Escape" key) (do (.preventDefault event) (close!))
      (= "Tab" key)
      (let [[cancel automatic] (array-seq (.querySelectorAll dialog "button"))
            backward? (.-shiftKey event)]
        (when (identical? target (if backward? cancel automatic))
          (.preventDefault event)
          (.focus (if backward? automatic cancel))))
      (not (or (.-altKey event) (.-ctrlKey event) (.-metaKey event)))
      (when-let [direction (site-directions key)]
        (.preventDefault event)
        (when-let [site (next-join-site dialog target direction)]
          (.focus site #js {:preventScroll true}))))))

(defn join-site-picker [{:keys [app-state svg-element]} {:keys [fragment import-source] :as template}]
  (let [finish! (fn [f & args]
                  (apply swap! app-state f args)
                  (events/focus-canvas! @svg-element))
        close! #(finish! update :template dissoc :site-picker?)
        choose! #(finish! editor/choose-template-site %)]
    [:div.dialog-shade
     [:section.template-dialog.join-site-dialog
      {:role "dialog" :aria-modal true :aria-label (if import-source "Imported join site" "Template join site")
       :on-key-down #(join-site-keys! % close!)}
      [:div.template-heading [:strong "Join site"]
       [:button {:type "button" :auto-focus true :on-click close!} "Cancel"]]
      [:p "Atom to attach · Bond to fuse"]
      [thumbnail fragment {:aria-hidden nil :role "group" :aria-label (if import-source "Imported molecule" "Template artwork")}
       (join-sites template choose!)]
      [:div.join-site-actions
       [:button {:type "button" :on-click #(choose! nil)} "Automatic site"]
       [:span.join-site-keys {:title "Arrow keys move between sites. Enter chooses."} "Arrow keys · Enter"]]]]))

(defn card [{:keys [library] :as session} {:keys [name fragment saved-template?] :as template}]
  [:div.template-card {:class (when saved-template? "saved-template-card")}
   [:button.template-shape {:type "button" :title name :on-click #(select-template! session template)}
    (thumbnail fragment) [:span name]]
   (when saved-template?
     [:button.template-remove {:type "button" :aria-label (str "Remove " name) :title (str "Remove " name)
                               :on-click #(persist! session (dissoc @library name) (str "Removed " name))}
      (icons/icon :trash)])])

(defn- search-key [text]
  (-> (.normalize text "NFKC")
      str/lower-case
      (str/replace "α" "alpha")
      (str/replace "β" "beta")
      (str/replace #"[\s‐‑‒–—―−-]+" " ")
      str/trim))

(defn- match-rank [query terms titles]
  (let [keys (mapv search-key titles)]
    (cond
      (some #{query} keys) 0
      (some #(str/starts-with? % query) keys) 1
      (let [haystack (str/join " " keys)]
        (every? #(str/includes? haystack %) terms)) 2)))

(defn- matches [source library]
  (let [query (search-key source)
        terms (str/split query #" ")
        candidates (concat (map (fn [[name fragment]] {:name name :fragment fragment}) library)
                           (map (fn [{:keys [name] :as definition}] {:name name :definition definition})
                                templates/catalog))]
    (->> candidates
         (keep (fn [{:keys [definition] title :name :as candidate}]
                 (let [titles (cond-> [title] definition (conj (name (:id definition))))]
                   (when-some [rank (match-rank query terms titles)]
                     (assoc candidate :rank rank)))))
         (sort-by :rank))))

(defn- template-result [{:keys [definition name fragment]} style]
  (if definition
    (assoc (templates/catalog-entry definition style) :catalog-id (:id definition))
    {:name name :fragment fragment :saved-template? true}))

(defn- result-grid [session results style attrs]
  (into [:div.template-grid attrs]
        (map (fn [{:keys [definition name] :as result}]
               (with-meta [card session (template-result result style)]
                          {:key (or (:id definition) name)})))
        results))

(defn- filter-templates! [app-state ^js input]
  (let [value (.-value input)]
    (when (not= value (:template-query @app-state))
      ;; Commit the new cards before a pointer press or a navigation key can use the old grid.
      (flushSync (fn [] (swap! app-state assoc :template-query value) (r/flush)))
      (scroll-results-to-start! (.closest input ".template-library-dialog")))))

(defn- focus-result! [button]
  (.focus button #js {:preventScroll true})
  (.scrollIntoView button #js {:block "nearest"}))

(defn- search-keys! [{:keys [app-state library] :as session} ^js event]
  (when-not (.-isComposing (.-nativeEvent event))
    (let [input (.-target event)
          value (.-value input)]
      (case (.-key event)
        "ArrowDown" (do
                      (filter-templates! app-state input)
                      (when-let [button (.querySelector (.closest input ".template-dialog") ".template-shape")]
                        (.preventDefault event)
                        (focus-result! button)))
        "Enter" (let [[best next] (matches value @library)]
                  (when (and best (or (nil? next) (and (zero? (:rank best)) (pos? (:rank next)))))
                    (.preventDefault event)
                    (.stopPropagation event)
                    (select-template! session (template-result best (:style (editor/document @app-state))))))
        nil))))

(defn- template-row-neighbour [dialog buttons target step]
  (let [rows (mapv vec (partition-by #(.-top (.getBoundingClientRect %)) buttons))
        [row column] (first (for [[row buttons] (map-indexed vector rows)
                                  [column button] (map-indexed vector buttons)
                                  :when (identical? button target)] [row column]))]
    (if (and (zero? row) (neg? step))
      (.querySelector dialog ".template-search")
      (when-let [next-row (get rows (+ row step))]
        (get next-row (min column (dec (count next-row))))))))

(defn- navigate-templates! [event]
  (let [target (.-target event)
        key (.-key event)]
    (when (and (.matches target ".template-shape")
               (#{"ArrowUp" "ArrowDown" "ArrowLeft" "ArrowRight" "Home" "End"} key))
      (let [dialog (.-currentTarget event)
            buttons (vec (array-seq (.querySelectorAll dialog ".template-shape")))
            index (first (keep-indexed #(when (identical? %2 target) %1) buttons))
            next (case key
                   "ArrowUp" (template-row-neighbour dialog buttons target -1)
                   "ArrowDown" (template-row-neighbour dialog buttons target 1)
                   "ArrowLeft" (get buttons (dec index))
                   "ArrowRight" (get buttons (inc index))
                   "Home" (first buttons)
                   "End" (peek buttons))]
        (.preventDefault event)
        (when next
          (if (.matches next ".template-search")
            (.focus next #js {:preventScroll true})
            (focus-result! next)))))))

(defn panel [{:keys [app-state library] :as session}]
  (let [{:keys [selection template-name template-message template-query] :as snapshot} @app-state
        style (:style (editor/document snapshot))
        results (matches template-query @library)
        searching? (not (str/blank? (search-key template-query)))
        {:keys [built-ins saved]} (when-not searching?
                                  (group-by #(if (:definition %) :built-ins :saved) results))]
    [:div.dialog-shade
     [:section.template-dialog.template-library-dialog
      {:role "dialog" :aria-modal true :aria-label "Drawing templates"
       :on-key-down (fn [^js event]
                      (.stopPropagation event)
                      (when-not (.-isComposing (.-nativeEvent event))
                        (if (= "Escape" (.-key event))
                          (do (.preventDefault event) (close! session))
                          (navigate-templates! event))))}
      [:div.template-library-tools
       [:input.template-search {:type "search" :aria-label "Search templates" :placeholder "Search templates"
                                :title "Enter chooses an exact or only match · Down arrow browses" :auto-focus true
                                :on-change #(filter-templates! app-state (.-target %))
                                :on-key-down #(search-keys! session %)}]
       [:button {:type "button" :aria-label "Close templates" :title "Close templates · Esc"
                 :on-click #(close! session)} (icons/icon :cancel)]]
      [:div.template-library-results
       (cond
         (empty? results) [:p {:role "status"} "No matching templates"]
         searching? [result-grid session results style {:role "group" :aria-label "Template search results"}]
         :else [:<>
                (when (seq saved)
                  [:<> [:div.template-section-label "Saved"]
                   [result-grid session saved style {:class "saved-template-grid" :role "group" :aria-label "Saved templates"}]])
                [result-grid session built-ins style {}]])]
      (when (seq selection)
       [:form.template-save {:on-submit #(save-selection! session %)}
        [:input {:aria-label "Template name" :placeholder "Template name" :name "template-name"
                 :max-length 80
                 :on-change #(swap! app-state assoc :template-name (.-value (.-target %)))}]
        [:button {:type "submit" :disabled (str/blank? template-name)} "Save selection"]])
      (when template-message [:div.template-message {:role "status"} template-message])]]))
