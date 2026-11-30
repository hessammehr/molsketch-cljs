(ns molsketch-cljs.command-menu)

(defn close! [menu]
  (set! (.-open menu) false)
  (some-> (.querySelector menu "summary") .focus))

(defn- commands [menu]
  (vec (array-seq (.querySelectorAll menu "button[role=menuitem]:not(:disabled)"))))

(defn- open! [menu last?]
  (set! (.-open menu) true)
  (some-> ((if last? peek first) (commands menu)) .focus))

(def navigation-keys #{"ArrowDown" "ArrowUp" "Home" "End"})

(defn move-focus! [items target key]
  (when (seq items)
    (let [index (.indexOf (to-array items) target)
          last-index (dec (count items))
          step (if (= "ArrowDown" key) 1 -1)
          to (case key
               "Home" 0
               "End" last-index
               (if (neg? index)
                 (if (pos? step) 0 last-index)
                 (mod (+ index step) (count items))))]
      (.focus (items to)))))

(defn- key-down! [nested? disabled? closed-key! ^js event]
  (let [menu (.-currentTarget event)
        key (.-key event)
        step ({"ArrowDown" 1 "ArrowUp" -1} key)]
    (if (.-open menu)
      (do
        (.stopPropagation event)
        (cond
          (or (= key "Escape") (and nested? (= key "ArrowLeft")))
          (do (.preventDefault event) (close! menu))
          (= key "Tab") (close! menu)
          (navigation-keys key)
          (do (.preventDefault event) (move-focus! (commands menu) (.-target event) key))))
      (if (and (not disabled?) (or step (and nested? (= key "ArrowRight"))))
        (do (.preventDefault event) (.stopPropagation event) (open! menu (= step -1)))
        (when closed-key! (closed-key! event))))))

(defn menu [{:keys [label trigger class nested? disabled? closed-key! panel]} & children]
  [:details {:class class
             :on-key-down #(key-down! nested? disabled? closed-key! %)
             :on-toggle (fn [event]
                          (let [menu (.-currentTarget event)]
                            (.setAttribute (.querySelector menu "summary") "aria-expanded" (str (.-open menu)))))
             :on-blur (fn [event]
                        (let [menu (.-currentTarget event)
                              target (.-relatedTarget event)]
                          (when-not (and (instance? js/Node target) (.contains menu target))
                            (set! (.-open menu) false))))}
   [:summary {:role "button" :aria-label label :title label
              :aria-haspopup "menu" :aria-expanded false :aria-disabled (when disabled? true)
              :tab-index (when disabled? -1)
              :on-click (fn [event]
                          (.preventDefault event)
                          (when-not disabled?
                            (let [menu (.-parentElement (.-currentTarget event))]
                              (if (.-open menu) (close! menu) (open! menu false)))))}
    trigger]
   (into [:div (assoc panel :role "menu" :aria-label label)] children)])
