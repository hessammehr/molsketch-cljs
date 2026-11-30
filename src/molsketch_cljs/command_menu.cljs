(ns molsketch-cljs.command-menu)

(defn close! [menu]
  (set! (.-open menu) false)
  (some-> (.querySelector menu "summary") .focus))

(defn- commands [menu]
  (vec (array-seq (.querySelectorAll menu "button:is([role=menuitem], [role=menuitemradio]):not(:disabled)"))))

(defn- open! [menu last?]
  (set! (.-open menu) true)
  (some-> ((if last? peek first) (commands menu)) .focus))

(defn- navigate! [menu target key step]
  (let [items (commands menu)
        index (.indexOf (to-array items) target)]
    (when (seq items)
      (let [to (case key "Home" 0 "End" (dec (count items))
                       (if (neg? index)
                         (if (pos? step) 0 (dec (count items)))
                         (mod (+ index step) (count items))))]
        (.focus (items to))))))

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
          (or step (#{"Home" "End"} key))
          (do (.preventDefault event) (navigate! menu (.-target event) key step))))
      (if (and (not disabled?) (or step (and nested? (= key "ArrowRight"))))
        (do (.preventDefault event) (.stopPropagation event) (open! menu (= step -1)))
        (when closed-key! (closed-key! event))))))

(defn menu [{:keys [label description trigger class nested? disabled? closed-key! panel]} & children]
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
   [:summary {:role "button" :aria-label label :title (or description label) :aria-description description
              :aria-haspopup "menu" :aria-expanded false :aria-disabled (when disabled? true)
              :tab-index (when disabled? -1)
              :on-click (fn [event]
                          (.preventDefault event)
                          (when-not disabled?
                            (let [menu (.-parentElement (.-currentTarget event))]
                              (if (.-open menu) (close! menu) (open! menu false)))))}
    trigger]
   (into [:div (assoc panel :role "menu" :aria-label label)] children)])
