(ns molsketch-cljs.symbols
  (:require [molsketch-cljs.util :as v]))

(def charge-signs
  {:plus 1 :circle-plus 1 :minus -1 :circle-minus -1})

(def circled-charges #{:circle-plus :circle-minus})
(def circled-charge-scale 1.35)

(defn unit-charge-symbol [charge circled?]
  (case charge
    1 (if circled? :circle-plus :plus)
    -1 (if circled? :circle-minus :minus)
    nil))

(def radical-glyph {1 ":" 2 "•" 3 "••"})
(def radical-literal {":" 1 "•" 2 "·" 2 "••" 3})

(defn unpaired-count [node] (get {2 1 3 2} (:radical node) 0))

(defn visible? [node {:keys [symbol]}]
  (case symbol
    :lone-pair true
    :electron (pos? (unpaired-count node))
    (when-let [charge (charge-signs symbol)] (= charge (:charge node)))))

(defn marks [node]
  (filter (partial visible? node) (:chemical-symbols node)))

(defn electron? [node]
  (some #(= :electron (:symbol %)) (marks node)))

(defn with-electron [node]
  (cond-> node (not (electron? node)) (update :chemical-symbols (fnil conj []) {:symbol :electron})))

(defn with-radical-electrons [node]
  (let [marks (:chemical-symbols node)
        electron? #(= :electron (:symbol %))
        existing (filter electron? marks)
        slots (unpaired-count node)]
    (if (= slots (count existing)) node
      (assoc node :chemical-symbols
             (into (filterv (complement electron?) marks)
                   (take slots (concat existing (repeat {:symbol :electron}))))))))

(def ^:private electron-characters #{"•" "·"})

(defn electron-glyph? [code]
  (electron-characters (js/String.fromCodePoint code)))

(defn- without-inline-mark [{:keys [label-runs label] :as node} characters]
  (let [strip #(apply str (remove characters %))
        runs (into [] (keep (fn [{:keys [text] :as run}]
                              (let [value (strip text)]
                                (when (or (seq value) (= text value)) (assoc run :text value))))) label-runs)]
    (cond-> node
      label (assoc :label (strip label))
      (and (seq label-runs) (not= label-runs runs)) (-> (assoc :label-runs runs) (dissoc :label-box)))))

(defn without-inline-electron [node]
  (without-inline-mark node electron-characters))

(defn without-inline-triplet [node]
  (without-inline-mark node (conj electron-characters ":")))

(defn pair-by-id [node id]
  (when id (some #(when (and (= :lone-pair (:symbol %)) (= id (:pair-id %))) %)
                 (:chemical-symbols node))))

(defn- identify-marks [node symbol id-key]
  (let [marks (:chemical-symbols node)
        unnumbered? #(and (= symbol (:symbol %)) (nil? (id-key %)))]
    (if-not (some unnumbered? marks) node
      (let [serial (volatile! (reduce max 0 (keep id-key marks)))]
        (assoc node :chemical-symbols
               (mapv #(cond-> % (unnumbered? %) (assoc id-key (vswap! serial inc))) marks))))))

(defn identify-lone-pairs [node] (identify-marks node :lone-pair :pair-id))
(defn identify-electrons [node] (identify-marks node :electron :electron-id))

(defn electron-by-id [node id]
  (when id (some #(when (and (= :electron (:symbol %)) (= id (:electron-id %))) %) (marks node))))

(defn electron-radius [style] (* 0.75 (:line-width style)))

(defn lone-pair-separation [{:keys [separation span]}]
  ;; Older Molsketch drawings store a horizontal pair sized from its symbol span.
  (or separation [(* 0.55 (first span)) 0]))

(defn lone-pair-radius [separation]
  (/ (v/len separation) 4.5))

(defn dot-centres [{:keys [pos] :as mark}]
  (let [half (v/scale (lone-pair-separation mark) 0.5)]
    [(v/displacement half pos) (v/translate pos half)]))

(defn bounds [{:keys [pos span symbol] :as mark}]
  (if (= :lone-pair symbol)
    (let [[l t r b] (v/segment-box (dot-centres mark) (lone-pair-radius (lone-pair-separation mark)))]
      [[l t] [r b]])
    (let [[x y] (v/scale span 0.5)]
      [(v/translate pos [(- x) (- y)]) (v/translate pos [x y])])))

(defn artwork [{:keys [pos span symbol] :as mark} {:keys [line-width color] :as style}]
  (let [[x y] pos
        [rx ry] (v/scale span 0.5)
        circled? (circled-charges symbol)
        width (if circled? (* 0.49 rx) rx)
        height (if circled? (* 0.49 ry) ry)
        dots (case symbol :lone-pair (dot-centres mark) :electron [pos] nil)
        radius (if (= :lone-pair symbol) (lone-pair-radius (lone-pair-separation mark)) (electron-radius style))]
    [:g {:data-chemical-symbol (name symbol)}
     (if dots
       (for [[index [cx cy]] (map-indexed vector dots)]
         ^{:key index} [:circle {:cx cx :cy cy :r radius :fill color}])
       [:g {:stroke color :stroke-width (* line-width 0.79) :fill "none"}
        (when circled? [:ellipse {:cx x :cy y :rx rx :ry ry}])
        [:path {:d (str "M" (- x width) " " y "h" (* 2 width))}]
        (when (= 1 (charge-signs symbol))
          [:path {:d (str "M" x " " (- y height) "v" (* 2 height))}])])]))
