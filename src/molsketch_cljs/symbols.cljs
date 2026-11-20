(ns molsketch-cljs.symbols
  (:require [molsketch-cljs.util :as v]))

(def charge-signs
  {:plus 1 :circle-plus 1 :minus -1 :circle-minus -1})

(defn visible? [node {:keys [symbol]}]
  (case symbol
    :lone-pair true
    :electron (= 2 (:radical node))
    (when-let [charge (charge-signs symbol)] (= charge (:charge node)))))

(defn marks [node]
  (filter (partial visible? node) (:chemical-symbols node)))

(defn electron? [node]
  (some #(= :electron (:symbol %)) (marks node)))

(defn with-electron [node]
  (cond-> node (not (electron? node)) (update :chemical-symbols (fnil conj []) {:symbol :electron})))

(defn bounds [{:keys [pos span]}]
  (let [[x y] (v/scale span 0.5)]
    [(v/translate pos [(- x) (- y)]) (v/translate pos [x y])]))

(defn artwork [{:keys [pos span symbol]} {:keys [line-width color]}]
  (let [[x y] pos
        [rx ry] (v/scale span 0.5)
        circled? (#{:circle-plus :circle-minus} symbol)
        width (if circled? (* 0.49 rx) rx)
        height (if circled? (* 0.49 ry) ry)
        dots (case symbol :lone-pair [(- (* rx 0.55)) (* rx 0.55)] :electron [0] nil)]
    [:g {:data-chemical-symbol (name symbol)}
     (if dots
       (for [offset dots]
         ^{:key offset} [:circle {:cx (+ x offset) :cy y :r (* line-width 0.75) :fill color}])
       [:g {:stroke color :stroke-width (* line-width 0.79) :fill "none"}
        (when circled? [:ellipse {:cx x :cy y :rx rx :ry ry}])
        [:path {:d (str "M" (- x width) " " y "h" (* 2 width))}]
        (when (= 1 (charge-signs symbol))
          [:path {:d (str "M" x " " (- y height) "v" (* 2 height))}])])]))
