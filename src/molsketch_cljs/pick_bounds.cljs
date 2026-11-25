(ns molsketch-cljs.pick-bounds
  "Conservative, ordered candidate queries for painted geometry."
  (:require [molsketch-cljs.util :as v]))

(defn- extent [entries]
  (reduce (fn [[left top right bottom] [_ _ [l t r b]]]
            [(min left l) (min top t) (max right r) (max bottom b)])
          (nth (first entries) 2) (rest entries)))

(defn- split [entries]
  (when (seq entries)
    (let [[left top right bottom :as box] (extent entries)]
      (if (<= (count entries) 12)
        {:box box :entries entries}
        (let [axis (if (> (- right left) (- bottom top)) 0 1)
              finish (+ axis 2)
              ordered (sort-by (fn [[_ _ bounds]] (+ (nth bounds axis) (nth bounds finish))) entries)
              [first-half second-half] (split-at (quot (count entries) 2) ordered)]
          {:box box :children [(split first-half) (split second-half)]})))))

(defn index [bounds entries]
  (or (split (keep-indexed (fn [order entry]
                            (when-let [box (bounds entry)] [order entry box]))
                          entries))
      {}))

(defonce ^:private atom-indexes (js/WeakMap.))

(defn atom-index [nodes]
  (when nodes
    (or (.get atom-indexes nodes)
        (let [tree (index (fn [[_ {pos :pos}]]
                            (when-let [[x y] pos] [x y x y]))
                          nodes)]
          (.set atom-indexes nodes tree)
          tree))))

(defn overlapping [tree region]
  (letfn [(candidates [{:keys [box children entries]}]
            (when (and box (v/boxes-intersect? region box))
              (if children
                (mapcat candidates children)
                (filter (fn [[_ _ bounds]] (v/boxes-intersect? region bounds)) entries))))]
    ;; Exact hit tests still break equal-distance ties in the original paint order.
    (map second (sort-by first (candidates tree)))))

(defn nearby [tree point radius]
  (overlapping tree (v/segment-box [point point] radius)))
