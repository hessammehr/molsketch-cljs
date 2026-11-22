(ns molsketch-cljs.stroke
  "Dash placement along measured polygonal contours."
  (:require [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

(defn- measure [{:keys [points closed?]}]
  (let [path (if closed? (conj points (first points)) points)
        points (vec (dedupe path))
        distances (vec (reductions + 0 (map #(apply v/distance %) (partition 2 1 points))))]
    {:points points :distances distances :length (peek distances) :closed? closed?}))

(defn- index-at [distances distance]
  ;; Find the first vertex at or beyond the requested position.
  (loop [left 0 right (dec (count distances))]
    (if (= left right) left
      (let [mid (quot (+ left right) 2)]
        (if (< (distances mid) distance) (recur (inc mid) right)
          (recur left mid))))))

(defn- at [{:keys [points distances]} index distance]
  (if (or (= distance (distances index)) (zero? index)) (points index)
    (let [previous (dec index)
          fraction (/ (- distance (distances previous)) (- (distances index) (distances previous)))]
      (curves/interpolate (points previous) (points index) fraction))))

(defn- slice [{:keys [points distances] :as path} [start end]]
  (let [left (index-at distances start)
        right (index-at distances end)
        first-point (at path left start)]
    (if (= start end)
      (let [segment (min (max 1 left) (dec (count points)))
            direction (if (zero? segment) [1 0]
                        (v/normalize (v/displacement (points (dec segment)) (points segment)) 1))]
        {:points [first-point] :direction direction})
      (let [from (if (= start (distances left)) (inc left) left)]
        {:points (conj (into [first-point] (subvec points from right)) (at path right end))}))))

(defn- ranges [length dashes offset]
  (let [period (reduce + dashes)
        count-pattern (count dashes)]
    (when-not (and (js/Number.isFinite period) (pos? period) (js/Number.isFinite offset))
      (throw (ex-info "SVG dashes outside the supported coordinate range" {})))
    (when (> (* count-pattern (inc (/ length period))) 100000)
      (throw (ex-info "SVG strokes with too many dashes to encode as vector outlines" {})))
    (loop [index 0 start (- (mod offset period)) spans []]
      ;; A nonempty path ends before any dash starting exactly at its endpoint.
      (if (if (pos? length) (>= start length) (pos? start)) spans
        (let [end (+ start (dashes index))]
          (recur (mod (inc index) count-pattern) end
                 (cond-> spans
                   (and (even? index) (or (> end 0) (and (zero? start) (zero? end))))
                   (conj [(max 0 start) (min length end)]))))))))

(defn- dashed-path [original {:keys [length closed?] :as path} dashes offset]
  (let [spans (ranges length dashes offset)
        pieces (mapv #(slice path %) spans)]
    (cond
      (and closed? (= spans [[0 length]])) [original]
      (and closed? (> (count pieces) 1)
           (zero? (ffirst spans)) (= length (second (peek spans)))
           (> (count (:points (first pieces))) 1) (> (count (:points (peek pieces))) 1))
      ;; When a dash crosses the closing vertex it uses a join there.
      (conj (subvec pieces 1 (dec (count pieces)))
            {:points (into (:points (peek pieces)) (rest (:points (first pieces))))})
      :else pieces)))

(defn dashed-contours [contours {:keys [stroke-dasharray stroke-dashoffset stroke-path-length]}]
  (if-not (seq stroke-dasharray) contours
    (let [paths (mapv measure contours)
          length (reduce + (map :length paths))
          scale (if (and (pos? stroke-path-length) (pos? length)) (/ length stroke-path-length) 1)
          dashes (mapv #(* scale %) stroke-dasharray)
          offset (* scale stroke-dashoffset)]
      (into [] cat (map #(dashed-path %1 %2 dashes offset) contours paths)))))

(defn- regular-dashes [contour dash-length]
  (if (and (pos? dash-length) (js/Number.isFinite dash-length))
    (try
      (dashed-contours [contour] {:stroke-dasharray [dash-length dash-length] :stroke-dashoffset 0})
      ;; Extremely fine imported dashes are effectively one stroke for hit testing.
      (catch cljs.core.ExceptionInfo _ [contour]))
    [contour]))

(defn paint-polygons [{:keys [points closed? dash-length attrs]}]
  (let [{:keys [fill stroke stroke-width stroke-linejoin]} attrs]
    (concat (when (and (>= (count points) 3) fill (not= fill "none")) [points])
            (when (and (pos? stroke-width) stroke (not= stroke "none"))
              (mapcat (fn [{:keys [points closed?]}]
                        (when (> (count points) 1)
                          (if closed? (crossings/polygon-stroke points stroke-width stroke-linejoin)
                            [(crossings/stroke-outline points stroke-width)])))
                      (regular-dashes {:points points :closed? closed?} dash-length))))))
