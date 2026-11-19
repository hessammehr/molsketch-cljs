(ns molsketch-cljs.selection
  (:require [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]))

(defn inside-box? [[left top right bottom] [x y]]
  (and (<= left x right) (<= top y bottom)))

(defn inside-polygon? [polygon [x y :as point]]
  (when (>= (count polygon) 3)
    (let [edges (map vector polygon (concat (rest polygon) [(first polygon)]))]
      (or (some (fn [[a b]] (< (if (< (v/distance a b) 1e-9) (v/distance a point)
                                   (v/distance-line-section a b point)) 1e-8)) edges)
          (odd? (count (filter (fn [[[ax ay] [bx by]]]
                                 (and (not= (> ay y) (> by y))
                                      (< x (+ ax (* (- bx ax) (/ (- y ay) (- by ay))))))) edges)))))))

(defonce ^:private bond-hit-cache (js/WeakMap.))

(defn- bond-outlines [document]
  (or (.get bond-hit-cache document)
      (let [depth (fn [[id _]] (drawing/bond-depth id (get-in document [:bonds id])))
            outlines (vec (for [[id shape] (reverse (sort-by depth (drawing/bond-artwork document)))
                                primitive (drawing/bond-primitives shape)
                                ;; Bridge the gaps in a dashed stroke for pointing. Crossing gaps
                                ;; have already been cut into separate polygons by the renderer.
                                [paint vertices] (crossings/ink primitive false)
                                :when (and paint (not= "none" paint) (seq vertices))
                                :let [xs (map first vertices) ys (map second vertices)]]
                            {:id id :box [(apply min xs) (apply min ys) (apply max xs) (apply max ys)]
                             :edges (mapv vector vertices (concat (rest vertices) [(first vertices)]))}))]
        (.set bond-hit-cache document outlines)
        outlines)))

(defn- distance-to-outline [edges point]
  (if (v/inside-polygon? edges point)
    0
    (reduce (fn [nearest [a b]]
              (min nearest (if (= a b) (v/distance a point) (v/distance-line-section a b point))))
            js/Infinity edges)))

(defn bond-at [document [x y :as point] radius]
  (second
   (reduce (fn [[nearest _ :as best] {:keys [id box edges]}]
             (let [[left top right bottom] box]
               (if (and (< (- left nearest) x (+ right nearest))
                        (< (- top nearest) y (+ bottom nearest)))
                 (let [distance (distance-to-outline edges point)]
                   (cond (zero? distance) (reduced [distance id])
                         (< distance nearest) [distance id]
                         :else best))
                 best)))
           [radius nil] (bond-outlines document))))

(defn object-box [document id]
  (drawing/bounds document [] [id]))

(defn box-corners [[l t r b]] [[l t] [r t] [r b] [l b]])

(defn enclosed-items [document inside?]
  (set (concat (for [[id node] (:nodes document) :when (inside? (:pos node))] [:nodes id])
               (for [[id object] (:objects document)
                     :when (and (not (:bracket-members object)) (every? inside? (box-corners (object-box document id))))]
                 [:objects id]))))

(defn rectangle [document [x1 y1] [x2 y2]]
  (enclosed-items document #(inside-box? [(min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)] %)))

(defn lasso [document polygon] (enclosed-items document #(inside-polygon? polygon %)))
