(ns molsketch-cljs.selection
  (:require [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]))

(defn inside-box? [[left top right bottom] [x y]]
  (and (<= left x right) (<= top y bottom)))

(defn- polygon-edges [polygon]
  (mapv vector polygon (concat (rest polygon) [(first polygon)])))

(defn- inside-edges? [edges point]
  (or (v/inside-polygon? edges point)
      (some (fn [[a b]] (< (if (= a b) (v/distance a point) (v/distance-line-section a b point)) 1e-8)) edges)))

(defn inside-polygon? [polygon point]
  (when (>= (count polygon) 3)
    (inside-edges? (polygon-edges polygon) point)))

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

(defn enclosed-items [document point-inside? object-inside?]
  (set (concat (for [[id node] (:nodes document) :when (point-inside? (:pos node))] [:nodes id])
               (for [[id object] (:objects document)
                     :when (and (not (:bracket-members object)) (object-inside? id object))]
                 [:objects id]))))

(defn rectangle [document [x1 y1] [x2 y2]]
  (let [box [(min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)]
        inside? (partial inside-box? box)]
    (enclosed-items document inside? (fn [id _] (every? inside? (box-corners (object-box document id)))))))

(defonce ^:private arrow-path-cache (js/WeakMap.))

(defn- arrow-paths [document]
  ;; One immutable drawing is reused throughout the freehand gesture.
  (or (.get arrow-path-cache document)
      (let [paths (into {} (for [[id object] (:objects document) :when (= :arrow (:kind object))]
                             [id (mapv curves/samples (arrows/painted-paths object (drawing/style document object)))]))]
        (.set arrow-path-cache document paths)
        paths)))

(defn lasso [document polygon]
  (if (< (count polygon) 3) #{}
    (let [edges (polygon-edges polygon)
          xs (map first polygon) ys (map second polygon)
          bounds [(apply min xs) (apply min ys) (apply max xs) (apply max ys)]
          inside? #(and (inside-box? bounds %) (inside-edges? edges %))
          paths (arrow-paths document)
          path-inside? (fn [points]
                         (and (every? inside? points)
                              ;; A concave cut can pass between sampled curve points.
                              (not-any? (fn [segment]
                                          (some #(crossings/crossing-point [segment %]) edges))
                                        (partition 2 1 points))))]
      (enclosed-items document inside?
                      (fn [id object]
                        (if (= :arrow (:kind object))
                          (and (seq (paths id)) (every? path-inside? (paths id)))
                          (every? inside? (box-corners (object-box document id)))))))))
