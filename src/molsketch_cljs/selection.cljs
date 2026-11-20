(ns molsketch-cljs.selection
  (:require [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]))

(defn inside-box? [[left top right bottom] [x y]]
  (and (<= left x right) (<= top y bottom)))

(defn- polygon-edges [polygon]
  (mapv vector polygon (concat (rest polygon) [(first polygon)])))

(def ^:private boundary-slop 1e-8)

(defn- bound-segments [edges padding]
  (mapv (fn [edge] [edge (v/segment-box edge padding)]) edges))

(defn- inside-edges? [edges prepared point]
  (or (v/inside-polygon? edges point)
      (some (fn [[[a b] box]]
              (and (inside-box? box point)
                   (< (if (= a b) (v/distance a point) (v/distance-line-section a b point)) boundary-slop)))
            prepared)))

(defn inside-polygon? [polygon point]
  (when (>= (count polygon) 3)
    (let [edges (polygon-edges polygon)]
      (inside-edges? edges (bound-segments edges boundary-slop) point))))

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

(def box-corners v/box-corners)

(defn enclosed-items [document point-inside? object-inside?]
  (set (concat (for [[id node] (:nodes document) :when (point-inside? (:pos node))] [:nodes id])
               (for [[id object] (:objects document)
                     :when (and (not (:bracket-members object)) (object-inside? id object))]
                 [:objects id]))))

(defn rectangle [document [x1 y1] [x2 y2]]
  (let [box [(min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)]
        inside? (partial inside-box? box)]
    (enclosed-items document inside? (fn [id _] (every? inside? (box-corners (object-box document id)))))))

(defonce ^:private object-path-cache (js/WeakMap.))

(defn- sampled-path [path]
  (let [points (curves/samples path)]
    (when (seq points)
      {:points points :box (v/points-box points)
       :segments (bound-segments (partition 2 1 points) 0)})))

(defn- object-paths [document]
  ;; Pointer and lasso hit tests reuse the sampled ink of each immutable drawing.
  (or (.get object-path-cache document)
      (let [paths (into {} (for [[id object] (:objects document)
                                 :when (#{:arrow :shape} (:kind object))
                                 :let [style (drawing/style document object)
                                       outlines (case (:kind object)
                                                  :arrow (arrows/painted-paths object style)
                                                  :shape [(shapes/path object style)])]]
                             [id (into [] (keep sampled-path) outlines)]))]
        (.set object-path-cache document paths)
        paths)))

(defn- box-distance [[left top right bottom] [x y]]
  (v/len [(max 0 (- left x) (- x right)) (max 0 (- top y) (- y bottom))]))

(defn- path-distance [paths point limit half-width filled?]
  (let [distance (reduce min js/Infinity
                         (for [{:keys [box points segments]} paths
                               :when (< (box-distance box point) (+ limit half-width))]
                           (if (and filled? (inside-polygon? points point)) 0
                             (reduce min js/Infinity (map (fn [[[a b] _]] (v/distance-line-section a b point)) segments)))))]
    (max 0 (- distance half-width))))

(defn object-hit [document point radius]
  (reduce (fn [[nearest _ :as best] [id object]]
            (let [distance (case (:kind object)
                             (:text :plus :bracket) (when-not (:bracket-members object)
                                                       (box-distance (object-box document id) point))
                             :arrow (let [style (drawing/style document object)
                                          width ((if (= :bold (:line-type object)) :bold-width :line-width) style)]
                                      (path-distance (get (object-paths document) id) point nearest (/ width 2) false))
                             :shape (let [width (shapes/stroke-width object (drawing/style document object))]
                                      (path-distance (get (object-paths document) id) point nearest (/ width 2) (:filled? object)))
                             nil)]
              (cond
                (= 0 distance) (reduced [0 id])
                (and distance (< distance nearest)) [distance id]
                :else best)))
          [radius nil] (:objects document)))

(defn alternative-at [document point radius]
  (second (reduce (fn [[nearest _ :as best] definition]
                    (let [distance (reduce min js/Infinity
                                           (map (fn [[a b]] (v/distance-line-section a b point))
                                                (drawing/alternative-frame-edges document definition)))]
                      (if (< distance nearest) [distance (:title definition)] best)))
                  [radius nil] (:alternative-definitions document))))

(defn- path-inside? [inside? boundary {:keys [points box segments]}]
  (and (inside? (first points))
       (let [nearby (filterv #(v/boxes-intersect? box (second %)) boundary)]
         ;; If no lasso edge intersects the box, every point in it is on the same side of the lasso.
         (or (empty? nearby)
             (and (every? inside? (rest points))
                  ;; A concave cut can pass between sampled curve points.
                  (not-any? (fn [[segment box]]
                              (some (fn [[edge bounds]]
                                      (and (v/boxes-intersect? box bounds)
                                           (crossings/crossing-point [segment edge]))) nearby))
                            segments))))))

(defn lasso [document polygon]
  (if (< (count polygon) 3) #{}
    (let [edges (polygon-edges polygon)
          prepared (bound-segments edges boundary-slop)
          bounds (v/points-box polygon)
          inside? #(and (inside-box? bounds %) (inside-edges? edges prepared %))
          paths (object-paths document)]
      (enclosed-items document inside?
                      (fn [id object]
                        (if (#{:arrow :shape} (:kind object))
                          (and (seq (paths id)) (every? #(path-inside? inside? prepared %) (paths id)))
                          (every? inside? (box-corners (object-box document id)))))))))
