(ns molsketch-cljs.aromatic
  "Delocalised circuits and their drawing geometry. Bond orders stay in the chemical graph."
  (:require [molsketch-cljs.util :as v]))

(defn edges [ring] (mapv set (partition 2 1 (conj ring (first ring)))))

(defn fused-faces [faces]
  (loop [remaining (vec faces) systems []]
    (if-let [face (first remaining)]
      (let [[system remainder]
            (loop [system [face] occupied (set face) remaining (subvec remaining 1)]
              (let [adjacent? #(some occupied %)
                    joined (filter adjacent? remaining)]
                (if (seq joined)
                  (recur (into system joined) (into occupied cat joined) (filterv (complement adjacent?) remaining))
                  [system remaining])))]
        (recur remainder (conj systems system))) systems)))

(defn simple-cycle [border]
  (let [neighbours (reduce (fn [result edge]
                            (let [[a b] (sort edge)]
                              (-> result (update a (fnil conj []) b) (update b (fnil conj []) a)))) {} border)]
    (when (and (>= (count neighbours) 3) (every? #(= 2 (count %)) (vals neighbours)))
      (let [start (apply min (keys neighbours))]
        (loop [previous nil current start order []]
          (if (some #{current} order)
            (when (and (= current start) (= (count order) (count neighbours))) order)
            (recur current (first (sort (remove #{previous} (neighbours current)))) (conj order current))))))))

(defn systems [rings aromatic-atoms aromatic-bonds bond-ids]
  (into []
        (keep (fn [faces]
                (let [counts (frequencies (mapcat identity faces))
                      border (keep (fn [[edge n]] (when (= n 1) edge)) counts)
                      aromatic-edge? #(aromatic-bonds (bond-ids %))
                      boundary (when (every? aromatic-edge? border) (simple-cycle border))
                      seams (into #{} (mapcat identity) (remove (set border) (keys counts)))]
                  (when boundary
                    {:boundary boundary :seams seams :fused? (> (count faces) 1)
                     :bonds (into #{} (comp (map bond-ids) (filter aromatic-bonds)) (keys counts))}))))
        (fused-faces (for [ring rings :when (every? aromatic-atoms ring)
                           :let [face (edges ring)] :when (every? bond-ids face)] face))))

(defn paired [points] (map vector points (concat (rest points) [(first points)])))

(defn center [points]
  (v/scale (reduce v/translate points) (/ 1 (count points))))

(defn mean-edge-length [points]
  (/ (reduce + (map #(apply v/distance %) (paired points))) (count points)))

(defn signed-area-twice [points]
  (reduce + (for [[[x y] [z w]] (paired points)] (- (* x w) (* y z)))))

(defn enclosed-faces [edges position]
  (let [neighbours (reduce (fn [result edge]
                             (let [[a b] (sort edge)]
                               (-> result (update a (fnil conj []) b) (update b (fnil conj []) a))))
                           {} edges)
        ;; Following the next spoke in angular order walks one side of every
        ;; edge. The outside walk winds in the opposite direction to the faces.
        turns (into {} (for [[id neighbours] neighbours
                             :let [angle #(v/angle (v/displacement (position id) (position %)))]
                             [incoming outgoing] (paired (sort-by (juxt angle identity) neighbours))]
                         [[incoming id] [id outgoing]]))]
    (loop [unvisited (into (sorted-set) (keys turns)) faces []]
      (if-let [start (first unvisited)]
        (let [walk (cons start (take-while #(not= start %) (rest (iterate turns start))))
              ring (mapv first walk)]
          (recur (reduce disj unvisited walk)
                 (cond-> faces
                   (and (>= (count ring) 3) (apply distinct? ring)
                        (> (signed-area-twice (map position ring)) 1e-8))
                   (conj ring))))
        (when (= (count faces) (inc (- (count edges) (count neighbours)))) faces)))))

(defn normals [points]
  (let [area (signed-area-twice points)
        orientation (if (neg? area) -1 1)]
    (when (> (abs area) 1e-8)
      (mapv (fn [[a b]] (let [[x y] (v/displacement a b)] (v/normalize [(- y) x] orientation))) (paired points)))))

(defn box-distance [[x y] [[l t] [r b]]]
  (v/len [(max 0 (- l x) (- x r)) (max 0 (- t y) (- y b))]))

(defn circle [points inset label-gap boxes preferred-radius [proportion minimum-proportion]]
  (when-let [inward (normals points)]
    (let [center (center points)
          clearance (apply min (map #(v/inner-product %1 (v/displacement %2 center)) inward points))
          ;; Native circles carry their own radius. Reserve space around both
          ;; authored and imported strokes as ring coordinates are edited.
          ring-radius (if preferred-radius (min preferred-radius (- clearance label-gap))
                          (min (- clearance inset) (* proportion clearance)))
          radius (reduce (fn [r box] (min r (- (box-distance center box) label-gap))) ring-radius boxes)]
      (when (> radius (* minimum-proportion clearance)) {:center center :radius radius}))))
