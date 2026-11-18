(ns molsketch-cljs.aromatic
  "Delocalised circuits and their drawing geometry. Bond orders stay in the chemical graph."
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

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

(defn normals [points]
  (let [area (reduce + (for [[[x y] [z w]] (paired points)] (- (* x w) (* y z))))
        orientation (if (neg? area) -1 1)]
    (when (> (abs area) 1e-8)
      (mapv (fn [[a b]] (let [[x y] (v/displacement a b)] (v/normalize [(- y) x] orientation))) (paired points)))))

(defn box-distance [[x y] [[l t] [r b]]]
  (v/len [(max 0 (- l x) (- x r)) (max 0 (- t y) (- y b))]))

(defn circle [points inset label-gap boxes]
  (when-let [inward (normals points)]
    (let [center (v/scale (reduce v/translate points) (/ 1 (count points)))
          clearance (apply min (map #(v/inner-product %1 (v/displacement %2 center)) inward points))
          radius (reduce (fn [r box] (min r (- (box-distance center box) label-gap))) (- clearance inset) boxes)]
      (when (> radius (* 0.45 clearance)) {:center center :radius radius}))))

(defn inset-corners [points inset]
  (when-let [inward (normals points)]
    (let [corners (mapv (fn [point previous next]
                          (let [cosine (+ 1 (v/inner-product previous next))]
                            (when (> cosine 0.15)
                              (v/translate point (v/scale (v/translate previous next) (/ inset cosine))))))
                        points (cons (peek inward) inward) inward)]
      (when (every? some? corners) corners))))

(defn rounded-corner [vertices vertex]
  (let [n (count vertices)
        corner (vertices vertex)
        a (curves/interpolate corner (vertices (mod (dec vertex) n)) 0.32)
        b (curves/interpolate corner (vertices (mod (inc vertex) n)) 0.32)]
    [a (curves/interpolate a corner (/ 2 3)) (curves/interpolate b corner (/ 2 3)) b]))

(defn inside? [edges [x y]]
  (odd? (count (filter (fn [[[ax ay] [bx by]]]
                        (and (not= (> ay y) (> by y))
                             (< x (+ ax (* (- bx ax) (/ (- y ay) (- by ay))))))) edges))))

(defn clearance-boundary [clear-at a b]
  (let [starts-clear? (clear-at a)]
    (loop [a a b b remaining 18]
      (let [mid (/ (+ a b) 2)]
        (if (zero? remaining) mid
          (if (= starts-clear? (clear-at mid)) (recur mid b (dec remaining))
            (recur a mid (dec remaining))))))))

(defn clear-segments [path clear?]
  (mapcat (fn [segment]
            (let [clear-at #(clear? (curves/at segment %))
                  samples (map #(/ % 16) (range 17))
                  crossings (keep (fn [[a b]] (when (not= (clear-at a) (clear-at b)) (clearance-boundary clear-at a b)))
                                  (partition 2 1 samples))]
              (for [[a b] (partition 2 1 (concat [0] crossings [1])) :when (clear-at (/ (+ a b) 2))]
                (if (= [a b] [0 1]) segment (curves/section segment a b))))) path))

(defn continuous-paths [segments]
  (reduce (fn [paths segment]
            (let [previous (peek (peek paths))]
              (if (and previous (< (v/distance (peek previous) (first segment)) 1e-6))
                (update paths (dec (count paths)) conj segment)
                (conj paths [segment])))) [] segments))

(defn contour [points seams inset label-gap boxes]
  (when-let [vertices (inset-corners points inset)]
    (let [n (count vertices) corners (mapv #(rounded-corner vertices %) (range n))
          outline (vec (paired points))
          clear? (fn [point]
                   (and (inside? outline point) (every? #(>= (box-distance point %) label-gap) boxes)))
          breaks (vec (sort seams))
          stops (if (seq breaks) (conj breaks (+ n (first breaks))) [0 n])
          paths (mapv (fn [[start end]]
                        (into [] (mapcat (fn [index]
                                          (let [i (mod index n) j (mod (inc index) n)
                                                edge (curves/line (peek (corners i)) (first (corners j)))]
                                            (cond-> [edge]
                                              (or (empty? breaks) (< (inc index) end)) (conj (corners j))))))
                              (range start end))) (partition 2 1 stops))
          visible (vec (filter #(> (curves/length %) (* 2.4 inset))
                               (mapcat #(continuous-paths (clear-segments % clear?)) paths)))
          coverage (reduce + (map curves/length visible))]
      ;; With too little room, keep the original bond lines instead of leaving scraps of curves.
      (when (> coverage (* 0.52 (reduce + (map curves/length paths)))) visible))))
