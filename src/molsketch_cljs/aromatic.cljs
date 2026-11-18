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

(defn center [points]
  (v/scale (reduce v/translate points) (/ 1 (count points))))

(defn mean-edge-length [points]
  (/ (reduce + (map #(apply v/distance %) (paired points))) (count points)))

(defn normals [points]
  (let [area (reduce + (for [[[x y] [z w]] (paired points)] (- (* x w) (* y z))))
        orientation (if (neg? area) -1 1)]
    (when (> (abs area) 1e-8)
      (mapv (fn [[a b]] (let [[x y] (v/displacement a b)] (v/normalize [(- y) x] orientation))) (paired points)))))

(defn box-distance [[x y] [[l t] [r b]]]
  (v/len [(max 0 (- l x) (- x r)) (max 0 (- t y) (- y b))]))

(defn circle [points inset label-gap boxes preferred-radius]
  (when-let [inward (normals points)]
    (let [center (center points)
          clearance (apply min (map #(v/inner-product %1 (v/displacement %2 center)) inward points))
          ;; Native circles carry their own radius. Reserve space around both
          ;; authored and imported strokes as ring coordinates are edited.
          proportion (if (= 6 (count points)) 0.44 0.48)
          ring-radius (if preferred-radius (min preferred-radius (- clearance label-gap))
                          (min (- clearance inset) (* proportion clearance)))
          radius (reduce (fn [r box] (min r (- (box-distance center box) label-gap))) ring-radius boxes)]
      (when (> radius (* (- proportion 0.03) clearance)) {:center center :radius radius}))))

(defn inset-corners [points inset]
  (when-let [inward (normals points)]
    (let [corners (mapv (fn [point previous next]
                          (let [cosine (+ 1 (v/inner-product previous next))]
                            (when (> cosine 0.15)
                              (v/translate point (v/scale (v/translate previous next) (/ inset cosine))))))
                        points (cons (peek inward) inward) inward)]
      (when (every? some? corners) corners))))

(defn same-point? [a b]
  (< (v/distance a b) 1e-6))

(defn rounded-corner [vertices vertex inset fusion?]
  (let [n (count vertices)
        corner (vertices vertex)
        previous (v/displacement corner (vertices (mod (dec vertex) n)))
        following (v/displacement corner (vertices (mod (inc vertex) n)))
        ;; Keep visible straight runs around the perimeter. Round more broadly
        ;; at the fusion so the two ends of the interrupted curve read together.
        setback (min (* (if fusion? 2.2 1.55) inset)
                     (* (if fusion? 0.5 0.44) (min (v/len previous) (v/len following))))
        a (v/translate corner (v/normalize previous setback))
        b (v/translate corner (v/normalize following setback))]
    [a (curves/interpolate a corner (/ 2 3)) (curves/interpolate b corner (/ 2 3)) b]))

(defn rounded-outline [vertices inset fusions]
  (let [corners (mapv #(rounded-corner vertices % inset (fusions %)) (range (count vertices)))]
    (into [] cat
          (for [[corner following] (paired corners)
                :let [end (peek corner) start (first following)]]
            (cond-> [corner]
              (not (same-point? end start)) (conj (curves/line end start)))))))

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

(defn adjoining? [a b]
  (same-point? (peek a) (first b)))

(defn continuous-paths [segments]
  (let [paths (reduce (fn [paths segment]
                        (let [previous (peek (peek paths))]
                          (if (and previous (adjoining? previous segment))
                            (update paths (dec (count paths)) conj segment)
                            (conj paths [segment])))) [] segments)]
    (if (and (> (count paths) 1) (adjoining? (peek (peek paths)) (ffirst paths)))
      (assoc (pop paths) 0 (into (peek paths) (first paths)))
      paths)))

(defn contour [points fusion-bonds inset fusion-gap label-gap boxes]
  (when-let [vertices (inset-corners points inset)]
    (let [outline (vec (paired points))
          junctions (into #{} cat fusion-bonds)
          fusions (into #{} (keep-indexed #(when (junctions %2) %1)) points)
          path (rounded-outline vertices inset fusions)
          clear? (fn [point]
                   (and (inside? outline point)
                        (every? (fn [[a b]] (>= (v/distance-line-section a b point) fusion-gap)) fusion-bonds)
                        (every? #(>= (box-distance point %) label-gap) boxes)))
          visible (filterv #(> (curves/length %) (* 3.2 inset))
                           (continuous-paths (clear-segments path clear?)))
          coverage (reduce + (map curves/length visible))]
      ;; Keep the chemical bond-line display when the curve has too little room.
      (when (> coverage (* 0.6 (curves/length path))) visible))))
