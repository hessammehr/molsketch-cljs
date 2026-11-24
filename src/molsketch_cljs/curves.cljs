(ns molsketch-cljs.curves
  (:require [clojure.string :as str]
            [molsketch-cljs.util :as v]))

;; A path is a vector of cubic Bézier segments, each containing four points.
(defn interpolate [a b t] (v/translate a (v/scale (v/displacement a b) t)))

(defn split [points t]
  (loop [row points left [] right []]
    (if (= 1 (count row))
      [(conj left (first row)) (vec (reverse (conj right (first row))))]
      (recur (mapv #(interpolate %1 %2 t) row (rest row))
             (conj left (first row)) (conj right (peek row))))))

(defn at [points t] (peek (first (split points t))))
(defn line [a b] [a (interpolate a b (/ 1 3)) (interpolate a b (/ 2 3)) b])

(defn section [points start end]
  (if (< (- end start) 1e-12) (vec (repeat 4 (at points start)))
      (first (split (second (split points start)) (/ (- end start) (- 1 start))))))

(defn location [path t]
  (let [scaled (* (count path) (max 0 (min 1 t)))
        index (min (dec (count path)) (js/Math.floor scaled))]
    [index (- scaled index)]))

(defn point [path t]
  (let [[index local] (location path t)] (at (nth path index) local)))

(defn trim-path [path start end]
  (vec (keep-indexed
        (fn [index segment]
          (let [a (max 0 (- (* start (count path)) index))
                b (min 1 (- (* end (count path)) index))]
            (when (> b a) (section segment a b)))) path)))

(defn samples [path]
  (if (seq path)
    (mapv #(point path (/ % (* 24 (count path)))) (range (inc (* 24 (count path))))) []))

(defn length [path]
  (let [points (samples path)] (reduce + 0 (map #(v/distance %1 %2) points (rest points)))))

(defn cumulative-lengths [path]
  (let [points (samples path)]
    (vec (reductions + 0 (map v/distance points (rest points))))))

(defn length-parameter [lengths distance]
  (let [last-index (dec (count lengths))]
    (loop [low 0 high last-index]
      (if (> (- high low) 1)
        (let [middle (quot (+ low high) 2)]
          (if (< (lengths middle) distance) (recur middle high) (recur low middle)))
        (let [a (lengths low) b (lengths high)
              fraction (if (> b a) (/ (- distance a) (- b a)) 0)]
          (/ (+ low fraction) (max 1 last-index)))))))

(defn direction [segment t]
  (let [[a b c] (mapv #(apply v/displacement %) (partition 2 1 segment))
        s (- 1 t)]
    (reduce v/translate [(v/scale a (* s s)) (v/scale b (* 2 s t)) (v/scale c (* t t))])))

(defn offset-path [path offset & [steps]]
  (let [steps (or steps 4)
        handle-scale (/ 1 (* 3 steps))
        parts (for [segment path
                    :let [at-offset (fn [t]
                                      (let [tangent (direction segment t)
                                            [x y] (if (> (v/len-squared tangent) 1e-12) tangent
                                                    (v/displacement (first segment) (peek segment)))]
                                        (v/translate (at segment t) (v/normalize [(- y) x] offset))))
                          derivative (fn [t]
                                       (let [a (max 0 (- t 0.00001)) b (min 1 (+ t 0.00001))]
                                         (v/scale (v/displacement (at-offset a) (at-offset b)) (/ 1 (- b a)))))]
                    i (range steps)
                    :let [a (/ i steps) b (/ (inc i) steps) p (at-offset a) q (at-offset b)]]
                [p (v/translate p (v/scale (derivative a) handle-scale))
                 (v/translate q (v/scale (derivative b) (- handle-scale))) q])]
    (reduce (fn [path segment]
              (let [last-point (peek (peek path))
                    start (first segment)]
                (conj (cond-> path
                        (and last-point (> (v/distance last-point start) 1e-8)) (conj (line last-point start)))
                      segment))) [] parts)))

(defn centered-path [path fraction]
  (if (>= fraction 1) path
    (let [distances (cumulative-lengths path)
          total (peek distances)
          margin (* total (/ (- 1 fraction) 2))]
      (if (> total 1e-8)
        (trim-path path (length-parameter distances margin) (length-parameter distances (- total margin)))
        path))))

(defn point-inset [point-at distance steps]
  ;; Find the first intersection when travelling backwards from the head.
  (let [outside (or (first (filter #(>= (point-at %) distance)
                                  (map #(- 1 (/ % steps)) (range 1 (inc steps))))) 0)]
    (loop [low outside high (min 1 (+ outside (/ 1 steps))) remaining 32]
      (let [middle (/ (+ low high) 2)]
        (if (zero? remaining) middle
            (if (> (point-at middle) distance)
              (recur middle high (dec remaining))
              (recur low middle (dec remaining))))))))

(defn inset-parameter [path distance]
  (let [tip (point path 1)]
    (point-inset #(v/distance tip (point path %)) distance (max 32 (* 16 (count path))))))

(defn reverse-path [path] (mapv #(vec (reverse %)) (reverse path)))

(defn roots [a b c]
  (if (< (abs a) 1e-12)
    (when (> (abs b) 1e-12) [(/ (- c) b)])
    (let [d (- (* b b) (* 4 a c))]
      (when (>= d 0)
        [(/ (+ (- b) (js/Math.sqrt d)) (* 2 a))
         (/ (- (- b) (js/Math.sqrt d)) (* 2 a))]))))

(defn bounds-points [path]
  (mapcat (fn [[p0 p1 p2 p3 :as segment]]
            (let [ts (for [axis [0 1]
                           :let [[a b c d] (map #(nth % axis) segment)]
                           t (roots (+ (- a) (* 3 b) (* -3 c) d)
                                    (* 2 (+ a (* -2 b) c)) (- b a))
                           :when (< 0 t 1)] t)]
              (concat [p0 p3] (map #(at segment %) ts)))) path))

(defn data [path]
  (when (seq path)
    (str "M " (str/join " " (ffirst path))
         (apply str (for [segment path]
                      (str " C " (str/join " " (mapcat identity (rest segment)))))))))

(defn ellipse-basis [{:keys [center major minor]}]
  (let [u (v/displacement center major) w (v/displacement center minor)
        [ux uy] u [wx wy] w determinant (- (* ux wy) (* uy wx))
        tolerance (* 1e-6 (v/len-squared u))]
    (when (> (abs determinant) 1e-10)
      {:axes [u w] :orientation (js/Math.sign determinant)
       :circular? (and (< (abs (- (v/len-squared u) (v/len-squared w))) tolerance)
                       (< (abs (v/inner-product u w)) tolerance))
       :to-world (fn [[x y]] (v/translate center (v/translate (v/scale u x) (v/scale w y))))
       :to-local (fn [point]
                   (let [[x y] (v/displacement center point)]
                     [(/ (- (* x wy) (* y wx)) determinant)
                      (/ (- (* ux y) (* uy x)) determinant)]))})))

(defn ellipse-frame [from {:keys [angle] :as arc}]
  (when-let [{[u w] :axes :keys [orientation to-local to-world] :as basis} (ellipse-basis arc)]
    (let [[x y] (to-local from)
          start (js/Math.atan2 y x)
          sweep (* (v/degree-to-radian (- angle)) orientation)
          position (fn [t] (to-world [(js/Math.cos t) (js/Math.sin t)]))
          tangent (fn [t] (v/translate (v/scale u (- (js/Math.sin t))) (v/scale w (js/Math.cos t))))]
      (assoc basis :start start :sweep sweep :position position :tangent tangent))))

(defn ellipse-segment [tangent a b p q coefficient]
  [p (v/translate p (v/scale (tangent a) coefficient))
   (v/translate q (v/scale (tangent b) (- coefficient))) q])

(defn ellipse [from to {:keys [angle] :as arc}]
  (if-let [{:keys [start sweep position tangent]} (ellipse-frame from arc)]
    (let [segments (max 1 (js/Math.ceil (/ (abs angle) 90))) step (/ sweep segments)]
      (mapv (fn [i]
              (let [a (+ start (* i step)) b (+ a step)
                    p (if (zero? i) from (position a))
                    q (if (= i (dec segments)) to (position b))]
                (ellipse-segment tangent a b p q (* (/ 4 3) (js/Math.tan (/ step 4))))))
            (range segments)))
    [(line from to)]))
