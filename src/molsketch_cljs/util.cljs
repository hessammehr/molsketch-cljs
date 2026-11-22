(ns molsketch-cljs.util)

(declare distance distance-squared matrix-transform)

(defn len-squared [[x y]]
  (+ (* x x)
     (* y y)))

(defn len [[x y]]
  (Math/sqrt (len-squared [x y]))) 

(defn degree-to-radian [deg]
  (* Math/PI (/ deg 180)))

(defn radian-to-degree [rad]
  (* 180 (/ rad Math/PI)))

(defn scale [[x y] s]
  [(* s x) (* s y)])

(defn normalize [[x y] l]
  (let [L (len [x y])]
    (if (< L 1e-10) [0 0] (scale [x y] (/ l L)))))

(defn inner-product [[x1 y1] [x2 y2]]
  (+  (* x1 x2)
      (* y1 y2)))

(defn projection [[x1 y1] [x2 y2]]
  (let [[x2 y2] (normalize [x2 y2] 1.0)]
    (scale [x2 y2] (inner-product [x1 y1] [x2 y2]))))

(defn segment-box [[[ax ay] [bx by]] padding]
  [(- (min ax bx) padding) (- (min ay by) padding)
   (+ (max ax bx) padding) (+ (max ay by) padding)])

(defn boxes-intersect? [[left top right bottom] [l t r b]]
  (and (<= left r) (<= l right) (<= top b) (<= t bottom)))

(defn box-center [[left top right bottom]]
  [(/ (+ left right) 2) (/ (+ top bottom) 2)])

(defn box-corners [[l t r b]] [[l t] [r t] [r b] [l b]])

(defn polygon-edges [points]
  (mapv vector points (concat (rest points) [(first points)])))

(defn points-box [points]
  (let [xs (map first points) ys (map second points)]
    [(apply min xs) (apply min ys) (apply max xs) (apply max ys)]))

(defn offset-box [box [x y]] (mapv + box [x y x y]))

(defn segment-box-interval [[ax ay] [bx by] [left top right bottom]]
  (let [interval (fn [start end lower upper]
                   (if (= start end)
                     (when (<= lower start upper) [0 1])
                     (let [a (/ (- lower start) (- end start))
                           b (/ (- upper start) (- end start))]
                       [(min a b) (max a b)])))]
    (when-let [[x0 x1] (interval ax bx left right)]
      (when-let [[y0 y1] (interval ay by top bottom)]
        (let [enter (max 0 x0 y0) exit (min 1 x1 y1)]
          (when (<= enter exit) [enter exit]))))))

(defn segment-intersects-box? [a b box]
  (when (segment-box-interval a b box) true))

;; Clip line section by radius clip1 on one side
;; and clip2 on the other.
(defn clip-line [[x1 y1] [x2 y2] clip1 clip2]
  (let [l (max 1e-10 (distance [x1 y1] [x2 y2]))
        factor (min 1 (/ l (max 1e-10 (+ clip1 clip2))))
        clip1 (* factor clip1)
        clip2 (* factor clip2)
        dx1 (/ (* clip1 (- x2 x1)) l)
        dx2 (/ (* clip2 (- x1 x2)) l)
        dy1 (/ (* clip1 (- y2 y1)) l)
        dy2 (/ (* clip2 (- y1 y2)) l)]
      [[(+ x1 dx1) (+ y1 dy1)] [(+ x2 dx2) (+ y2 dy2)]]))

(defn displacement [[x1 y1] [x2 y2]]
  [(- x2 x1) (- y2 y1)])

(defn closest-point-on-edge [point [a b]]
  (let [axis (displacement a b)
        along (inner-product axis (displacement a point))
        length (len-squared axis)]
    (cond
      (<= along 0) a
      (>= along length) b
      :else (mapv + a (scale axis (/ along length))))))

(defn reflection-through [from to]
  (let [axis (normalize (displacement from to) 1)]
    (if (= axis [0 0]) identity
      (fn [point]
        (let [offset (displacement from point)
              along (scale axis (* 2 (inner-product offset axis)))]
          (mapv + from (displacement offset along)))))))

(defn distance-squared [p1 p2]
  (len-squared (displacement p1 p2)))

(defn distance [p1 p2]
  (Math/sqrt (distance-squared p1 p2)))

(defn segment-circle-interval [from to centre radius]
  (let [axis (displacement from to)
        offset (displacement from centre)
        length-squared (len-squared axis)]
    (if (zero? length-squared)
      (when (< (distance-squared from centre) (* radius radius)) [0 1])
      (let [t (/ (inner-product axis offset) length-squared)
            chord (- (* radius radius) (distance-squared offset (scale axis t)))]
        (when (pos? chord)
          (let [half (Math/sqrt (/ chord length-squared))
                enter (max 0 (- t half))
                exit (min 1 (+ t half))]
            (when (< enter exit) [enter exit])))))))

(defn invert [v]
  (mapv - v))

(defn distance-node [node point]
  (distance (:pos node) point))

(defn distance-line-section [[x1 y1] [x2 y2] point]
  (let [l (displacement [x1 y1] [x2 y2])
        l1 (displacement [x1 y1] point)
        l2 (displacement point [x2 y2])
        p1 (inner-product l l1)
        p2 (inner-product l l2)]
    (cond (and (>= p1 0) (>= p2 0)) (len (map - l1 (projection l1 l)))
          (and (>= p1 0) (< p2 0)) (distance [x2 y2] point)
          (and (< p1 0) (>= p2 0)) (distance [x1 y1] point))))

(defn stroke-intersects-box? [[a b] radius [left top right bottom :as box]]
  (or (segment-intersects-box? a b box)
      (some (fn [[x y]] (< (len [(max 0 (- left x) (- x right))
                                 (max 0 (- top y) (- y bottom))]) radius))
            [a b])
      (when (not= a b)
        (some #(< (distance-line-section a b %) radius) (box-corners box)))))

(defn distance-bond [state bond-id point]
  (let [node-ids (get-in state [:bonds bond-id :nodes])
        [p1 p2] (map #(get-in state [:nodes % :pos]) node-ids)]
    (distance-line-section p1 p2 point)))

(defn angle [[x y]]
  (radian-to-degree (Math/atan2 (- y) x)))

(defn signed-angle [degrees]
  (let [angle (mod degrees 360)]
    (if (>= angle 180) (- angle 360) angle)))

(defn ray-crosses-edge?
  "Does the ray extending right from the point cross the edge?"
  [[[ax ay] [bx by]] [x y]]
  (and (not= (> ay y) (> by y))
       (< x (+ ax (* (- bx ax) (/ (- y ay) (- by ay)))))))

(defn inside-polygon? [edges point]
  (reduce (fn [inside? edge]
            (if (ray-crosses-edge? edge point) (not inside?) inside?))
          false edges))

; Performs point transformation xform with the origin
; set to [ox oy]
(defn transform-with-origin [xform [x y] [ox oy]]
  (let [[x y] (mapv - [x y] [ox oy])
        [x y] (xform [x y])]
    (mapv + [x y] [ox oy])))

(defn translate [[x1 y1] [x2 y2]]
  [(+ x1 x2) (+ y1 y2)])

(defn translator-from-to [[x1 y1] [x2 y2]]
  "Returns a function xform [x y] -> [X Y] that moves the point [x1 y1] to
  [x2 y2]."
  (let [[vx vy] [(- x2 x1) (- y2 y1)]]
    (fn [[x y]] [(+ x vx) (+ y vy)]))) 

(defn rotate-degrees
  [[x y] degrees] ; Note: y axis points down, so rotations are count-clockwise.
  (let [radians (degree-to-radian degrees)
        a (Math/cos radians)
        b (Math/sin radians)]
    (matrix-transform [x y] a b)))

(defn matrix-transform
  "Matrix multiply with      a             b
                            -b             a
  representing a general rotation and scaling operation."
  [[x y] a b]
  [(+ (* x a) (* y b))
   (- (* y a) (* x b))])

(defn xform-from-to [[x1 y1] [x2 y2]]
  "Returns a unitary transformation that takes [x1 y1] to [x2 y2] by rotation
  and scaling. "
  (let [factor (+ (* x1 x1) (* y1 y1))
        a (/ (+ (* x1 x2) (* y1 y2)) factor)
        b (/ (- (* x2 y1) (* x1 y2)) factor)]
    (fn [[x y]] (matrix-transform [x y] a b))))

(defn orient-along [[x1 y1] [x2 y2]]
  "Returns a function that performs on a given point [x y] the rotation
  necessary to orient [x1 y1] along [x2 y2] by rotation."
  (let [[x2 y2] (normalize [x2 y2] (len [x1 y2]))] ; rescale second vector
    (xform-from-to [x1 y1] [x2 y2])))

;; (defn add-class [node class]
;;   (update node :class str " " class))
