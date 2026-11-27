(ns molsketch-cljs.crossings
  "Geometric gaps where one bond passes underneath another."
  (:require [clojure.string :as str]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

(defn cross [[ax ay] [bx by]]
  (- (* ax by) (* ay bx)))

(defn crossing-point [[[a b] [c d]]]
  (let [r (v/displacement a b) s (v/displacement c d)
        delta (v/displacement a c) divisor (cross r s)]
    (when (> (abs divisor) 1e-8)
      (let [t (/ (cross delta s) divisor)
            u (/ (cross delta r) divisor)]
        (when (and (< 1e-6 t (- 1 1e-6)) (< 1e-6 u (- 1 1e-6)))
          (curves/interpolate a b t))))))

(defn bond-bounds [{[[ax ay] [bx by]] :axis :as bond}]
  (assoc bond :left (min ax bx) :right (max ax bx) :top (min ay by) :bottom (max ay by)))

(defn intersections [bonds]
  (second
   (reduce (fn [[active result] {:keys [left top bottom] :as bond}]
             (let [active (filterv #(>= (:right %) left) active)]
               [(conj active bond)
                (reduce (fn [result other]
                          (if-let [point (when (and (<= top (:bottom other)) (<= (:top other) bottom)
                                                   (not-any? (:nodes bond) (:nodes other)))
                                          (crossing-point [(:axis bond) (:axis other)]))]
                            (let [[over under] (if (pos? (compare (:depth bond) (:depth other)))
                                                 [bond other] [other bond])]
                              (update result (:id under) (fnil conj []) [(:id over) point]))
                            result))
                        result active)]))
           [[] {}] (sort-by (juxt :left :id) (map bond-bounds bonds)))))

(defn- neighbours [edges]
  (reduce (fn [links [a b]]
            (-> links (update a (fnil conj #{}) b) (update b (fnil conj #{}) a)))
          {} edges))

(defn- connected [links root]
  (loop [pending [root] seen #{root}]
    (if-let [id (peek pending)]
      (let [next (remove seen (links id))]
        (recur (into (pop pending) next) (into seen next)))
      seen)))

(defn- ordered [depth ids edges]
  (let [above (reduce (fn [index [lower upper]] (update index lower (fnil conj []) upper)) {} edges)
        counts (frequencies (map second edges))
        by-depth #(compare (depth %1) (depth %2))
        ready (into (sorted-set-by by-depth) (remove counts ids))]
    (loop [ready ready, counts counts, order []]
      (if-let [id (first ready)]
        (let [[ready counts] (reduce (fn [[ready counts] peer]
                                       (let [left (dec (counts peer))]
                                         [(cond-> ready (zero? left) (conj peer)) (assoc counts peer left)]))
                                     [(disj ready id) counts] (above id))]
          (recur ready counts (conj order id)))
        (when (= (count order) (count ids)) order)))))

(defn reorder
  "Put over above under while preserving every other crossing relationship.
   Returns updated native Z values, or nil if a single bond order is impossible."
  [crossings depth over under]
  (let [edges (into #{} (map (juxt :under :over)) crossings)]
    (when-not (or (edges [under over]) (edges [over under]))
      (throw (ex-info "Choose two bonds that cross" {:over over :under under})))
    (if (edges [under over]) {}
      (let [ids (connected (neighbours edges) over)
            local (filter #(ids (first %)) (conj (disj edges [over under]) [under over]))]
        (when-let [order (ordered depth ids local)]
          (let [levels (sort (map (comp first depth) ids))
                earliest (first levels)
                n (count order)
                start (max -32768 (min earliest (- 32768 n)))
                ;; Reuse the original levels wherever they fit in the native field.
                slots (if (and (apply < levels) (<= -32768 earliest (last levels) 32767))
                        levels
                        (range start (+ start n)))]
            (when (<= n 65536) (zipmap order slots))))))))

(defn normal [from to]
  (let [[dx dy] (v/normalize (v/displacement from to) 1)] [(- dy) dx]))

(defn stroke-outline [points width]
  (let [normals (mapv #(normal %1 %2) points (rest points))
        half (* 0.5 width)
        offset (fn [previous next]
                 (let [denominator (+ 1 (v/inner-product previous next))]
                   (if (> denominator 0.13)
                     (v/scale (v/translate previous next) (/ half denominator))
                     (v/scale next half))))
        offsets (mapv offset (cons (first normals) normals) (conj normals (peek normals)))]
    (into (mapv v/translate points offsets) (reverse (mapv #(v/translate %1 (v/invert %2)) points offsets)))))

(defn dashed-outlines [from to width [ink space]]
  (let [length (v/distance from to)]
    (map (fn [start]
           (stroke-outline [(curves/interpolate from to (/ start length))
                            (curves/interpolate from to (min 1 (/ (+ start ink) length)))] width))
         (range 0 length (+ ink space)))))

(defn coordinates [text]
  (mapv vec (partition 2 (map js/parseFloat (str/split text #"[ ,]+")))))

(defn- angular-join [radius miter-limit at previous next]
  (let [turn (cross previous next)]
    (when (> (abs turn) 1e-8)
      (let [side (* radius (- (js/Math.sign turn)))
            a (v/scale previous side) b (v/scale next side)
            denominator (+ 1 (v/inner-product previous next))
            ;; The miter extends by sqrt(2 / denominator) times the radius.
            outer (cond-> [a]
                    (and miter-limit (pos? denominator) (>= (* denominator miter-limit miter-limit) 2))
                    (conj (v/scale (v/translate a b) (/ 1 denominator))))]
        (into [at] (map #(v/translate at %)) (conj outer b))))))

(defn angular-stroke
  "Butt-ended strips and angular joins. A nil miter limit gives bevel joins."
  [vertices width closed? miter-limit]
  (let [radius (/ width 2)
        edges (if closed? (v/polygon-edges vertices) (partition 2 1 vertices))
        normals (mapv #(apply normal %) edges)
        strips (mapv (fn [[a b] normal]
                       (let [offset (v/scale normal radius)
                             opposite (v/invert offset)]
                         [(v/translate a offset) (v/translate b offset)
                          (v/translate b opposite) (v/translate a opposite)]))
                     edges normals)
        joins (if closed?
                (map vector vertices (cons (peek normals) normals) normals)
                (map vector (rest vertices) normals (rest normals)))]
    (into strips
          (keep (fn [[at previous next]] (angular-join radius miter-limit at previous next)))
          joins)))

(defn polygon-stroke [vertices width linejoin]
  (angular-stroke vertices width true (when (not= "bevel" linejoin) 4)))

(defn ink [[tag {:keys [x1 y1 x2 y2 stroke stroke-width stroke-dasharray stroke-linejoin fill points]} :as primitive] dash?]
  (case tag
    :line (let [from [x1 y1] to [x2 y2]
                outlines (if (and dash? stroke-dasharray)
                           (dashed-outlines from to stroke-width (mapv js/parseFloat (str/split stroke-dasharray #" ")))
                           [(stroke-outline [from to] stroke-width)])]
            (map #(vector stroke %) outlines))
    :polygon (let [vertices (coordinates points)]
               (cond-> []
                 (and fill (not= "none" fill)) (conj [fill vertices])
                 (and stroke (not= "none" stroke))
                 (into (map #(vector stroke %) (polygon-stroke vertices stroke-width stroke-linejoin)))))
    :polyline [[stroke (stroke-outline (coordinates points) stroke-width)]]
    :path (when-let [curve (::curve (meta primitive))]
            [[stroke (stroke-outline (curves/samples curve) stroke-width)]])
    []))

(defn projection [origin axis point]
  (v/inner-product axis (v/displacement origin point)))

(defn slice [vertices distance]
  (for [[a b] (map vector vertices (concat (rest vertices) [(first vertices)]))
        :let [u (distance a) w (distance b)]
        :when (not= (pos? u) (pos? w))]
    (curves/interpolate a b (/ u (- u w)))))

(defn band [primitives [from to] crossing margin]
  (let [along (v/normalize (v/displacement from to) 1)
        across (normal from to)
        offsets (for [primitive primitives
                      [_ vertices] (ink primitive false)
                      point (slice vertices #(projection crossing along %))]
                  (projection crossing across point))]
    (when (seq offsets)
      {:origin crossing :axis across
       :low (- (apply min offsets) margin) :high (+ (apply max offsets) margin)})))

(defn clip-half-plane [vertices distance]
  (let [clipped (into [] (mapcat (fn [[a b]]
                                  (let [u (distance a) w (distance b)]
                                    (cond-> []
                                      (not= (neg? u) (neg? w))
                                      (conj (curves/interpolate a b (/ u (- u w))))
                                      (not (neg? w)) (conj b)))))
                      (map vector (cons (peek vertices) vertices) vertices))]
    (when (>= (count clipped) 3) clipped)))

(defn subtract-band [vertices {:keys [origin axis low high]}]
  (let [offset #(projection origin axis %)]
    (keep #(clip-half-plane vertices %)
          [#(- low (offset %)) #(- (offset %) high)])))

(defn clipped-ink [primitives bands]
  (for [primitive primitives
        [paint outline] (ink primitive true) :when (and paint (not= "none" paint))
        visible (reduce (fn [pieces band] (mapcat #(subtract-band % band) pieces)) [outline] bands)]
    [paint visible]))
