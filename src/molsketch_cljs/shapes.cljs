(ns molsketch-cljs.shapes
  (:require ["colord" :as colour]
            [clojure.string :as str]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

(defn from-corners [shape [x1 y1 :as from] [x2 y2 :as to]]
  (let [[x y :as center] (curves/interpolate from to 0.5)
        rx (/ (abs (- x2 x1)) 2)
        ry (/ (abs (- y2 y1)) 2)]
    (when (> (* rx ry) 1e-10)
      (let [[major minor] (if (and (= shape :oval) (> ry rx))
                            [[x (+ y ry)] [(- x rx) y]]
                            [[(+ x rx) y] [x (+ y ry)]])]
        {:kind :shape :shape shape :center center :major major :minor minor}))))

(defn filled? [shape]
  (and (:filled? shape)
       (or (not (:doubled? shape)) (#{:shaded :hatched} (:fill-effect shape)))))

(defn stroke-width [shape style]
  (cond
    (:bold? shape) (:bold-width style)
    (:doubled? shape) (:line-width style)
    (and (filled? shape) (not= :hatched (:fill-effect shape))) 0.05
    :else (:line-width style)))

(defn with-appearance [shape flags]
  (cond-> (reduce-kv (fn [object flag enabled?]
                       (if enabled? (assoc object flag true) (dissoc object flag)))
                     shape flags)
    (false? (:filled? flags)) (dissoc :fill-effect)))

(defn appearance-option? [shape flag]
  (and (= :shape (:kind shape))
       (case flag
         :filled? (or (not (:doubled? shape)) (filled? shape))
         :dashed? (not (:doubled? shape))
         :doubled? (seq (:beziers shape))
         :bold? true
         false)))

(defn corners [{:keys [center major minor]}]
  (let [u (v/displacement center major)
        w (v/displacement center minor)]
    [(v/translate center (v/translate u w))
     (v/translate center (v/displacement w u))
     (v/displacement (v/translate u w) center)
     (v/translate center (v/displacement u w))]))

(defn corner-radius-points [shape style]
  (* 0.01 (:corner-radius shape 0) (:line-width style)))

(defn with-corner-radius [shape style points]
  (let [{:keys [center major minor]} shape
        unit (* 0.01 (:line-width style))
        limit (min (v/distance center major) (v/distance center minor))
        radius (min 32767 (js/Math.floor (/ limit unit)) (js/Math.round (/ points unit)))]
    (if (pos? radius) (assoc shape :corner-radius radius) (dissoc shape :corner-radius))))

(defn- rectangle-path [vertices radius]
  (let [previous (cons (peek vertices) vertices)
        following (conj (subvec vertices 1) (first vertices))]
    (if (pos? radius)
      (let [round (fn [corner adjacent]
                    (curves/interpolate corner adjacent (min 0.5 (/ radius (v/distance corner adjacent)))))
            k (* (/ 4 3) (js/Math.tan (/ js/Math.PI 8)))
            arcs (mapv (fn [before corner after]
                         (let [a (round corner before) b (round corner after)]
                           [a (curves/interpolate a corner k) (curves/interpolate b corner k) b]))
                       previous vertices following)]
        (into [] cat (map (fn [prev arc] [(curves/line (peek prev) (first arc)) arc])
                          (cons (peek arcs) arcs) arcs)))
      (mapv curves/line vertices following))))

(defn- close-path [beziers]
  (let [start (ffirst beziers) end (peek (peek beziers))]
    (cond-> beziers (not= start end) (conj (curves/line end start)))))

(defn path [{:keys [shape major beziers] :as object} style]
  (if (seq beziers)
    (close-path beziers)
    (case shape
      :rectangle (rectangle-path (corners object) (corner-radius-points object style))
      :oval (curves/ellipse major major (assoc object :angle 360)))))

(defn contours [object style]
  (let [outline (path object style)]
    (if (:doubled? object)
      ;; ChemDraw 18 leaves BoldWidth between the painted edges, even when
      ;; the file carries CurveSpacing. Keep the gap transparent in vector output.
      (let [outline (filterv #(not (apply = %)) outline)
            offset (/ (+ (:bold-width style) (stroke-width object style)) 2)]
        (mapv #(close-path (curves/offset-path outline % 8)) [(- offset) offset]))
      [outline])))

(defn fill-path [object outlines]
  (if (:doubled? object) (apply min-key curves/length outlines) (first outlines)))

(defn bounds-points [object style]
  (let [outline (mapcat curves/bounds-points (contours object style))
        r (/ (stroke-width object style) 2)]
    (mapcat #(map (partial v/translate %) [[(- r) (- r)] [r r]]) outline)))

(defn- tint [color amount]
  (let [rgb (.toRgb (colour/colord color))
        channel (fn [value] (+ (* amount value) (* (- 1 amount) 255)))]
    (.toHex (colour/colord #js {:r (channel (.-r rgb)) :g (channel (.-g rgb)) :b (channel (.-b rgb))}))))

(defn- closed-data [path] (str (curves/data path) " Z"))

(defn artwork [object {:keys [color hash-spacing] :as style}]
  [:path (cond-> {:d (str/join " " (map closed-data (contours object style)))
                  :fill (if (and (filled? object) (not (:doubled? object)))
                          (if (= :hatched (:fill-effect object)) (tint color 0.06) color)
                          "none")
                  :stroke color
                  :stroke-width (stroke-width object style)}
           (and (:dashed? object) (not (:doubled? object)))
           (assoc :stroke-dasharray (str hash-spacing " " hash-spacing)))])

(defn- shade-colour [^js rgb fraction]
  (let [weight (* (- 1 fraction) (- 1 fraction))
        channel #(js/Math.floor (* (/ 65535 256) (+ (* weight (/ % 255)) (- 1 weight))))]
    (.toHex (colour/colord #js {:r (channel (.-r rgb)) :g (channel (.-g rgb)) :b (channel (.-b rgb))}))))

(defn shade [object style [tag {:keys [d stroke] :as attrs}] id]
  (let [outline (path object style)
        [left top right bottom] (v/points-box (curves/bounds-points outline))
        clip (if (:doubled? object) (closed-data (fill-path object (contours object style))) d)
        band-path (if (:doubled? object) (closed-data outline) d)
        ;; Measured ChemDraw 18 highlight position, relative to the outline bounds.
        [x y] (curves/interpolate [left top] [right bottom] 0.228854)
        rgb (.toRgb (colour/colord stroke))]
    [:g {:data-curve-shade true}
     [:defs [:clipPath {:id id} [:path {:d clip}]]]
     (into [:g {:clip-path (str "url(#" id ")")}]
           (for [band (range 32)
                 :let [fraction (/ band 32)
                       inset (* fraction (/ 11 12))
                       scale (- 1 inset)]]
             ^{:key band}
             [:path {:d band-path :fill (shade-colour rgb fraction) :stroke "none"
                     :transform (str "matrix(" scale " 0 0 " scale " " (* inset x) " " (* inset y) ")")}]))
     [tag (assoc attrs :fill "none")]]))

(defn hatch [object style [tag {:keys [d fill stroke] :as attrs}] id]
  (let [[left top right bottom] (v/points-box (curves/bounds-points (path object style)))
        clip (if (:doubled? object) (closed-data (fill-path object (contours object style))) d)
        fill (if (:doubled? object) (tint stroke 0.06) fill)
        ;; A full-length stripe keeps vector export proportional to the number of strokes.
        height (+ (- right left) (- bottom top) 4)]
    (cond-> [:g {:data-curve-hatch true}
             [:defs
              [:pattern {:id id :patternUnits "userSpaceOnUse" :patternTransform "rotate(45)" :width 4 :height height}
               [:rect {:x 1 :width 0.45 :height height :fill stroke}]]]
             [:path {:d clip :fill fill :stroke "none"}]]
      (:doubled? object) (conj [:path {:d clip :fill (str "url(#" id ")")}])
      true (conj [tag (if (:doubled? object) attrs (assoc attrs :fill (str "url(#" id ")")))]))))
