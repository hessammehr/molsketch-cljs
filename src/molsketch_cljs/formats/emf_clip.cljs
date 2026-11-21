(ns molsketch-cljs.formats.emf-clip
  "Apply SVG clips to vector ink for readers that ignore EMF clip records."
  (:require ["clipper-lib" :as clipper]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.formats.emf-svg :as svg]
            [molsketch-cljs.util :as v]))

;; Clipper uses integer coordinates. Keep the intersection precision well
;; below the 1/50 pt quantisation of the EMF writer.
(def ^:private precision 8192)
(def ^:private tolerance 0.004)

(defn- integer-path [points]
  (into-array
   (map (fn [[x y]]
          (let [x (js/Math.round (* precision x)) y (js/Math.round (* precision y))]
            (when-not (and (< (abs x) 4e15) (< (abs y) 4e15))
              (throw (ex-info "SVG clipping coordinates outside the EMF range" {})))
            #js {:X x :Y y}))
        points)))

(defn- point [^js coordinate]
  [(/ (.-X coordinate) precision) (/ (.-Y coordinate) precision)])

(defn- combine [operation subject clip rule]
  (let [engine (clipper/Clipper.)
        result #js []]
    (.AddPaths engine subject (.. clipper -PolyType -ptSubject) true)
    (when (seq clip) (.AddPaths engine clip (.. clipper -PolyType -ptClip) true))
    (.Execute engine operation result
              (if (= "evenodd" rule) (.. clipper -PolyFillType -pftEvenOdd) (.. clipper -PolyFillType -pftNonZero))
              (.. clipper -PolyFillType -pftNonZero))
    result))

(defn- intersection [subject clip rule]
  (combine (.. clipper -ClipType -ctIntersection) subject clip rule))

(defn- scale-bound [[a b c d]]
  ;; Frobenius norm bounds the greatest stretch of any direction.
  (max 1e-9 (js/Math.hypot a b c d)))

(defn- flatten-curve [[a b c d :as segment] error depth]
  (if (or (= 0 depth)
          (and (<= (v/distance b (curves/interpolate a d (/ 1 3))) error)
               (<= (v/distance c (curves/interpolate a d (/ 2 3))) error)))
    [d]
    (mapcat #(flatten-curve % error (dec depth)) (curves/split segment 0.5))))

(defn- contours [segments error]
  (let [{:keys [points paths]}
        (reduce (fn [{:keys [points paths] :as state} [command data]]
                  (case command
                    :move {:points [data] :paths (cond-> paths (> (count points) 1) (conj {:points points}))}
                    :line (update state :points conj data)
                    :cubic (update state :points into (flatten-curve (into [(peek points)] data) error 14))
                    :close {:points [(first points)] :paths (cond-> paths (> (count points) 1)
                                                               (conj {:points points :closed? true}))}))
                {:points [] :paths []} segments)]
    (cond-> paths (> (count points) 1) (conj {:points points}))))

(defn- region-paths [{:keys [matrix segments rule]} default-rule]
  (let [project #(svg/project matrix %)
        paths (contours segments (/ tolerance (scale-bound matrix)))]
    (combine (.. clipper -ClipType -ctUnion)
             (into-array (map #(integer-path (map project (:points %))) paths)) nil
             (or rule default-rule))))

(defn- clip-region [paths rule]
  (let [polygons (mapcat (fn [path] (array-seq (region-paths path rule))) paths)]
    (combine (.. clipper -ClipType -ctUnion) (into-array polygons) nil nil)))

(defn- region [paths]
  (let [points (mapv #(mapv point (array-seq %)) (array-seq paths))
        bounds (v/points-box (mapcat identity points))]
    {:paths paths :bounds bounds
     :rectangle? (and (= 1 (count points)) (= (set (first points)) (set (v/box-corners bounds))))}))

(defn- covers? [{:keys [paths bounds rectangle?]} [l t r b :as shape]]
  (and bounds
       (let [[left top right bottom] bounds
             margin 0.001]
         (and (<= (- left margin) l r (+ right margin))
              (<= (- top margin) t b (+ bottom margin))
              (or rectangle?
                  (empty? (combine (.. clipper -ClipType -ctDifference)
                                   #js [(integer-path (v/box-corners shape))] paths nil)))))))

(defn- clip-contains? [contours x y]
  (let [coordinate #js {:X (js/Math.round (* precision x)) :Y (js/Math.round (* precision y))}]
    (reduce (fn [inside? contour]
              (if (zero? (clipper/Clipper.PointInPolygon coordinate contour)) inside? (not inside?)))
            false contours)))

(defn raster-window [clip [left top right bottom :as bounds]]
  (if (or (nil? clip) (covers? clip bounds))
    {:bounds bounds}
    (let [{:keys [paths rectangle?] [l t r b] :bounds} clip
          left (max left l) top (max top t) right (min right r) bottom (min bottom b)]
      (when (and (< left right) (< top bottom))
        {:bounds [left top right bottom]
         :includes? (when-not rectangle? (partial clip-contains? (array-seq paths)))}))))

(defn- path-ink-bounds [{:keys [matrix segments style]}]
  (let [project #(svg/project matrix %)
        {:keys [points]}
        (reduce (fn [{:keys [current start] :as state} [command data]]
                  (case command
                    :move (-> state (assoc :current data :start data) (update :points conj (project data)))
                    :line (-> state (assoc :current data) (update :points conj (project data)))
                    :cubic (-> state (assoc :current (last data))
                               (update :points into (curves/bounds-points [(mapv project (cons current data))])))
                    :close (assoc state :current start)))
                {:points []} segments)
        radius (if (:stroke style)
                 (* (scale-bound matrix) (:stroke-width style) 0.5
                    (case (:stroke-linejoin style)
                      "round" (if (= "square" (:stroke-linecap style)) (js/Math.sqrt 2) 1)
                      "bevel" (js/Math.sqrt 2)
                      (max (js/Math.sqrt 2) (:stroke-miterlimit style))))
                 0)]
    (mapv + (v/points-box points) [(- radius) (- radius) radius radius])))

(defn- outline [contours style error]
  (let [offset (clipper/ClipperOffset. (:stroke-miterlimit style) (* precision error))
        result #js []
        join (case (:stroke-linejoin style)
               "round" (.. clipper -JoinType -jtRound)
               "bevel" (.. clipper -JoinType -jtSquare)
               (.. clipper -JoinType -jtMiter))
        cap (case (:stroke-linecap style)
              "round" (.. clipper -EndType -etOpenRound)
              "square" (.. clipper -EndType -etOpenSquare)
              (.. clipper -EndType -etOpenButt))]
    (doseq [{:keys [points closed?]} contours]
      (.AddPath offset (integer-path points) join (if closed? (.. clipper -EndType -etClosedLine) cap)))
    (.Execute offset result (* 0.5 precision (:stroke-width style)))
    result))

(defn- polygon-ink [polygons fill]
  (when (seq polygons)
    {:kind :path :matrix svg/identity-matrix :style {:fill fill :fill-rule "nonzero"}
     :segments (into [] (mapcat (fn [polygon]
                                  (let [[first-point & rest-points] (map point (array-seq polygon))]
                                    (concat [[:move first-point]] (map #(vector :line %) rest-points) [[:close]]))))
                     (array-seq polygons))}))

(defn- clipped-path [{:keys [style matrix segments]} {:keys [paths]} warn!]
  (let [{:keys [fill fill-rule stroke stroke-dasharray]} style
        project #(svg/project matrix %)
        error (/ tolerance (scale-bound matrix))
        subpaths (contours segments error)
        filled (when fill
                 (let [polygons (into-array (map #(integer-path (map project (:points %))) subpaths))]
                   (polygon-ink (intersection polygons paths fill-rule) fill)))
        stroked (when stroke
                  (if (seq stroke-dasharray)
                    (warn! "SVG dashed strokes intersecting a clip")
                    (let [outlines (outline subpaths style error)
                          polygons (into-array (map #(integer-path (map (comp project point) (array-seq %))) outlines))]
                      (polygon-ink (intersection polygons paths nil) stroke))))]
    (keep identity [filled stroked])))

(declare clip-items)

(defn- clip-item [{:keys [kind paths rule items matrix style text] :as item} clip warn! measure-text]
  (case kind
    :clip (let [local (clip-region paths rule)
                effective (if clip (intersection local (:paths clip) nil) local)]
            (when (seq effective)
              [(assoc item :items (clip-items items (region effective) warn! measure-text))]))
    :path (let [bounds (path-ink-bounds item)]
            (cond
              (or (nil? clip) (covers? clip bounds)) [item]
              (v/boxes-intersect? (:bounds clip) bounds) (clipped-path item clip warn!)))
    :image [(assoc item :clip clip)]
    :text (let [ink (:box (measure-text style text))]
            (when ink
              (let [{:keys [x y]} style
                    bounds (v/points-box (map #(svg/project matrix (v/translate [x y] %))
                                              (v/box-corners (into (vec (first ink)) (second ink)))))]
                (cond
                  (or (nil? clip) (covers? clip bounds)) [item]
                  (v/boxes-intersect? (:bounds clip) bounds) (warn! "SVG text intersecting a clip")))))))

(defn- clip-items [items clip warn! measure-text]
  (into [] (mapcat (fn [item]
                    (try
                      (clip-item item clip warn! measure-text)
                      (catch cljs.core.ExceptionInfo error
                        (warn! (ex-message error))))))
        items))

(defn prepare [items warn! measure-text]
  (clip-items items nil warn! measure-text))
