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

(declare clip-region)

(defn- region-paths [{:keys [kind matrix segments rule paths items]}]
  (if (= :clip kind)
    (intersection (clip-region items) (clip-region paths) nil)
    (let [project #(svg/project matrix %)
          paths (contours segments (/ tolerance (scale-bound matrix)))]
      (combine (.. clipper -ClipType -ctUnion)
               (into-array (map #(integer-path (map project (:points %))) paths)) nil rule))))

(defn- clip-region [paths]
  (let [polygons (mapcat (comp array-seq region-paths) paths)]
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
  (when-let [box (svg/path-bounds matrix segments)]
    (let [radius (if (:stroke style)
                 (* (scale-bound matrix) (:stroke-width style) 0.5
                    (case (:stroke-linejoin style)
                      "round" (if (= "square" (:stroke-linecap style)) (js/Math.sqrt 2) 1)
                      "bevel" (js/Math.sqrt 2)
                      (max (js/Math.sqrt 2) (:stroke-miterlimit style))))
                 0)]
      (mapv + box [(- radius) (- radius) radius radius]))))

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

(defn- polygon-segments [polygons]
  (into [] (mapcat (fn [polygon]
                    (let [[first-point & rest-points] (map point (array-seq polygon))]
                      (concat [[:move first-point]] (map #(vector :line %) rest-points) [[:close]]))))
        (array-seq polygons)))

(defn- polygon-ink [polygons fill]
  (when (seq polygons)
    {:kind :path :matrix svg/identity-matrix :style {:fill fill :fill-rule "nonzero"}
     :segments (polygon-segments polygons)}))

(defn- rgb-hex [channels]
  (str "#" (apply str (map #(.padStart (.toString (js/Math.round %) 16) 2 "0") channels))))

(defn- gradient-shades [stops minimum maximum]
  (let [[first-stop first-colour] (first stops)
        [last-stop last-colour] (peek stops)
        extended (->> (conj stops [(max last-stop maximum) last-colour])
                      (into [[(min first-stop minimum) first-colour]]))]
    (for [[[left a] [right b]] (partition 2 1 extended)
          :let [start (max minimum left) end (min maximum right)]
          :when (< start end)
          :let [fraction (/ (- end start) (- right left))
                delta (mapv - b a)
                bands (max 1 (js/Math.ceil (/ (* fraction (apply max (map abs delta))) 4)))]
          index (range bands)
          :let [edge (* (- end start) (/ index bands))
                mid (* (- end start) (/ (+ index 0.5) bands))
                weight (/ (- (+ start mid) left) (- right left))]]
      [(+ start edge) (rgb-hex (map + a (map #(* weight %) delta)))])))

(defn- linear-region [polygons {:keys [matrix axis stops]}]
  (when (and (seq polygons) (seq stops))
    (let [[from to] axis
          direction (v/displacement from to)
          length (v/len direction)
          inverse (svg/inverse matrix)]
      (cond
        (nil? inverse) (throw (ex-info "singular SVG gradient transforms" {}))
        (or (= 1 (count stops)) (zero? length)) [(polygon-ink polygons (rgb-hex (second (peek stops))))]
        :else
        (let [tangent (v/scale direction (/ 1 length))
              normal [(- (second tangent)) (first tangent)]
              coordinates (fn [p]
                            (let [delta (v/displacement from (svg/project inverse p))]
                              [(/ (v/inner-product delta tangent) length) (v/inner-product delta normal)]))
              [left top right bottom] (v/points-box (map coordinates (v/box-corners (:bounds (region polygons)))))
              epsilon (* 1e-6 (max 1 (- right left) (- bottom top)))
              place (fn [along across]
                      (svg/project matrix
                                   (v/translate from (v/translate (v/scale direction along) (v/scale normal across)))))
              shades (gradient-shades stops (- left epsilon) (+ right epsilon))]
          ;; Paint each shade over the previous one to keep antialiased strip
          ;; boundaries opaque in readers that render the paths separately.
          (into [(polygon-ink polygons (second (first shades)))]
                (keep (fn [[edge colour]]
                        (let [upper (- top epsilon)
                              lower (+ bottom epsilon)
                              end (+ right epsilon)
                              strip (integer-path [(place edge upper) (place end upper)
                                                   (place end lower) (place edge lower)])]
                          (polygon-ink (intersection polygons #js [strip] nil) colour))))
                (rest shades)))))))

(defn- radial-region [polygons {:keys [matrix circles stops]}]
  (when (and (seq polygons) (seq stops))
    (let [[[from start] [to end]] circles
          outer-ink (polygon-ink polygons (rgb-hex (second (peek stops))))]
      (cond
        (or (= 1 (count stops)) (zero? end)) [outer-ink]
        (= (first circles) (peek circles)) nil
        :else
        (let [radius (* (scale-bound matrix) end)
              arc-limit (js/Math.sqrt (/ (* 2 tolerance) radius))
              samples (min 512 (max 24 (js/Math.ceil (/ js/Math.PI arc-limit))))
              directions (mapv #(v/rotate-degrees [1 0] (/ (* % 360) samples)) (range samples))
              disc (fn [edge]
                     (let [center (curves/interpolate from to edge)
                           size (+ start (* edge (- end start)))]
                       (integer-path (map #(svg/project matrix (v/translate center (v/scale % size)))
                                          directions))))
              colour-inside (fn [[edge colour]]
                              (polygon-ink (intersection polygons #js [(disc edge)] nil) colour))
              shades (gradient-shades stops 0 1)
              bands (mapv (fn [[_ colour] [edge]] [edge colour]) shades (concat (rest shades) [[1]]))
              layers (cond-> (rseq bands) (pos? start) (concat [[0 (rgb-hex (second (first stops)))]]))]
          ;; Nest the discs so separate antialiased fills cannot expose the backdrop between bands.
          (into [outer-ink] (keep colour-inside) layers))))))

(defn- gradient-ink [{:keys [style matrix] :as item} clip warn!]
  (try
    (let [shape (region-paths (assoc item :rule (:fill-rule style)))
          polygons (if clip (intersection shape (:paths clip) nil) shape)
          gradient (update (:fill-gradient style) :matrix #(svg/multiply matrix %))]
      (if (:circles gradient) (radial-region polygons gradient) (linear-region polygons gradient)))
    (catch cljs.core.ExceptionInfo error (warn! (ex-message error)))))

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

(defn- clip-item [{:keys [kind paths items matrix style text] :as item} clip warn! measure-text]
  (case kind
    :clip (let [local (clip-region paths)
                effective (if clip (intersection local (:paths clip) nil) local)]
            (when (seq effective)
              ;; A compound clip needs the same resolved silhouette in the EMF
              ;; clip record as in the paths already clipped for other readers.
              (let [contours (if (and (= 1 (count paths)) (= :path (:kind (first paths)))) paths
                               [{:matrix svg/identity-matrix :segments (polygon-segments local)}])]
                [(assoc item :paths contours :items (clip-items items (region effective) warn! measure-text))])))
    :path (if (:fill-gradient style)
            (concat (gradient-ink item clip warn!)
                    (when (:stroke style)
                      (clip-item (update item :style dissoc :fill-gradient) clip warn! measure-text)))
            (when-let [bounds (path-ink-bounds item)]
              (cond
                (or (nil? clip) (covers? clip bounds)) [item]
                (v/boxes-intersect? (:bounds clip) bounds) (clipped-path item clip warn!))))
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
