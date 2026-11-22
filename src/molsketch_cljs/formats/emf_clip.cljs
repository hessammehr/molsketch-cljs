(ns molsketch-cljs.formats.emf-clip
  "Apply SVG clips to vector ink for readers that ignore EMF clip records."
  (:require ["clipper-lib" :as clipper]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.polygon-clip :refer [combine integer-path intersection point precision]]
            [molsketch-cljs.stroke :as stroke]
            [molsketch-cljs.formats.emf-svg :as svg]
            [molsketch-cljs.util :as v]))

(def ^:private tolerance 0.004)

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
    (let [radius (if (or (:stroke style) (:stroke-gradient style))
                 (* (scale-bound matrix) (:stroke-width style) 0.5
                    (case (:stroke-linejoin style)
                      "round" (if (= "square" (:stroke-linecap style)) (js/Math.sqrt 2) 1)
                      "bevel" (js/Math.sqrt 2)
                      (max (js/Math.sqrt 2) (:stroke-miterlimit style))))
                 0)]
      (mapv + box [(- radius) (- radius) radius radius]))))

(defn- square-cap [center direction radius]
  (let [[dx dy] direction
        along (v/scale direction radius)
        across (v/scale [(- dy) dx] radius)]
    (integer-path (for [[a b] [[-1 -1] [1 -1] [1 1] [-1 1]]]
                    (v/translate center (v/translate (v/scale along a) (v/scale across b)))))))

(defn- outline [contours style error]
  (let [{:keys [stroke-linecap stroke-linejoin stroke-width stroke-miterlimit]} style
        offset (clipper/ClipperOffset. stroke-miterlimit (* precision error))
        result #js []
        radius (/ stroke-width 2)
        join (case stroke-linejoin
               "round" (.. clipper -JoinType -jtRound)
               "bevel" (.. clipper -JoinType -jtSquare)
               (.. clipper -JoinType -jtMiter))
        cap (case stroke-linecap
              "round" (.. clipper -EndType -etOpenRound)
              "square" (.. clipper -EndType -etOpenSquare)
              (.. clipper -EndType -etOpenButt))
        squares (reduce (fn [squares {:keys [points closed? direction]}]
                          (let [points (vec (dedupe points))]
                            (cond
                              (> (count points) 1)
                              (do (.AddPath offset (integer-path points) join (if closed? (.. clipper -EndType -etClosedLine) cap))
                                  squares)
                              closed? squares
                              (= "round" stroke-linecap)
                              (do (.AddPath offset (integer-path points) (.. clipper -JoinType -jtRound) cap) squares)
                              (= "square" stroke-linecap)
                              (conj squares (square-cap (first points) (or direction [1 0]) radius))
                              :else squares)))
                        [] contours)]
    (.Execute offset result (* precision radius))
    (if (seq squares)
      (combine (.. clipper -ClipType -ctUnion) (into-array (into squares (array-seq result))) nil nil)
      result)))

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

(def ^:private periodic-band-limit 2048)

(defn- gradient-complexity-error []
  (ex-info "SVG repeating gradients with too many vector bands" {}))

(defn- periodic-stops [stops spread minimum maximum]
  (let [begin (js/Math.floor minimum)
        end (js/Math.ceil maximum)
        forward (into [[0 (second (first stops))]] (conj stops [1 (second (peek stops))]))
        backward (mapv (fn [[offset colour]] [(- 1 offset) colour]) (rseq forward))]
    (when (or (not (every? js/Number.isSafeInteger [begin end]))
              (> (* (- end begin) (count forward)) periodic-band-limit))
      (throw (gradient-complexity-error)))
    (into [] (mapcat (fn [period]
                       (map (fn [[offset colour]] [(+ period offset) colour])
                            (if (and (= spread "reflect") (odd? period)) backward forward))))
          (range begin end))))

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

(defn- visible-shades [stops spread minimum maximum]
  (if (= spread "pad")
    (gradient-shades stops minimum maximum)
    (let [stops (periodic-stops stops spread minimum maximum)
          shades (vec (take (inc periodic-band-limit) (gradient-shades stops minimum maximum)))]
      (when (> (count shades) periodic-band-limit) (throw (gradient-complexity-error)))
      shades)))

(defn- linear-region [polygons {:keys [matrix axis stops spread]}]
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
              shades (visible-shades stops spread (- left epsilon) (+ right epsilon))]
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

(defn- periodic-radial-range [polygons matrix [[from start] [to end]]]
  (let [growth (- end start)
        drift (v/distance from to)
        speed (- growth drift)
        inverse (svg/inverse matrix)]
    (when-not (pos? speed)
      (throw (ex-info "SVG repeating radial gradients with tangent focal circles" {})))
    (when-not inverse
      (throw (ex-info "singular SVG gradient transforms" {})))
    (let [minimum (/ (- start) growth)
          farthest (apply max (map #(v/distance from (svg/project inverse %))
                                   (v/box-corners (:bounds (region polygons)))))
          ;; Each circle encloses a disc centred on the focus of radius start + speed * t.
          maximum (max 1 (/ (- farthest start) speed))]
      [minimum maximum])))

(defn- radial-region [polygons {:keys [matrix circles stops spread]}]
  (when (and (seq polygons) (seq stops))
    (let [[[from start] [to end]] circles
          outer-ink (polygon-ink polygons (rgb-hex (second (peek stops))))]
      (cond
        (or (= 1 (count stops)) (zero? end)) [outer-ink]
        (= (first circles) (peek circles)) nil
        :else
        (let [padded? (= spread "pad")
              [minimum maximum] (if padded? [0 1] (periodic-radial-range polygons matrix circles))
              shades (vec (visible-shades stops spread minimum maximum))
              radius (* (scale-bound matrix) (+ start (* maximum (- end start))))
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
              bands (mapv (fn [[_ colour] [edge]] [edge colour]) shades (concat (rest shades) [[maximum]]))
              layers (cond-> (rseq bands) (and padded? (pos? start)) (concat [[0 (rgb-hex (second (first stops)))]]))
              outer-ink (if padded? outer-ink (assoc-in outer-ink [:style :fill] (second (peek shades))))]
          ;; Nest the discs so separate antialiased fills cannot expose the backdrop between bands.
          (into [outer-ink] (keep colour-inside) layers))))))

(defn- clipped-region [polygons clip]
  (if clip (intersection polygons (:paths clip) nil) polygons))

(defn- gradient-ink [polygons gradient matrix]
  (let [gradient (update gradient :matrix #(svg/multiply matrix %))]
    (if (:circles gradient) (radial-region polygons gradient) (linear-region polygons gradient))))

(defn- stroke-region [{:keys [matrix segments style]}]
  (let [error (/ tolerance (scale-bound matrix))
        dashes (stroke/dashed-contours (contours segments error) style)
        polygons (outline dashes style error)]
    (into-array (map #(integer-path (map (comp (partial svg/project matrix) point) (array-seq %)))
                     (array-seq polygons)))))

(defn- fill-items [{:keys [style matrix] :as item} clip warn!]
  (let [{:keys [fill fill-gradient fill-rule]} style]
    (cond
      (or fill-gradient (and fill clip))
      (try
        (let [polygons (clipped-region (region-paths (assoc item :rule fill-rule)) clip)]
          (if fill-gradient (gradient-ink polygons fill-gradient matrix)
              (when-let [ink (polygon-ink polygons fill)] [ink])))
        (catch cljs.core.ExceptionInfo error
          (warn! (ex-message error))
          nil))
      fill [(assoc item :style (select-keys style [:fill :fill-rule]))])))

(defn- vector-dashes? [{:keys [stroke-dasharray stroke-dashoffset stroke-path-length]}]
  (and (seq stroke-dasharray) (or (some? stroke-path-length) (not (zero? stroke-dashoffset))
                                 (some zero? stroke-dasharray))))

(defn- stroke-items [{:keys [style matrix] :as item} clip vector-dashes? warn!]
  (let [{:keys [stroke stroke-gradient]} style]
    (try
      (cond
        stroke-gradient (gradient-ink (clipped-region (stroke-region item) clip) stroke-gradient matrix)
        (and stroke (or clip vector-dashes?))
        (when-let [ink (polygon-ink (clipped-region (stroke-region item) clip) stroke)] [ink])
        stroke [(update item :style dissoc :fill :fill-gradient)])
      (catch cljs.core.ExceptionInfo error
        (warn! (ex-message error))
        nil))))

(defn- path-items [{:keys [style] :as item} clip warn!]
  (when-let [bounds (path-ink-bounds item)]
    (when (or (nil? clip) (v/boxes-intersect? (:bounds clip) bounds))
      (let [clip (when (and clip (not (covers? clip bounds))) clip)
            vector-dashes? (vector-dashes? style)]
        (if (or clip (:fill-gradient style) (:stroke-gradient style) vector-dashes? (:stroke-first? style))
          (let [fills (fill-items item clip warn!)
                strokes (stroke-items item clip vector-dashes? warn!)]
            (if (:stroke-first? style) (concat strokes fills) (concat fills strokes)))
          [item])))))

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
    :path (path-items item clip warn!)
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

(declare painted-region)

(defn- painted-item-paths [{:keys [kind paths items matrix style ink-box size] :as item}]
  (case kind
    :clip (array-seq (intersection (painted-region items) (clip-region paths) nil))
    :path (concat (when (or (:fill style) (:fill-gradient style))
                    (array-seq (region-paths (assoc item :rule (:fill-rule style)))))
                  (when (or (:stroke style) (:stroke-gradient style))
                    (array-seq (combine (.. clipper -ClipType -ctUnion) (stroke-region item) nil nil))))
    :image (let [[width height] size]
             [(integer-path (map #(svg/project matrix %) (v/box-corners [0 0 width height])))])
    :text (when-let [[a b] ink-box]
            (let [position [(:x style) (:y style)]
                  corners (v/box-corners (into a b))]
              [(integer-path (map #(svg/project matrix (v/translate position %)) corners))]))
    nil))

(defn- painted-region [items]
  (combine (.. clipper -ClipType -ctUnion) (into-array (mapcat painted-item-paths items)) nil nil))

(defn painted-polygons
  "Return outlines of the painted region after clipping, with separate contours for holes."
  [items]
  (mapv #(mapv point (array-seq %)) (array-seq (painted-region items))))
