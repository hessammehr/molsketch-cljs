(ns molsketch-cljs.formats.emf-clip
  "Resolve SVG clips and binary masks into vector ink."
  (:require [clojure.string :as str]
            ["clipper-lib" :as clipper]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.polygon-clip :refer [combine integer-path intersection point precision]]
            [molsketch-cljs.stroke :as stroke]
            [molsketch-cljs.formats.emf-svg :as svg]
            [molsketch-cljs.util :as v]))

(def ^:private tolerance 0.004)
(def ^:private css-pixel-in-points (/ 72 96))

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

(defn- region-paths [{:keys [matrix segments rule]}]
  (let [project #(svg/project matrix %)
        paths (contours segments (/ tolerance (scale-bound matrix)))]
    (combine (.. clipper -ClipType -ctUnion)
             (into-array (map #(integer-path (map project (:points %))) paths)) nil rule)))

(defn- clip-region [paths outline-text]
  (let [polygons (mapcat (fn [{:keys [kind items paths] :as child}]
                           (case kind
                             :clip (array-seq (intersection (clip-region items outline-text)
                                                            (clip-region paths outline-text) nil))
                             :text (if outline-text
                                     (some-> (outline-text child) region-paths array-seq)
                                     (throw (ex-info "SVG text clips require font outlines" {})))
                             (array-seq (region-paths child))))
                         paths)]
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
    (let [radius (if (some style [:stroke :stroke-gradient :stroke-pattern])
                 (* (if (:non-scaling-stroke? style) css-pixel-in-points (scale-bound matrix))
                    (:stroke-width style) 0.5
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

(defn- round-outline [contours linecap radius error]
  (let [offset (clipper/ClipperOffset. 2 (* precision error))
        result #js []
        cap (case linecap
              "round" (.. clipper -EndType -etOpenRound)
              "square" (.. clipper -EndType -etOpenSquare)
              (.. clipper -EndType -etOpenButt))]
    (doseq [{:keys [points closed?]} contours
            :when (or (> (count points) 1) (and (not closed?) (= "round" linecap)))]
      (.AddPath offset (integer-path points) (.. clipper -JoinType -jtRound)
                (if closed? (.. clipper -EndType -etClosedLine) cap)))
    (.Execute offset result (* precision radius))
    result))

(defn- end-caps [{:keys [points closed? direction]}]
  (when-not closed?
    (if (= 1 (count points))
      [[(first points) (or direction [1 0])]]
      [[(first points) (v/normalize (v/displacement (first points) (second points)) 1)]
       [(peek points) (v/normalize (apply v/displacement (take-last 2 points)) 1)]])))

(defn- union [paths]
  (combine (.. clipper -ClipType -ctUnion) (into-array paths) nil nil))

(defn- solid-path [points]
  (let [path (integer-path points)]
    (if (clipper/Clipper.Orientation path) path (.reverse path))))

(defn- outline [contours style error]
  (let [{:keys [stroke-linecap stroke-linejoin stroke-width stroke-miterlimit]} style
        radius (/ stroke-width 2)
        contours (mapv (fn [{:keys [points closed?] :as contour}]
                         (let [points (vec (dedupe points))]
                           (assoc contour :points (if (and closed? (> (count points) 1) (= (first points) (peek points)))
                                                    (pop points) points))))
                       contours)]
    (if (= "round" stroke-linejoin)
      (let [result (round-outline contours stroke-linecap radius error)
            dots (when (= "square" stroke-linecap)
                   (mapcat end-caps (filter #(= 1 (count (:points %))) contours)))]
        (if (seq dots)
          (union (concat (array-seq result) (map (fn [[at direction]] (square-cap at direction radius)) dots)))
          result))
      (let [miter (when-not (= "bevel" stroke-linejoin) stroke-miterlimit)
            strips-and-joins (mapcat (fn [{:keys [points closed?]}]
                                       (when (> (count points) 1)
                                         (map solid-path (crossings/angular-stroke points stroke-width closed? miter))))
                                     contours)
            caps (case stroke-linecap
                   "square" (map (fn [[at direction]] (square-cap at direction radius)) (mapcat end-caps contours))
                   "round" (array-seq (round-outline (map (fn [[at _]] {:points [at]}) (mapcat end-caps contours))
                                                     "round" radius error))
                   nil)]
        ;; Clipper's square join stays a full radius from the vertex. Union the
        ;; actual bevel or miter with the two stroke strips instead.
        (union (concat strips-and-joins caps))))))

(defn- polygon-segments [polygons]
  (into [] (mapcat (fn [polygon]
                    (let [[first-point & rest-points] (map point (array-seq polygon))]
                      (concat [[:move first-point]] (map #(vector :line %) rest-points) [[:close]]))))
        (array-seq polygons)))

(defn- polygon-clip-path [polygons]
  [{:matrix svg/identity-matrix :segments (polygon-segments polygons)}])

(defn- polygon-ink [polygons fill]
  (when (and fill (seq polygons))
    {:kind :path :matrix svg/identity-matrix :style {:fill fill :fill-rule "nonzero"}
     :segments (polygon-segments polygons)}))

(defn- rgb-hex [channels]
  (when channels
    (str "#" (apply str (map #(.padStart (.toString (js/Math.round %) 16) 2 "0") channels)))))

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

(defn- colour-distance [a b]
  (apply max (map #(abs (- %1 %2)) a b)))

(defn- srgb-bands [sample start end distance]
  (let [bands (max 1 (js/Math.ceil (/ distance 4)))]
    (for [index (range bands)]
      [(+ start (* (- end start) (/ index bands)))
       (sample (+ start (* (- end start) (/ (+ index 0.5) bands))))])))

(defn- linear-rgb-bands [sample start end a b]
  ;; Equal steps in light intensity leave conspicuous bands near black.
  ;; Subdivide until each band's displayed RGB channels are close.
  (lazy-seq
   (let [middle (+ start (/ (- end start) 2))
         colour (sample middle)]
     (if (and (< start middle end) (> (colour-distance a b) 4))
       (concat (linear-rgb-bands sample start middle a colour)
               (linear-rgb-bands sample middle end colour b))
       (list [start colour])))))

(defn- span-shades [linear? [left a] [right b] start end]
  (if-not a
    [[start nil]]
    (let [linear-span? (and linear? (not= a b))
          from (if linear-span? (mapv svg/srgb->linear a) a)
          to (if linear-span? (mapv svg/srgb->linear b) b)
          delta (mapv - to from)
          sample (fn [offset]
                   (let [weight (/ (- offset left) (- right left))
                         colour (mapv #(+ %1 (* weight %2)) from delta)]
                     (if linear-span? (mapv svg/linear->srgb colour) colour)))]
      (if linear-span?
        (linear-rgb-bands sample start end (sample start) (sample end))
        (srgb-bands sample start end (* (/ (- end start) (- right left)) (colour-distance a b)))))))

(defn- gradient-shades [stops interpolation minimum maximum]
  (let [[first-stop first-colour] (first stops)
        [last-stop last-colour] (peek stops)
        extended (->> (conj stops [(max last-stop maximum) last-colour])
                      (into [[(min first-stop minimum) first-colour]]))
        linear? (= "linearRGB" interpolation)]
    (for [[[left :as from] [right :as to]] (partition 2 1 extended)
          :let [start (max minimum left) end (min maximum right)]
          :when (< start end)
          [edge colour] (span-shades linear? from to start end)]
      [edge (rgb-hex colour)])))

(defn- shade-bands [shades maximum]
  (mapv (fn [[start colour] [end]] [start end colour]) shades (concat (rest shades) [[maximum]])))

(defn- cut-transparent-bands [polygons bands opening]
  (let [holes (into-array (mapcat (fn [[start end colour]]
                                   (when-not colour (array-seq (opening start end))))
                                 bands))]
    (if (seq holes)
      (combine (.. clipper -ClipType -ctDifference) polygons holes nil)
      polygons)))

(defn- visible-shades [{:keys [stops spread interpolation]} minimum maximum]
  (if (= spread "pad")
    (gradient-shades stops interpolation minimum maximum)
    (let [stops (periodic-stops stops spread minimum maximum)
          shades (vec (take (inc periodic-band-limit) (gradient-shades stops interpolation minimum maximum)))]
      (when (> (count shades) periodic-band-limit) (throw (gradient-complexity-error)))
      shades)))

(defn- linear-region [polygons {:keys [matrix axis stops] :as gradient}]
  (when (and (seq polygons) (seq stops))
    (let [[from to] axis
          direction (v/displacement from to)
          length (v/len direction)
          inverse (svg/inverse matrix)]
      (cond
        (nil? inverse) (throw (ex-info "singular SVG gradient transforms" {}))
        (or (= 1 (count stops)) (zero? length))
        (when-let [ink (polygon-ink polygons (rgb-hex (second (peek stops))))] [ink])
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
              end (+ right epsilon)
              shades (vec (visible-shades gradient (- left epsilon) end))
              upper (- top epsilon)
              lower (+ bottom epsilon)
              strip (fn [start end]
                      #js [(integer-path [(place start upper) (place end upper)
                                         (place end lower) (place start lower)])])
              polygons (cut-transparent-bands polygons (shade-bands shades end) strip)
              initial (polygon-ink polygons (second (first shades)))]
          ;; Paint each shade over the previous one to keep antialiased strip
          ;; boundaries opaque in readers that render the paths separately.
          (into (cond-> [] initial (conj initial))
                (keep (fn [[edge colour]]
                        (when colour (polygon-ink (intersection polygons (strip edge end) nil) colour))))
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

(defn- radial-region [polygons {:keys [matrix circles stops spread] :as gradient}]
  (when (and (seq polygons) (seq stops))
    (let [[[from start] [to end]] circles
          outside (rgb-hex (second (peek stops)))]
      (cond
        (or (= 1 (count stops)) (zero? end)) (when-let [ink (polygon-ink polygons outside)] [ink])
        (= (first circles) (peek circles)) nil
        :else
        (let [padded? (= spread "pad")
              [minimum maximum] (if padded? [0 1] (periodic-radial-range polygons matrix circles))
              shades (vec (visible-shades gradient minimum maximum))
              radius (* (scale-bound matrix) (+ start (* maximum (- end start))))
              arc-limit (js/Math.sqrt (/ (* 2 tolerance) radius))
              samples (min 512 (max 24 (js/Math.ceil (/ js/Math.PI arc-limit))))
              directions (mapv #(v/rotate-degrees [1 0] (/ (* % 360) samples)) (range samples))
              disc (fn [edge]
                     (let [center (curves/interpolate from to edge)
                           size (+ start (* edge (- end start)))]
                       (integer-path (map #(svg/project matrix (v/translate center (v/scale % size)))
                                          directions))))
              outside (if padded? outside (second (peek shades)))
              bands (shade-bands shades maximum)
              inner (when (and padded? (pos? start)) [[nil 0 (rgb-hex (second (first stops)))]])
              regions (concat inner bands [[maximum nil outside]])
              opening (fn [from to]
                        (let [outer (if to #js [(disc to)] polygons)]
                          (if from
                            (combine (.. clipper -ClipType -ctDifference) outer #js [(disc from)] nil)
                            outer)))
              polygons (cut-transparent-bands polygons regions opening)
              layers (reverse (concat inner bands))
              outer-ink (polygon-ink polygons outside)]
          ;; Nest the discs so separate antialiased fills cannot expose the backdrop between bands.
          (into (cond-> [] outer-ink (conj outer-ink))
                (keep (fn [[_ edge colour]]
                        (when colour (polygon-ink (intersection polygons #js [(disc edge)] nil) colour))))
                layers))))))

(defn- clipped-region [polygons clip]
  (if clip (intersection polygons (:paths clip) nil) polygons))

(defn- sampled-ink [polygons sample effect]
  (when (seq polygons)
    [{:kind :sampled-paint :region (region polygons) :sample sample :effect effect}]))

(defn- sample-gradient [polygons gradient]
  (when (seq polygons)
    (when-not (svg/inverse (:matrix gradient))
      (throw (ex-info "singular SVG gradient transforms" {})))
    (when-let [sample (svg/gradient-sample gradient)]
      (sampled-ink polygons sample :gradient))))

(defn- gradient-ink [polygons gradient matrix]
  (let [gradient (update gradient :matrix #(svg/multiply matrix %))]
    (cond
      (:alpha-stops gradient) (sample-gradient polygons gradient)
      (:circles gradient) (radial-region polygons gradient)
      :else (linear-region polygons gradient))))

(defn- gradient-alpha-stops [{:keys [alpha-stops stops]}]
  (or alpha-stops (mapv (fn [[offset rgb]] [offset (or rgb [0 0 0]) (if rgb 1 0)]) stops)))

(def ^:private pattern-tile-limit 4096)

(defn- transform-item [matrix {:keys [kind] :as item}]
  (let [transform (partial transform-item matrix)
        transform-all #(mapv transform %)]
    (case kind
      :opacity-group (update item :items transform-all)
      :clip (-> item (update :paths transform-all) (update :items transform-all))
      :mask (-> item (update :area transform) (update :mask-items transform-all) (update :items transform-all))
      :svg-color-filter (-> item (update :area transform) (update :items transform-all))
      (:svg-shadow :svg-blur) (-> item (update :matrix #(svg/multiply matrix %))
                                  (update :area transform) (update :items transform-all))
      (update item :matrix #(svg/multiply matrix %)))))

(defn- pattern-tiles [polygons {:keys [size items] :as pattern} parent budget]
  (when (and (seq polygons) (seq items))
    (let [matrix (svg/multiply parent (:matrix pattern))
          inverse (or (svg/inverse matrix) (throw (ex-info "singular SVG pattern transforms" {})))
          [w h] size
          [l t r b] (v/points-box (map #(svg/project inverse %) (v/box-corners (:bounds (region polygons)))))
          [i j] (mapv js/Math.floor [(/ l w) (/ t h)])
          [end-i end-j] (mapv js/Math.ceil [(/ r w) (/ b h)])
          tiles (* (- end-i i) (- end-j j))]
      (when (or (not (every? js/Number.isSafeInteger [i j end-i end-j])) (> tiles @budget))
        (throw (ex-info "SVG patterns exceeding the vector tile limit" {})))
      (vswap! budget - tiles)
      (vec (for [row (range j end-j) col (range i end-i)
                 :let [local (svg/multiply matrix (svg/translation (* col w) (* row h)))
                       boundary (integer-path (map #(svg/project local %) (v/box-corners [0 0 w h])))
                       visible (intersection polygons #js [boundary] nil)]
                 :when (seq visible)]
             [local visible])))))

(defn- stroke-region [{:keys [matrix segments style]}]
  (let [error (/ tolerance (scale-bound matrix))
        local-paths (contours segments error)
        fixed? (:non-scaling-stroke? style)
        project (partial svg/project matrix)
        ;; Compute fixed-width dashes and joins in the outer SVG viewport.
        paths (if fixed? (map #(update % :points (partial mapv project)) local-paths) local-paths)
        style (if fixed?
                (-> style
                    (update :stroke-width * css-pixel-in-points)
                    (update :stroke-dashoffset * css-pixel-in-points)
                    (update :stroke-dasharray #(mapv (partial * css-pixel-in-points) %)))
                style)
        dashes (stroke/dashed-contours paths style)
        polygons (outline dashes style (if fixed? tolerance error))
        to-page (if fixed? point (comp project point))]
    (into-array (map #(integer-path (map to-page (array-seq %)))
                     (array-seq polygons)))))

(defn stroke-box [item]
  (let [points (mapcat #(map point (array-seq %)) (array-seq (stroke-region item)))]
    (when (seq points) (v/points-box points))))

(declare mask-region mask-layers)

(defn- soft-mask [description]
  (throw (ex-info description {:soft-mask? true})))

(defn- mask-operation [type colour]
  (if (= type :alpha)
    (.. clipper -ClipType -ctUnion)
    (case colour
      "#ffffff" (.. clipper -ClipType -ctUnion)
      "#000000" (.. clipper -ClipType -ctDifference)
      (soft-mask "SVG luminance masks with intermediate colours"))))

(defn- mask-gradient [{:keys [stops] :as gradient} type]
  (when (:alpha-stops gradient)
    (soft-mask "SVG masks with gradual gradient opacity"))
  (if (= type :alpha)
    (assoc gradient :stops (mapv (fn [[offset colour]] [offset (when colour [255 255 255])]) stops))
    (do
      (when (or (some (fn [[_ colour]] (and colour (not (#{[0 0 0] [255 255 255]} colour)))) stops)
                (some (fn [[[left a] [right b]]] (and (< left right) (not= a b))) (partition 2 1 stops)))
        (soft-mask "SVG luminance masks with intermediate gradient colours"))
      gradient)))

(defn- composite-mask [layers]
  (reduce (fn [visible [operation polygons]]
            (if (or (empty? polygons) (and (empty? visible) (= operation (.. clipper -ClipType -ctDifference))))
              visible
              (combine operation visible polygons nil)))
          #js [] layers))

(defn- tiled-mask-layers [polygons matrix pattern type {:keys [pattern-budget] :as options}]
  (let [tiles (for [[local visible] (pattern-tiles polygons pattern matrix pattern-budget)]
                (vec (for [child (:items pattern)
                           [operation ink] (mask-layers (transform-item local child) type options)]
                       [operation (intersection ink visible nil)])))
        revealed (into-array (mapcat (comp array-seq composite-mask) tiles))]
    ;; Each tile replaces previous mask paint only where it is opaque.
    ;; Compose tiles locally to avoid repeatedly clipping the whole mask.
    (if (= type :alpha)
      [[(.. clipper -ClipType -ctUnion) revealed]]
      (let [coverage (into-array (mapcat (fn [layers] (mapcat (comp array-seq second) layers)) tiles))]
        [[(.. clipper -ClipType -ctDifference) coverage]
         [(.. clipper -ClipType -ctUnion) revealed]]))))

(defn- mask-paint-layers [polygons matrix colour gradient pattern type options]
  (cond
    (map? colour) (soft-mask "SVG masks with partly transparent solid paint")
    colour [[(mask-operation type colour) polygons]]
    gradient (mapcat #(mask-layers % type options)
                     (gradient-ink polygons (mask-gradient gradient type) matrix))
    pattern (if (:opacity pattern)
              (soft-mask "SVG masks with partly transparent patterns")
              (tiled-mask-layers polygons matrix pattern type options))))

(defn- mask-path-layers [{:keys [matrix style] :as item} type options]
  (let [{:keys [fill fill-gradient fill-pattern stroke stroke-gradient stroke-pattern fill-rule stroke-first?]} style
        fills (when (or fill fill-gradient fill-pattern)
                (mask-paint-layers (region-paths (assoc item :rule fill-rule)) matrix fill fill-gradient fill-pattern type options))
        strokes (when (or stroke stroke-gradient stroke-pattern)
                  (mask-paint-layers (stroke-region item) matrix stroke stroke-gradient stroke-pattern type options))]
    (if stroke-first? (concat strokes fills) (concat fills strokes))))

(defn- mask-layers [{:keys [kind paths items] :as item} type {:keys [outline-mask-text] :as options}]
  (case kind
    :path (mask-path-layers item type options)
    :text (if outline-mask-text
            (when-let [path (outline-mask-text item)] (mask-path-layers path type options))
            (throw (ex-info "SVG text masks require font outlines" {})))
    :opacity-group (soft-mask "SVG masks with partly transparent groups")
    (:svg-shadow :svg-blur :svg-color-filter) (soft-mask "SVG masks with filters")
    (:clip :mask) (let [extent (if (= kind :clip) (clip-region paths outline-mask-text) (mask-region item options))]
                    (for [child items
                          [operation polygons] (mask-layers child type options)]
                      [operation (intersection polygons extent nil)]))
    :image (soft-mask "SVG masks with raster content")))

(defn- mask-region [{:keys [type mask-items area]} options]
  (let [visible (composite-mask (mapcat #(mask-layers % type options) mask-items))]
    (intersection visible (region-paths area) nil)))

(declare clip-items)

(defn- solid-sample [polygons colour]
  (let [packed (js/parseInt (subs colour 1) 16)
        rgb (mapv #(bit-and 255 (unsigned-bit-shift-right packed %)) [16 8 0])]
    (mapv #(assoc % :solid-colour colour) (sampled-ink polygons (constantly [rgb 1]) :solid))))

(defn- join-layer-ink [items]
  (let [colour (get-in (first items) [:style :fill])
        sampled-colour (:solid-colour (first items))]
    ;; One fill across abutting tiles prevents translucent antialias seams.
    (cond
      (and sampled-colour (next items) (every? #(= sampled-colour (:solid-colour %)) items))
      (solid-sample (combine (.. clipper -ClipType -ctUnion)
                             (into-array (mapcat (comp array-seq :paths :region) items)) nil nil)
                    sampled-colour)
      (and colour (next items)
           (every? #(and (= :path (:kind %)) (= colour (get-in % [:style :fill]))
                         (nil? (get-in % [:style :stroke]))) items))
      (let [polygons (into-array (mapcat #(array-seq (region-paths (assoc % :rule (get-in % [:style :fill-rule])))) items))
            joined (combine (.. clipper -ClipType -ctUnion) polygons nil nil)]
        (when-let [ink (polygon-ink joined colour)] [ink]))
      :else items)))

(defn- pattern-ink [polygons {:keys [items opacity] :as pattern} matrix options]
  (let [tiles (mapv (fn [[local visible]] [local (region visible)])
                    (pattern-tiles polygons pattern matrix (:pattern-budget options)))
        options (cond-> (assoc options :pattern-tile? true)
                  opacity (assoc :sample-paints? true))
        ;; Tiles are disjoint, so each source layer can join across tile edges.
        paint-layer (fn [item]
                      (join-layer-ink
                        (into [] (mapcat (fn [[local clip]]
                                          (clip-items [(transform-item local item)] clip options))) tiles)))
        ink (into [] (mapcat paint-layer) items)]
    (if (and opacity (seq ink))
      [{:kind :opacity-group :effect :pattern :opacity opacity :items ink}]
      ink)))

(defn- paint-items [polygons matrix colour gradient pattern {:keys [sample-paints?] :as options}]
  (cond
    pattern (pattern-ink polygons pattern matrix options)
    (and gradient sample-paints?)
    (when-let [stops (seq (gradient-alpha-stops gradient))]
      (sample-gradient polygons (assoc gradient :alpha-stops (vec stops) :matrix (svg/multiply matrix (:matrix gradient)))))
    gradient (gradient-ink polygons gradient matrix)
    (map? colour) (sampled-ink polygons (constantly [(:rgb colour) (:opacity colour)]) :solid)
    (and colour sample-paints?) (solid-sample polygons colour)
    :else (when-let [ink (polygon-ink polygons colour)] [ink])))

(defn- fill-items [{:keys [style matrix] :as item} clip {:keys [warn! sample-paints?] :as options}]
  (let [{:keys [fill fill-gradient fill-pattern fill-rule]} style]
    (cond
      (or fill-gradient fill-pattern (map? fill) (and fill (or clip sample-paints?)))
      (try
        (let [polygons (clipped-region (region-paths (assoc item :rule fill-rule)) clip)]
          (paint-items polygons matrix fill fill-gradient fill-pattern options))
        (catch cljs.core.ExceptionInfo error
          (warn! (ex-message error))
          nil))
      fill [(assoc item :style (select-keys style [:fill :fill-rule]))])))

(defn- vector-dashes? [{:keys [stroke-dasharray stroke-dashoffset stroke-path-length]}]
  (and (seq stroke-dasharray) (or (some? stroke-path-length) (not (zero? stroke-dashoffset))
                                 (some zero? stroke-dasharray))))

(defn- custom-miter? [{:keys [stroke-linejoin stroke-miterlimit]}]
  (and (some? stroke-miterlimit) (not= 4 stroke-miterlimit)
       (not (#{"round" "bevel"} stroke-linejoin))))

(defn- stroke-items [{:keys [style matrix] :as item} clip outline-stroke? {:keys [warn!] :as options}]
  (let [{:keys [stroke stroke-gradient stroke-pattern]} style]
    (try
      (cond
        (or stroke-gradient stroke-pattern (map? stroke) (and stroke (or clip outline-stroke?)))
        (paint-items (clipped-region (stroke-region item) clip) matrix stroke stroke-gradient stroke-pattern options)
        stroke [(update item :style dissoc :fill :fill-gradient :fill-pattern)])
      (catch cljs.core.ExceptionInfo error
        (warn! (ex-message error))
        nil))))

(defn- path-items [{:keys [style] :as item} clip {:keys [sample-paints?] :as options}]
  (when-let [bounds (path-ink-bounds item)]
    (when (or (nil? clip) (v/boxes-intersect? (:bounds clip) bounds))
      (let [clip (when (and clip (not (covers? clip bounds))) clip)
            outline-stroke? (or sample-paints? (:non-scaling-stroke? style)
                                (vector-dashes? style) (custom-miter? style))]
        (if (or clip outline-stroke? (map? (:fill style)) (map? (:stroke style))
                (some style [:fill-gradient :stroke-gradient :fill-pattern :stroke-pattern :stroke-first?]))
          (let [fills (fill-items item clip options)
                strokes (stroke-items item clip outline-stroke? options)]
            (if (:stroke-first? style) (concat strokes fills) (concat fills strokes)))
          [item])))))

(defn- clip-group [items local paths clip options]
  (let [effective (clipped-region local clip)]
    (when (seq effective)
      ;; Readers that honor the EMF clip record need the same outline as the vector paths.
      (let [contours (if (and (= 1 (count paths)) (= :path (:kind (first paths)))) paths
                       (polygon-clip-path local))]
        [{:kind :clip :paths contours :items (clip-items items (region effective) options)}]))))

(defn- font-outline [style ^js fonts]
  (let [{:keys [family bold? italic?]} (svg/font-settings style)
        group (case (str/lower-case family)
                ("arial" "helvetica" "sans-serif" "liberation sans") "sans"
                ("times new roman" "times" "serif" "liberation serif") "serif"
                nil)
        face (cond (and bold? italic?) "BoldItalic" bold? "Bold" italic? "Italic" :else "Regular")]
    (when-let [family (and group (aget fonts group))] (aget family face))))

(defn- project-segment [project [command data :as segment]]
  (case command
    :close segment
    :cubic [command (mapv project data)]
    [command (project data)]))

(defn- glyph-path [{:keys [style] :as item} {:keys [glyphs underline-box]} ^js face]
  (let [{:keys [x y font-size]} style
        scale (/ font-size (.-units face))
        table (.-glyphs face)
        outlines (mapv #(aget table (str (:character %))) glyphs)]
    (when (every? some? outlines)
      (let [segments (into [] cat (map (fn [{offset :x} path]
                                         (let [project (partial svg/project [scale 0 0 (- scale) (+ x offset) y])]
                                           (map (partial project-segment project) (svg/path-segments path))))
                                       glyphs outlines))
            segments (if underline-box
                       (let [box (into (first underline-box) (second underline-box))
                             [a b c d] (map #(v/translate [x y] %) (v/box-corners box))]
                         (into segments [[:move a] [:line b] [:line c] [:line d] [:close]]))
                       segments)]
        (assoc item :kind :path :segments segments)))))

(defn- outline-text [item measurement fonts]
  (when-let [face (and fonts (font-outline (:style item) fonts))]
    (glyph-path item measurement face)))

(defn- outline-clip-text [{:keys [style text] :as item} {:keys [measure-text outline-fonts need-outlines! warn!]} mask?]
  (let [{:keys [box] :as measurement} (measure-text style text)]
    (when box
      (or (outline-text item measurement outline-fonts)
          (let [description "SVG text clipping geometry in fonts or scripts without vector outlines"]
            (cond
              (and (nil? outline-fonts) need-outlines!) (need-outlines!)
              ;; An unknown mask layer can either reveal paint or knock a hole in it.
              mask? (throw (ex-info description {}))
              :else (warn! description))
            nil)))))

(defn- outline-or-live [item measurement clip outlined?
                        {:keys [outline-fonts need-outlines! warn! pattern-tile? sample-paints?] :as options}]
  (let [style (:style item)]
    (or (when-let [path (outline-text item measurement outline-fonts)]
          (into [] (path-items path clip options)))
        (do
          (if (and (nil? outline-fonts) need-outlines!) (need-outlines!)
            (warn! (str (if outlined? "outlined" "clipped") " SVG text in fonts or scripts without vector outlines")))
          (when (and (not sample-paints?) (string? (:fill style)))
            ;; A live-text fallback needs the native clip even in a pattern tile.
            (if (and clip pattern-tile?) [{:kind :clip :paths (polygon-clip-path (:paths clip)) :items [item]}]
              [item]))))))

(defn- text-ink [{:keys [matrix style text] :as item} clip
                 {:keys [measure-text sample-paints?] :as options}]
  (let [{ink :box :as measurement} (measure-text style text)]
    (when ink
      (let [{:keys [x y]} style
            outlined? (or sample-paints? (map? (:fill style))
                          (some style [:stroke :fill-gradient :stroke-gradient :fill-pattern :stroke-pattern]))
            bounds (v/points-box (map #(svg/project matrix (v/translate [x y] %))
                                      (v/box-corners (into (vec (first ink)) (second ink)))))]
        (cond
          outlined? (outline-or-live item measurement clip outlined? options)
          (or (nil? clip) (covers? clip bounds)) [item]
          (v/boxes-intersect? (:bounds clip) bounds)
          (outline-or-live item measurement clip outlined? options))))))

(defn- soft-mask-items [{:keys [items mask-items area] :as item} clip options]
  (let [extent (clipped-region (region-paths area) clip)
        options (assoc options :sample-paints? true)]
    (when (seq extent)
      ;; Enforce the mask's extent on the matte only, so its edge coverage is applied once.
      (let [matte (clip-items mask-items (region extent) options)
            content (when (seq matte) (clip-items items nil options))]
        (when (seq content)
          [(assoc item :kind :soft-mask :mask-items matte :items content)])))))

(defn- mask-items [item clip options]
  (try
    (let [mask (mask-region item (assoc options :outline-mask-text #(outline-clip-text % options true)))]
      (clip-group (:items item) mask nil clip options))
    (catch cljs.core.ExceptionInfo error
      (if (:soft-mask? (ex-data error))
        (soft-mask-items item clip options)
        (throw error)))))

(defn- blur-input-region [{:keys [paths bounds]} local [sx sy]]
  (when bounds
    (let [pixels (mapcat array-seq (array-seq paths))
          local-bounds (v/points-box (map #(svg/project local (point %)) pixels))
          pad-x (+ 0.75 (* 4 sx))
          pad-y (+ 0.75 (* 4 sy))
          padded (mapv + local-bounds [(- pad-x) (- pad-y) pad-x pad-y])]
      ;; SourceGraphic can contribute ink from outside the filter crop.
      (region #js [(integer-path (v/box-corners padded))]))))

(defn- convolution-items [{[a b c d :as primitive] :matrix :keys [kind area items offset deviation] :as item} clip options]
  (let [sx (js/Math.hypot a b) sy (js/Math.hypot c d)
        ;; Work in the filter axes at approximately the final physical scale.
        matrix (when (and (pos? sx) (pos? sy)) (svg/multiply primitive [(/ 1 sx) 0 0 (/ 1 sy) 0 0]))
        offset (mapv * offset [sx sy])
        deviation (mapv * deviation [sx sy])]
    (when-let [local (and matrix (svg/inverse matrix))]
      (when-not (every? js/Number.isFinite (concat local offset deviation))
        (throw (ex-info (if (= kind :svg-shadow) "SVG shadows outside the supported coordinate range"
                          "SVG blurs outside the supported coordinate range") {})))
      (let [transform (partial transform-item local)
            output (if (= kind :svg-blur) (region (clipped-region (region-paths area) clip)) clip)
            input (if (= kind :svg-blur)
                    (blur-input-region output local deviation)
                    (region (region-paths (transform area))))
            content (when (:bounds input)
                      (clip-items (mapv transform items) input (assoc options :sample-paints? true)))]
        (when (seq content)
          [(assoc (dissoc item :area) :items content :matrix matrix
                  :clip output :offset offset :deviation deviation)])))))

(defn- clip-item [{:keys [kind paths items] :as item} clip options]
  (case kind
    :opacity-group (let [children (clip-items items clip (assoc options :sample-paints? true))]
                     (when (seq children) [(assoc item :items children)]))
    :clip (clip-group items (clip-region paths #(outline-clip-text % options false)) paths clip options)
    :mask (mask-items item clip options)
    (:svg-shadow :svg-blur) (convolution-items item clip options)
    :svg-color-filter (let [extent (region (clipped-region (region-paths (:area item)) clip))]
                        (when (:bounds extent)
                          [(assoc (dissoc item :area) :clip extent
                                  :items (clip-items items nil (assoc options :sample-paints? true)))]))
    :path (path-items item clip options)
    :image [(assoc item :clip clip)]
    :text (text-ink item clip options)))

(defn- clip-items [items clip {:keys [warn!] :as options}]
  (into [] (mapcat (fn [item]
                    (try
                      (clip-item item clip options)
                      (catch cljs.core.ExceptionInfo error
                        (warn! (ex-message error))))))
        items))

(defn prepare [items warn! measure-text & [options]]
  (clip-items items nil (assoc options :warn! warn! :measure-text measure-text :pattern-budget (volatile! pattern-tile-limit))))

(declare painted-region)

(defn- painted-mask-region [{:keys [type mask-items area] :as item} pattern-budget]
  (try
    (mask-region item {:pattern-budget pattern-budget})
    (catch cljs.core.ExceptionInfo error
      (if (and (= type :alpha) (:soft-mask? (ex-data error))
               ;; Leave glyph counters and image transparency to the image sampler.
               (not-any? #(and (map? %) (#{:text :image} (:kind %))) (tree-seq coll? seq mask-items)))
        (intersection (painted-region mask-items pattern-budget) (region-paths area) nil)
        (throw error)))))

(defn- gradient-coverage [{:keys [stops alpha-stops] :as gradient}]
  (let [white [255 255 255]]
    (cond
      (some (fn [[_ _ opacity]] (zero? opacity)) alpha-stops)
      (let [[_ rgb start] (first alpha-stops)
            [_ last-rgb end] (peek alpha-stops)
            padded (into [[0 rgb start]] (conj alpha-stops [1 last-rgb end]))
            transitions (for [[[left _ a] [right _ b]] (partition 2 1 padded) :when (< left right)]
                          [left (when (pos? (max a b)) white)])
            edges (reduce (fn [result [offset colour]]
                            (let [previous (second (peek result))]
                              (if (= previous colour) result (conj result [offset previous] [offset colour]))))
                          [[0 (when (pos? start) white)]]
                          (concat transitions [[1 (when (pos? end) white)]]))]
        (assoc (dissoc gradient :alpha-stops) :stops edges))
      (some (comp nil? second) stops)
      (assoc gradient :stops (mapv (fn [[offset colour]] [offset (when colour white)]) stops)))))

(defn- painted-item-paths [{:keys [kind paths items matrix style ink-box size] :as item} pattern-budget]
  (case kind
    :opacity-group (array-seq (painted-region items pattern-budget))
    :svg-shadow (throw (ex-info "SVG shadows require sampled coverage" {}))
    :svg-blur (throw (ex-info "SVG blurs require sampled coverage" {}))
    :svg-color-filter (if (:preserves-alpha? item)
                        (array-seq (intersection (painted-region items pattern-budget)
                                                 (region-paths (:area item)) nil))
                        (throw (ex-info "SVG alpha filters require sampled coverage" {})))
    :clip (array-seq (intersection (painted-region items pattern-budget) (clip-region paths nil) nil))
    :mask (let [mask (painted-mask-region item pattern-budget)]
            (array-seq (intersection (painted-region items pattern-budget) mask nil)))
    :path (let [paint (fn [polygons pattern gradient]
                        (cond
                          pattern
                          (into [] (mapcat (fn [[local visible]]
                                           (let [tile (mapv (partial transform-item local) (:items pattern))]
                                             (array-seq (intersection (painted-region tile pattern-budget) visible nil)))))
                                (pattern-tiles polygons pattern matrix pattern-budget))
                          gradient
                          (mapcat (comp array-seq region-paths) (gradient-ink polygons gradient matrix))
                          :else (array-seq polygons)))]
            (concat (when (some style [:fill :fill-gradient :fill-pattern])
                      (paint (region-paths (assoc item :rule (:fill-rule style))) (:fill-pattern style)
                             (gradient-coverage (:fill-gradient style))))
                    (when (some style [:stroke :stroke-gradient :stroke-pattern])
                      (paint (combine (.. clipper -ClipType -ctUnion) (stroke-region item) nil nil) (:stroke-pattern style)
                             (gradient-coverage (:stroke-gradient style))))))
    :image (let [[width height] size]
             [(integer-path (map #(svg/project matrix %) (v/box-corners [0 0 width height])))])
    :text (when-let [[a b] ink-box]
            (let [position [(:x style) (:y style)]
                  corners (v/box-corners (into a b))]
              [(integer-path (map #(svg/project matrix (v/translate position %)) corners))]))
    nil))

(defn- painted-region [items pattern-budget]
  (combine (.. clipper -ClipType -ctUnion) (into-array (mapcat #(painted-item-paths % pattern-budget) items)) nil nil))

(defn painted-polygons
  "Return outlines of the painted region after clipping, with separate contours for holes."
  [items]
  (mapv #(mapv point (array-seq %)) (array-seq (painted-region items (volatile! pattern-tile-limit)))))
