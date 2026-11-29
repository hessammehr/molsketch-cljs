(ns molsketch-cljs.formats.emf-bitmap
  "Prepare axis-aligned device-independent bitmap pixels."
  (:require [molsketch-cljs.formats.emf-clip :as clipping]
            [molsketch-cljs.formats.emf-svg :as svg]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.raster-pixels :as raster-pixels]
            [molsketch-cljs.util :as v]))

;; Keep uncompressed exports within a common browser canvas allocation limit.
(defn- fit-bitmap [width height]
  (let [scale (min 1 (/ 16384 (max width height)) (js/Math.sqrt (/ 16000000 (* width height))))]
    [(max 1 (js/Math.floor (* width scale))) (max 1 (js/Math.floor (* height scale)))]))

(defn load-image [source]
  (-> (raster-pixels/rgba source #(apply fit-bitmap %))
      (.catch (constantly nil))))

(defn- pack [b g r a]
  (bit-or b (bit-shift-left g 8) (bit-shift-left r 16) (bit-shift-left a 24)))

(defn- channel [pixel shift]
  (bit-and 255 (unsigned-bit-shift-right pixel shift)))

(defn- bitmap-pixels [{:keys [width height rgba]} opacity]
  (let [count (* width height)
        pixels (js/Uint32Array. count)]
    (dotimes [i count]
      (let [offset (* 4 i)
            alpha (* opacity (aget rgba (+ offset 3)))
            scale (/ alpha 255)]
        (aset pixels i (pack (js/Math.round (* scale (aget rgba (+ offset 2))))
                             (js/Math.round (* scale (aget rgba (inc offset))))
                             (js/Math.round (* scale (aget rgba offset)))
                             (js/Math.round alpha)))))
    pixels))

(defn- at [pixels width height x y]
  (if (and (<= 0 x) (< x width) (<= 0 y) (< y height))
    (aget pixels (+ (* y width) x))
    0))

(defn- interpolate [pixels width height x y]
  (let [left (js/Math.floor x) top (js/Math.floor y)
        dx (- x left) dy (- y top)
        a (at pixels width height left top) b (at pixels width height (inc left) top)
        c (at pixels width height left (inc top)) d (at pixels width height (inc left) (inc top))
        wa (* (- 1 dx) (- 1 dy)) wb (* dx (- 1 dy)) wc (* (- 1 dx) dy) wd (* dx dy)
        channel (fn [shift] (js/Math.round (+ (* wa (bit-and 255 (unsigned-bit-shift-right a shift)))
                                              (* wb (bit-and 255 (unsigned-bit-shift-right b shift)))
                                              (* wc (bit-and 255 (unsigned-bit-shift-right c shift)))
                                              (* wd (bit-and 255 (unsigned-bit-shift-right d shift))))))]
    (pack (channel 0) (channel 8) (channel 16) (channel 24))))

(defn- resample [pixels width height [a b c d tx ty] {:keys [bounds includes?]} warn!]
  (let [[l t r bottom] bounds
        determinant (- (* a d) (* b c))
        density (/ 1 (min (js/Math.hypot a b) (js/Math.hypot c d)))
        target-width (js/Math.ceil (* (- r l) density))
        target-height (js/Math.ceil (* (- bottom t) density))
        [w h] (fit-bitmap target-width target-height)
        step-x (/ (- r l) w) step-y (/ (- bottom t) h)
        result (js/Uint32Array. (* w h))]
    (when (or (< w target-width) (< h target-height)) (warn! "the full resolution of large raster images"))
    (dotimes [row h]
      (let [y (+ t (* (+ row 0.5) step-y))
            dy (- y ty)]
        (dotimes [column w]
          (let [x (+ l (* (+ column 0.5) step-x))
                dx (- x tx)]
            (when (or (nil? includes?) (includes? x y))
              (let [src-x (- (/ (- (* d dx) (* c dy)) determinant) 0.5)
                    src-y (- (/ (- (* a dy) (* b dx)) determinant) 0.5)]
                (aset result (+ (* row w) column) (interpolate pixels width height src-x src-y))))))))
    {:bounds bounds :width w :height h :pixels result}))

(defn prepare [{:keys [matrix size aspect opacity clip]}
               {:keys [width height reduced?] :as image} warn!]
  (let [[a b c d :as placed] (svg/multiply matrix (svg/viewport-map size [0 0 width height] aspect))]
    (when (> (abs (- (* a d) (* b c))) 1e-12)
      (let [bounds (v/points-box (map #(svg/project placed %) (v/box-corners [0 0 width height])))]
        (when-let [window (clipping/raster-window clip bounds)]
          (when reduced? (warn! "the full resolution of large raster images"))
          (let [pixels (bitmap-pixels image opacity)]
            (if (and (pos? a) (pos? d) (< (abs b) 1e-10) (< (abs c) 1e-10)
                     (= bounds (:bounds window)) (nil? (:includes? window)))
              {:bounds bounds :width width :height height :pixels pixels}
              (resample pixels width height placed window warn!))))))))

(defn prepare-image [{:keys [source] :as item} images warn!]
  (if-let [image (get images source)]
    (prepare item image warn!)
    (warn! (if (contains? images source) "embedded images that could not be decoded" "embedded raster images"))))

(defn- scanline-edges [paths]
  (for [path (array-seq paths)
        [[ax ay :as a] [bx by :as b]] (v/polygon-edges (mapv polygon/point (array-seq path)))
        :when (not= ay by)
        :let [[[x top] [_ bottom]] (if (< ay by) [a b] [b a])]]
    [x top bottom (/ (- bx ax) (- by ay))]))

(defn- span-coverage! [^js coverage left right]
  (let [start (max 0 (js/Math.floor left))
        end (min (.-length coverage) (js/Math.ceil right))]
    (doseq [column (range start end)]
      (aset coverage column (+ (aget coverage column)
                               (- (min right (inc column)) (max left column)))))))

(defn- paint-grid [bounds warning warn!]
  (let [[left top right bottom] bounds
        wanted-width (js/Math.ceil (* 4 (- right left)))
        wanted-height (js/Math.ceil (* 4 (- bottom top)))
        [width height] (fit-bitmap wanted-width wanted-height)]
    (when (or (< width wanted-width) (< height wanted-height))
      (warn! warning))
    {:bounds bounds :width width :height height :pixels (js/Uint32Array. (* width height))}))

(defn- pixel-size [{[left top right bottom] :bounds :keys [width height]}]
  [(/ (- right left) width) (/ (- bottom top) height)])

(defn- pixel-window [{[left top] :bounds :keys [width height] :as bitmap} [l t r b]]
  (let [[dx dy] (pixel-size bitmap)]
    [(max 0 (js/Math.floor (/ (- l left) dx)))
     (max 0 (js/Math.floor (/ (- t top) dy)))
     (min width (js/Math.ceil (/ (- r left) dx)))
     (min height (js/Math.ceil (/ (- b top) dy)))]))

(defn- blend! [pixels index source]
  (let [destination (aget pixels index)
        alpha (channel source 24)]
    (cond
      (zero? alpha) nil
      (or (zero? destination) (= alpha 255)) (aset pixels index source)
      :else (let [uncovered (/ (- 255 alpha) 255)
                  over (fn [shift] (+ (channel source shift)
                                      (js/Math.round (* uncovered (channel destination shift)))))]
              (aset pixels index (pack (over 0) (over 8) (over 16) (over 24)))))))

(defn- paint-on-grid! [{[left top] :bounds :keys [width pixels] :as grid}
                      {{:keys [paths bounds]} :region :keys [sample]}]
  (let [[x-step y-step] (pixel-size grid)
        [first-column first-row end-column end-row] (pixel-window grid bounds)
        column-count (- end-column first-column)
        row-left (+ left (* first-column x-step))
        edges (vec (scanline-edges paths))
        coverage (js/Float32Array. column-count)]
    (doseq [row (range first-row end-row)]
      (.fill coverage 0)
      ;; Fractional spans on four subrows keep clipped edges and holes antialiased.
      (dotimes [subrow 4]
        (let [y (+ top (* (+ row (/ (+ subrow 0.5) 4)) y-step))
              crossings (sort (keep (fn [[x a b slope]] (when (and (<= a y) (< y b)) (+ x (* (- y a) slope))))
                                    edges))]
          (doseq [[a b] (partition 2 crossings)]
            (span-coverage! coverage (/ (- a row-left) x-step) (/ (- b row-left) x-step)))))
      (let [y (+ top (* (+ row 0.5) y-step))]
        (dotimes [column column-count]
          (when (pos? (aget coverage column))
            (let [[[r g b] opacity] (sample (+ row-left (* (+ column 0.5) x-step)) y)
                  alpha (* opacity (/ (aget coverage column) 4))]
              (blend! pixels (+ (* row width) first-column column)
                      (pack (js/Math.round (* b alpha)) (js/Math.round (* g alpha))
                            (js/Math.round (* r alpha)) (js/Math.round (* 255 alpha)))))))))))

(defn prepare-paint [{{:keys [bounds]} :region :keys [effect] :as paint} warn!]
  (let [warning (if (= effect :gradient) "the full resolution of large SVG gradients"
                  "the full resolution of large areas of translucent SVG paint")
        grid (paint-grid bounds warning warn!)]
    (paint-on-grid! grid paint)
    grid))

(defn- pixel-opacity [pixel opacity]
  (let [dim #(js/Math.round (* opacity (channel pixel %)))]
    (pack (dim 0) (dim 8) (dim 16) (dim 24))))

(defn- interval-coverage [start end center step]
  (let [radius (* 0.5 step)]
    (/ (max 0 (- (min end (+ center radius)) (max start (- center radius)))) step)))

(defn- source-coordinate [coordinate origin step size]
  (max 0 (min (dec size) (- (/ (- coordinate origin) step) 0.5))))

(defn- place-on-grid! [{[left top] :bounds :keys [width pixels] :as grid}
                       {[l t r b :as bounds] :bounds src-width :width src-height :height src :pixels :as image}]
  (let [[dx dy] (pixel-size grid)
        [sx sy] (pixel-size image)
        [first-column first-row end-column end-row] (pixel-window grid bounds)]
    (doseq [row (range first-row end-row)]
      (let [y (+ top (* (+ row 0.5) dy))
            vertical (interval-coverage t b y dy)
            src-y (source-coordinate y t sy src-height)]
        (doseq [column (range first-column end-column)]
          (let [x (+ left (* (+ column 0.5) dx))
                coverage (* vertical (interval-coverage l r x dx))
                src-x (source-coordinate x l sx src-width)
                pixel (interpolate src src-width src-height src-x src-y)]
            (blend! pixels (+ (* row width) column)
                    (if (< coverage 0.999999) (pixel-opacity pixel coverage) pixel))))))))

(defn- apply-opacity! [pixels opacity]
  (dotimes [index (.-length pixels)]
    (aset pixels index (pixel-opacity (aget pixels index) opacity))))

(defn- group-bounds [layers]
  (v/points-box (mapcat (comp v/box-corners :bounds) layers)))

(defn- overlap-bounds [[left top right bottom] [l t r b]]
  (let [x (max left l) y (max top t) end-x (min right r) end-y (min bottom b)]
    (when (and (< x end-x) (< y end-y)) [x y end-x end-y])))

(declare group-layers prepare-convolution prepare-color-filter)

(defn- composite-layer [{:keys [kind items mask-items] :as item} images warn!]
  (when-let [layers (seq (group-layers items images warn!))]
    (let [layer (assoc (dissoc item :items :area :mask-items) :layers layers :bounds (group-bounds layers))]
      (if (= :soft-mask kind)
        (when-let [matte (seq (group-layers mask-items images warn!))]
          (when-let [bounds (overlap-bounds (:bounds layer) (group-bounds matte))]
            (assoc layer :matte matte :bounds bounds)))
        layer))))

(defn- group-layers [items images warn!]
  (into [] (mapcat (fn [{:keys [kind items region] :as item}]
                    (case kind
                      ;; Clip preparation already intersected each leaf with these boundaries.
                      :clip (group-layers items images warn!)
                      :image (when-let [image (prepare-image item images warn!)] [image])
                      :sampled-paint [(assoc item :bounds (:bounds region))]
                      (:svg-shadow :svg-blur) (when-let [filtered (prepare-convolution item images warn!)] [filtered])
                      :svg-color-filter (when-let [filtered (prepare-color-filter item images warn!)] [filtered])
                      (:opacity-group :soft-mask) (when-let [layer (composite-layer item images warn!)] [layer]))))
        items))

(defn- luminance [r g b]
  (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b)))

(defn- mask-opacity [type linear? pixel]
  (let [alpha (channel pixel 24)]
    (cond
      (or (= :alpha type) (zero? alpha)) (/ alpha 255)
      linear? (let [linear #(svg/srgb->linear (* (/ 255 alpha) (channel pixel %)))]
                (* (/ alpha 255) (luminance (linear 16) (linear 8) (linear 0))))
      ;; The stored sRGB channels already include alpha.
      :else (/ (luminance (channel pixel 16) (channel pixel 8) (channel pixel 0)) 255))))

(declare render-group)

(defn- render-layers! [grid layers warn!]
  (doseq [layer layers]
    (when (v/boxes-intersect? (:bounds grid) (:bounds layer))
      (case (:kind layer)
        :sampled-paint (paint-on-grid! grid layer)
        (:opacity-group :soft-mask) (place-on-grid! grid (render-group layer warn!))
        (place-on-grid! grid layer)))))

(defn- render-group [{:keys [bounds layers opacity matte type linear?]} warn!]
  (let [{:keys [pixels width height] :as grid} (paint-grid bounds (if matte
                                                                   "the full resolution of large SVG masks"
                                                                   "the full resolution of large SVG opacity groups") warn!)]
    (render-layers! grid layers warn!)
    ;; Both operations apply after the contents have been composited in paint order.
    (if matte
      (let [mask (js/Uint32Array. (* width height))]
        (render-layers! (assoc grid :pixels mask) matte warn!)
        (dotimes [index (.-length pixels)]
          (aset pixels index (pixel-opacity (aget pixels index) (mask-opacity type linear? (aget mask index))))))
      (apply-opacity! pixels opacity))
    grid))

(defn prepare-group [item images warn!]
  (when-let [layer (composite-layer item images warn!)]
    (render-group layer warn!)))

(defn- color-filter-pixel [pixel [red green blue alpha] {:keys [paints-transparent? source-alpha? linear?]}]
  (let [a (channel pixel 24)]
    (if (and (zero? a) (not paints-transparent?)) 0
      (let [input (fn [shift]
                    (if (or source-alpha? (zero? a)) 0
                      (let [value (min 1 (/ (channel pixel shift) a))]
                        (if linear? (svg/srgb->linear (* 255 value)) value))))
            r (input 16) g (input 8) b (input 0)
            source-opacity (/ a 255)
            opacity (alpha r g b source-opacity)
            output (fn [convert]
                     (let [value (convert r g b source-opacity)]
                       (js/Math.round (* opacity (if linear? (svg/linear->srgb value) (* 255 value))))))]
        (pack (output blue) (output green) (output red) (js/Math.round (* 255 opacity)))))))

(defn prepare-color-filter [{:keys [items clip rows curves paints-transparent?] :as filter} images warn!]
  (let [layers (group-layers items images warn!)
        bounds (if paints-transparent? (:bounds clip) (group-bounds layers))
        convert (if rows
                  (mapv #(partial svg/color-matrix-channel %) rows)
                  (mapv (fn [pick curve] (fn [r g b a] (svg/transfer-channel curve (pick r g b a))))
                        [(fn [r _ _ _] r) (fn [_ g _ _] g) (fn [_ _ b _] b) (fn [_ _ _ a] a)] curves))]
    (when-let [{:keys [bounds includes?]} (and bounds (clipping/raster-window clip bounds))]
      (let [{:keys [pixels] :as grid} (paint-grid bounds "the full resolution of large SVG colour filters" warn!)
            matte (when includes? (js/Uint32Array. (.-length pixels)))]
        (render-layers! grid layers warn!)
        (when matte
          (paint-on-grid! (assoc grid :pixels matte) {:region clip :sample (constantly [[255 255 255] 1])}))
        (dotimes [index (.-length pixels)]
          (let [filtered (color-filter-pixel (aget pixels index) convert filter)]
            (aset pixels index (if matte (pixel-opacity filtered (/ (channel (aget matte index) 24) 255)) filtered))))
        grid))))

(defn- blur-pass! [source target line-length line-count step line-step radius edge]
  (let [divisor (+ (* 2 radius) 1 (* 2 edge))]
    (dotimes [line line-count]
      (let [start (* line line-step)
            read-at (fn [i] (if (<= 0 i (dec line-length)) (aget source (+ start (* i step))) 0))
            initial (loop [i 0 sum 0]
                      (if (> i (min radius (dec line-length))) sum
                        (recur (inc i) (+ sum (read-at i)))))]
        (loop [i 0 sum initial]
          (when (< i line-length)
            (let [left (- i radius) after (+ i radius 1)
                  entering (read-at after)
                  extended (+ sum (* edge (+ (read-at (dec left)) entering)))]
              (aset target (+ start (* i step)) (/ extended divisor))
              (recur (inc i) (+ (- sum (read-at left)) entering)))))))))

(defn- blur-axis! [alpha scratch line-length line-count step line-step deviation]
  (when (pos? deviation)
    ;; Three box passes approximate a Gaussian. Fractional endpoints match the
    ;; requested variance even when a complete additional pixel would be too wide.
    (let [variance (* deviation deviation)
          radius (js/Math.floor (/ (- (js/Math.sqrt (+ 1 (* 4 variance))) 1) 2))
          edge (/ (* (+ (* 2 radius) 1) (- variance (* radius (inc radius))))
                  (- (* 6 (inc radius) (inc radius)) (* 2 variance)))]
      (blur-pass! alpha scratch line-length line-count step line-step radius edge)
      (blur-pass! scratch alpha line-length line-count step line-step radius edge)
      (blur-pass! alpha scratch line-length line-count step line-step radius edge)
      (.set alpha scratch))))

(defn- blur-plane! [{:keys [width height] :as grid} plane scratch [sx sy]]
  (let [[dx dy] (pixel-size grid)
        horizontal (/ sx dx)
        vertical (/ sy dy)]
    (blur-axis! plane scratch width height 1 width horizontal)
    (blur-axis! plane scratch height width width 1 vertical)))

(defn- tint-shadow! [{:keys [pixels] :as grid} deviation [r g b] opacity]
  (let [count (.-length pixels)
        matte (js/Float32Array. count)
        scratch (js/Float32Array. count)]
    (dotimes [i count]
      (aset matte i (channel (aget pixels i) 24)))
    (blur-plane! grid matte scratch deviation)
    (dotimes [i count]
      (let [alpha (* opacity (max 0 (aget matte i)))
            dim (fn [value] (js/Math.round (* value (/ alpha 255))))]
        (aset pixels i (pack (dim b) (dim g) (dim r) (js/Math.round alpha)))))))

(defn- blur-colour! [{:keys [pixels] :as grid} deviation linear?]
  (let [count (.-length pixels)
        matte (js/Float32Array. count)
        values (js/Float32Array. count)
        scratch (js/Float32Array. count)]
    (dotimes [i count]
      (aset matte i (channel (aget pixels i) 24)))
    (blur-plane! grid matte scratch deviation)
    ;; Keep the original alpha in the packed pixels until all source channels
    ;; have been converted and convolved in premultiplied colour space.
    (doseq [shift [0 8 16]]
      (dotimes [i count]
        (let [pixel (aget pixels i) a (channel pixel 24) value (channel pixel shift)]
          (aset values i (if (and linear? (pos? a))
                           (* a (svg/srgb->linear (* 255 (/ value a))))
                           value))))
      (blur-plane! grid values scratch deviation)
      (let [mask (bit-not (bit-shift-left 255 shift))]
        (dotimes [i count]
          (let [a (max 0 (min 255 (aget matte i)))
                value (max 0 (min a (aget values i)))
                value (if (and linear? (pos? a))
                        (* (/ a 255) (svg/linear->srgb (/ value a)))
                        value)]
            (aset pixels i (bit-or (bit-and mask (aget pixels i))
                                   (bit-shift-left (js/Math.round value) shift)))))))
    (dotimes [i count]
      (let [a (js/Math.round (max 0 (min 255 (aget matte i))))]
        (aset pixels i (bit-or (bit-and 0xffffff (aget pixels i)) (bit-shift-left a 24)))))))

(defn prepare-convolution [{:keys [kind items matrix clip offset deviation rgb opacity source-alpha? linear?]} images warn!]
  (when-let [layers (seq (group-layers items images warn!))]
    (let [shadow? (= kind :svg-shadow)
          [sx sy] deviation
          [left top :as bounds] (mapv + (group-bounds layers)
                                      [(- (+ 0.75 (* 4 sx))) (- (+ 0.75 (* 4 sy)))
                                       (+ 0.75 (* 4 sx)) (+ 0.75 (* 4 sy))])
          [x y] (v/translate [left top] offset)
          output (v/points-box (map #(svg/project matrix (v/translate % offset)) (v/box-corners bounds)))]
      (if-not (every? js/Number.isFinite (concat (map #(* 4 %) bounds) output
                                               [(* 16 (- (nth bounds 2) left) (- (nth bounds 3) top))]))
        (warn! (if shadow? "SVG shadows outside the supported coordinate range" "SVG blurs outside the supported coordinate range"))
        (when-let [window (clipping/raster-window clip output)]
          (let [warning (if shadow? "the full resolution of large SVG shadows" "the full resolution of large SVG blurs")
                {:keys [pixels width height] :as grid} (paint-grid bounds warning warn!)
                [dx dy] (pixel-size grid)
                [a b c d :as placement] (svg/multiply matrix [dx 0 0 dy x y])]
            (render-layers! grid layers warn!)
            (cond
              shadow? (tint-shadow! grid deviation rgb opacity)
              source-alpha? (tint-shadow! grid deviation [0 0 0] 1)
              :else (blur-colour! grid deviation linear?))
            (if (and (pos? a) (pos? d) (< (abs b) 1e-10) (< (abs c) 1e-10)
                     (= output (:bounds window)) (nil? (:includes? window)))
              (assoc grid :bounds output)
              (resample pixels width height placement window warn!))))))))
