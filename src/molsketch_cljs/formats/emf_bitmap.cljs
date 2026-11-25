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

(defn prepare-paint [{{:keys [paths bounds]} :region :keys [sample effect]} warn!]
  (let [[left top right bottom] bounds
        wanted-width (js/Math.ceil (* 4 (- right left)))
        wanted-height (js/Math.ceil (* 4 (- bottom top)))
        [width height] (fit-bitmap wanted-width wanted-height)
        x-step (/ (- right left) width)
        y-step (/ (- bottom top) height)
        edges (vec (scanline-edges paths))
        coverage (js/Float32Array. width)
        pixels (js/Uint32Array. (* width height))]
    (when (or (< width wanted-width) (< height wanted-height))
      (warn! (if (= effect :gradient) "the full resolution of large SVG gradients"
                 "the full resolution of large areas of translucent SVG paint")))
    (dotimes [row height]
      (.fill coverage 0)
      ;; Fractional spans on four subrows keep clipped edges and holes antialiased.
      (dotimes [subrow 4]
        (let [y (+ top (* (+ row (/ (+ subrow 0.5) 4)) y-step))
              crossings (sort (keep (fn [[x a b slope]] (when (and (<= a y) (< y b)) (+ x (* (- y a) slope))))
                                    edges))]
          (doseq [[a b] (partition 2 crossings)]
            (span-coverage! coverage (/ (- a left) x-step) (/ (- b left) x-step)))))
      (let [y (+ top (* (+ row 0.5) y-step))]
        (dotimes [column width]
          (when (pos? (aget coverage column))
            (let [[[r g b] opacity] (sample (+ left (* (+ column 0.5) x-step)) y)
                  alpha (* opacity (/ (aget coverage column) 4))]
              (aset pixels (+ (* row width) column)
                    (pack (js/Math.round (* b alpha)) (js/Math.round (* g alpha))
                          (js/Math.round (* r alpha)) (js/Math.round (* 255 alpha)))))))))
    {:bounds bounds :width width :height height :pixels pixels}))
