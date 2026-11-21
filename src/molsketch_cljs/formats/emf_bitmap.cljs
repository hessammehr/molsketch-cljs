(ns molsketch-cljs.formats.emf-bitmap
  "Decode embedded images and prepare axis-aligned device-independent bitmap pixels."
  (:require [molsketch-cljs.formats.emf-clip :as clipping]
            [molsketch-cljs.formats.emf-svg :as svg]
            [molsketch-cljs.raster-artwork :as raster]
            [molsketch-cljs.util :as v]))

(goog-define BROWSER_ONLY false)

;; Keep uncompressed exports within a common browser canvas allocation limit.
(defn- fit-bitmap [width height]
  (let [scale (min 1 (/ 16384 (max width height)) (js/Math.sqrt (/ 16000000 (* width height))))]
    [(max 1 (js/Math.floor (* width scale))) (max 1 (js/Math.floor (* height scale)))]))

(defn- image-on-canvas [^js image width height]
  (let [canvas (.createElement js/document "canvas")]
    (set! (.-width canvas) width)
    (set! (.-height canvas) height)
    (let [^js context (.getContext canvas "2d")]
      (set! (.-imageSmoothingQuality context) "high")
      (.drawImage context image 0 0 width height)
      #js {:width width :height height :rgba (.-data (.getImageData context 0 0 width height))})))

(defn- decode-browser [bytes mime width height]
  (let [blob (js/Blob. #js [bytes] #js {:type mime})]
    (if (exists? js/createImageBitmap)
      (-> (js/createImageBitmap blob #js {:resizeWidth width :resizeHeight height :resizeQuality "high"})
          (.then (fn [^js image]
                   (try (image-on-canvas image width height)
                        (finally (.close image))))))
      (let [url (.createObjectURL js/URL blob)
            image (js/Image.)]
        (set! (.-src image) url)
        (-> (.decode image)
            (.then #(image-on-canvas image width height))
            (.finally #(.revokeObjectURL js/URL url)))))))

(defn load-image [source]
  (-> (js/Promise.resolve nil)
      (.then (fn []
               (when-let [{:keys [bytes mime pixels]} (raster/read-data-url source)]
                 (let [[w h :as size] (apply fit-bitmap pixels)
                       decoded (if (or BROWSER_ONLY (exists? js/document))
                                 (decode-browser bytes mime w h)
                                 ((js/require "../scripts/image-pixels.cjs") bytes mime w h))]
                   (.then decoded (fn [^js image]
                                    (let [rgba (.-rgba image)
                                          width (.-width image) height (.-height image)]
                                      (when (and (= width w) (= height h) (= (.-length rgba) (* 4 w h)))
                                        {:width w :height h :rgba rgba :reduced? (not= size pixels)}))))))))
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
