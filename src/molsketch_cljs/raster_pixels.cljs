(ns molsketch-cljs.raster-pixels
  "Read a still image using the browser's codecs or the headless decoder."
  (:require [goog.crypt.base64 :as base64]
            [molsketch-cljs.raster-artwork :as raster]))

(goog-define BROWSER_ONLY false)

(defn- image-on-canvas [^js image width height]
  (let [canvas (.createElement js/document "canvas")]
    (set! (.-width canvas) width)
    (set! (.-height canvas) height)
    (let [^js context (.getContext canvas "2d")]
      (set! (.-imageSmoothingQuality context) "high")
      (.drawImage context image 0 0 width height)
      canvas)))

(defn- decode-browser [^js blob width height]
  (if (and (not= (.-type blob) "image/svg+xml") (exists? js/createImageBitmap))
    (-> (js/createImageBitmap blob #js {:resizeWidth width :resizeHeight height :resizeQuality "high"})
        (.then (fn [^js image]
                 (try (image-on-canvas image width height)
                      (finally (.close image))))))
    (let [url (.createObjectURL js/URL blob)
          image (js/Image.)]
      (set! (.-src image) url)
      (-> (.decode image)
          (.then #(image-on-canvas image width height))
          (.finally #(.revokeObjectURL js/URL url))))))

(defn- read-pixels [source size-fn from-canvas encoding]
  (-> (js/Promise.resolve nil)
      (.then (fn []
               (let [{:keys [bytes mime pixels]} (or (if (map? source) source (raster/read-data-url source))
                                                     (throw (ex-info "Missing embedded raster data" {})))
                     [w h :as size] (size-fn pixels)
                     content (if (or BROWSER_ONLY (exists? js/document))
                               (-> (decode-browser (js/Blob. #js [bytes] #js {:type mime}) w h)
                                   (.then from-canvas))
                               ((js/require "../scripts/image-pixels.cjs") bytes mime w h encoding))]
                 (.then content #(hash-map :content % :size size :reduced? (not= size pixels))))))))

(defn rgba [source size-fn]
  (let [from-canvas (fn [^js canvas]
                      (let [w (.-width canvas) h (.-height canvas)
                            ^js context (.getContext canvas "2d")]
                        (.-data (.getImageData context 0 0 w h))))]
    (-> (read-pixels source size-fn from-canvas "rgba")
        (.then (fn [{[w h] :size :keys [reduced?] pixels :content}]
                 (when (= (.-length pixels) (* 4 w h))
                   {:width w :height h :rgba pixels :reduced? reduced?}))))))

(defn- encode-png [^js canvas]
  (js/Promise. (fn [resolve reject]
                 (.toBlob canvas #(if % (resolve %) (reject (js/Error. "Could not encode PNG"))) "image/png"))))

(defn svg-png-blob [source {:keys [width height]}]
  (let [scale (min 4 (/ 4096 (max width height)))
        pixels #(max 1 (js/Math.ceil (* scale %)))]
    (-> (decode-browser (js/Blob. #js [source] #js {:type "image/svg+xml"})
                        (pixels width) (pixels height))
        (.then encode-png))))

(defn- canvas-png [canvas]
  (-> (encode-png canvas)
      (.then (fn [^js blob] (.arrayBuffer blob)))
      (.then #(js/Uint8Array. %))))

(defn png-data-url [source]
  (-> (read-pixels source identity canvas-png "png")
      (.then (fn [{:keys [content]}]
               (raster/data-url {:mime "image/png" :base64 (base64/encodeByteArray content)})))))
