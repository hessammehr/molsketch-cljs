(ns molsketch-cljs.raster-artwork
  (:require ["image-size/types/gif" :refer [GIF]]
            ["image-size/types/jpg" :refer [JPG]]
            ["image-size/types/png" :refer [PNG]]
            ["image-size/types/webp" :refer [WEBP]]
            [clojure.string :as str]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.embedded-artwork :as artwork]))

(def ^:private formats
  [["image/png" PNG] ["image/jpeg" JPG] ["image/gif" GIF] ["image/webp" WEBP]])

(def ^:private extensions #{".png" ".jpg" ".jpeg" ".gif" ".webp"})
(def accept (str/join "," (sort extensions)))

(defn filename? [filename]
  (boolean (some #(str/ends-with? (str/lower-case (or filename "")) %) extensions)))

(defn mime? [mime] (boolean (some #(= mime (first %)) formats)))

(def ^:private data-url-pattern #"(?i)^data:(image/(?:png|jpeg|gif|webp));base64,")

(defn data-url? [source] (boolean (re-find data-url-pattern source)))

(defn data-url [{:keys [mime base64]}] (str "data:" mime ";base64," base64))

(defn image-url [node]
  (when (and (vector? node) (= :image (first node)))
    (let [attrs (second node)] (or (:xlink-href attrs) (:href attrs)))))

(defn image-urls [tree]
  (into #{} (keep image-url) (tree-seq sequential? seq tree)))

(defn- info [bytes]
  ;; Parse only the four formats that can be embedded here. Never dispatch
  ;; arbitrary binary files to the library's generic format detector.
  (let [parsed (try
                 (when-let [[mime ^js parser] (some (fn [[_ ^js parser :as format]]
                                                     (when (.validate parser bytes) format)) formats)]
                   [mime (.calculate parser bytes)])
                 (catch :default _ nil))
        [mime result] parsed
        {:keys [width height orientation]} (js->clj result :keywordize-keys true)]
    (when-not (and (pos-int? width) (pos-int? height))
      (throw (ex-info "Could not read the image. Use a valid PNG, JPEG, GIF, or WebP file." {})))
    {:mime mime :pixels (if (#{5 6 7 8} orientation) [height width] [width height])}))

(defn- describe [bytes]
  (let [bytes (if (instance? js/Uint8Array bytes) bytes (js/Uint8Array. bytes))]
    (assoc (info bytes) :base64 (base64/encodeByteArray bytes))))

(defn from-bytes [bytes]
  (let [{:keys [pixels] :as asset} (describe bytes)]
    (assoc (artwork/frame pixels) :kind :raster-artwork :artwork asset)))

(defn- decode [source]
  (when (and (string? source) (seq source))
    (try
      (base64/decodeStringToUint8Array source)
      (catch :default _ nil))))

(defn read-data-url [source]
  (when-let [[prefix mime] (re-find data-url-pattern source)]
    (let [bytes (decode (subs source (count prefix)))
          image (info bytes)]
      (when-not (= (str/lower-case mime) (:mime image))
        (throw (ex-info "The image data does not match its declared type." {})))
      (assoc image :bytes bytes))))

(defn from-data-url [source]
  (when-let [{:keys [bytes pixels] :as image} (read-data-url source)]
    (assoc (artwork/frame pixels) :kind :raster-artwork
           :artwork (assoc (dissoc image :bytes) :base64 (base64/encodeByteArray bytes)))))

(defn validate [{:keys [kind artwork] :as object}]
  (when (= kind :raster-artwork)
    (artwork/validate-frame object)
    (when-not (and (mime? (:mime artwork))
                   (= (select-keys artwork [:mime :pixels]) (info (decode (:base64 artwork)))))
      (throw (ex-info "The drawing contains invalid embedded image data." {})))))

(defn render [{:keys [artwork] :as object}]
  (let [[w h] (:pixels artwork)
        url (data-url artwork)]
    [:image {:x 0 :y 0 :width w :height h :preserveAspectRatio "none"
             :transform (artwork/transform object [w h]) :xlink-href url}]))

(defn verify-display [object]
  (if (exists? js/Image)
    (let [image (js/Image.)]
      (set! (.-src image) (data-url (:artwork object)))
      (-> (.decode image)
          (.then (constantly object))
          (.catch (fn [_] (throw (ex-info "The browser could not display this image." {}))))))
    (js/Promise.resolve object)))
