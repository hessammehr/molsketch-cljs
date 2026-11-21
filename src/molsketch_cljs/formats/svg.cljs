(ns molsketch-cljs.formats.svg
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [goog.crypt :as crypt]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-artwork :as raster]
            [molsketch-cljs.raster-pixels :as pixels]
            [molsketch-cljs.svg-artwork :as svg-artwork]))

(defn read [text]
  (let [document (xml/parse text)
        entries (.-childNodes (.-documentElement document))
        metadata (first (for [i (range (.-length entries)) :let [node (.item entries i)]
                              :when (and (= "metadata" (.-nodeName node))
                                         (= "molsketch" (.getAttribute node "id")))] node))]
    (if metadata
      (native/read (.-textContent metadata))
      (let [[object omitted?] (svg-artwork/from-source text)]
        (cond-> (assoc m/blank :objects {1 object})
          omitted?
          (assoc :warnings [{:kind :svg-import :items #{[:objects 1]}
                             :message "SVG imported as artwork. Unsupported SVG content was omitted."}]))))))

(def data-url-prefix "data:image/svg+xml;base64,")
(def ^:private data-url-header #"(?i)^data:image/svg\+xml(?:;[^,]*)?,")

(defn data-url [source]
  (str data-url-prefix (base64/encodeByteArray (crypt/stringToUtf8ByteArray source))))

(defn data-url? [source]
  (boolean (re-find data-url-header source)))

(defn read-data-url [source]
  (if-let [header (re-find data-url-header source)]
    (let [payload (js/decodeURIComponent (subs source (count header)))]
      (read (if (re-find #"(?i);base64,$" header)
              (crypt/utf8ByteArrayToString (base64/decodeStringToByteArray payload))
              payload)))
    (throw (ex-info "Expected an SVG data URL" {}))))

(defn- portable-image-clips [tree]
  (walk/postwalk
   (fn [node]
     (let [attrs (when (and (vector? node) (= :image (first node))) (second node))]
       (if (some-> (:clip-path attrs) (str/starts-with? "url(#"))
         ;; Word offsets a clip attached directly to an image. Keep the clip,
         ;; its transform and any <use> target in the same coordinate system.
         (let [wrapper (select-keys attrs [:id :transform :clip-path])]
           [:g wrapper (assoc node 1 (apply dissoc attrs (keys wrapper)))])
         node)))
   tree))

(defn artwork [document {:keys [left top width height]}]
  (let [embedded? (seq (drawing/embedded-artwork-items document))
        structure (drawing/structure document)]
    [:svg (cond-> {:xmlns svg-artwork/svg-uri :version "1.1"
                   :width (str width "pt") :height (str height "pt")
                   :viewBox (str left " " top " " width " " height)}
            embedded? (assoc :xmlns:xlink "http://www.w3.org/1999/xlink"))
     (if embedded? (portable-image-clips structure) structure)]))

(defn- serialize [document [tag attributes drawing]]
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
       (xml/hiccup [tag attributes [:metadata {:id "molsketch"} (native/write document)] drawing])))

(defn write [document]
  (serialize document (artwork document (drawing/export-frame document))))

(defn- portable-images [tree replacements]
  (walk/postwalk
   (fn [node]
     (if-let [png (some-> (raster/image-url node) replacements)]
       (update node 1 #(assoc (dissoc % :href) :xlink-href png))
       node))
   tree))

(defn export-drawing [document]
  (let [tree (artwork document (drawing/export-frame document))
        webp (filter #(str/starts-with? % "data:image/webp;base64,") (raster/image-urls tree))]
    (if (seq webp)
      (-> (js/Promise.all
           (into-array (map (fn [source]
                              (.then (pixels/png-data-url source) #(vector source %) (constantly nil)))
                            webp)))
          (.then (fn [results]
                   (let [replacements (into {} (keep identity) (array-seq results))]
                     {:source (serialize document (portable-images tree replacements))
                      :warnings (when (< (count replacements) (count webp))
                                  ["Some WebP images could not be converted to PNG and may be missing in other SVG applications."])}))))
      (js/Promise.resolve {:source (serialize document tree)}))))
