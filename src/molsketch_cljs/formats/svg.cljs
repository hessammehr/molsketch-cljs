(ns molsketch-cljs.formats.svg
  (:require [clojure.string :as str]
            [goog.crypt :as crypt]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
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

(defn data-url [source]
  (str data-url-prefix (base64/encodeByteArray (crypt/stringToUtf8ByteArray source))))

(defn data-url? [source]
  (str/starts-with? source data-url-prefix))

(defn read-data-url [source]
  (read (crypt/utf8ByteArrayToString (base64/decodeStringToByteArray
                                     (subs source (count data-url-prefix))))))

(defn artwork [document {:keys [left top width height]}]
  [:svg (cond-> {:xmlns svg-artwork/svg-uri :version "1.1"
         :width (str width "pt") :height (str height "pt")
         :viewBox (str left " " top " " width " " height)}
          (some #(= :svg-artwork (:kind %)) (vals (:objects document)))
          (assoc :xmlns:xlink "http://www.w3.org/1999/xlink"))
   (drawing/structure document)])

(defn write [document]
  (let [[tag attributes drawing] (artwork document (drawing/export-frame document))]
    (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
         (xml/hiccup [tag attributes [:metadata {:id "molsketch"} (native/write document)] drawing]))))
