(ns molsketch-cljs.formats.svg
  (:require [clojure.string :as str]
            [goog.crypt :as crypt]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.xml :as xml]))

(defn read [text]
  (let [document (xml/parse text)
        entries (.getElementsByTagName document "metadata")
        metadata (first (for [i (range (.-length entries)) :let [node (.item entries i)]
                              :when (= "molsketch" (.getAttribute node "id"))] node))]
    (when-not metadata
      (throw (ex-info "This SVG contains no molsketch chemical data. Open CDX, CDXML, MOL, or SMILES to edit its chemistry." {})))
    (native/read (.-textContent metadata))))

(def data-url-prefix "data:image/svg+xml;base64,")

(defn data-url [source]
  (str data-url-prefix (base64/encodeByteArray (crypt/stringToUtf8ByteArray source))))

(defn data-url? [source]
  (str/starts-with? source data-url-prefix))

(defn read-data-url [source]
  (read (crypt/utf8ByteArrayToString (base64/decodeStringToByteArray
                                     (subs source (count data-url-prefix))))))

(defn artwork [document {:keys [left top width height]}]
  [:svg {:xmlns "http://www.w3.org/2000/svg" :version "1.1"
         :width (str width "pt") :height (str height "pt")
         :viewBox (str left " " top " " width " " height)}
   (drawing/structure document)])

(defn write [document]
  (let [[tag attributes drawing] (artwork document (drawing/export-frame document))]
    (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
         (xml/hiccup [tag attributes [:metadata {:id "molsketch"} (native/write document)] drawing]))))
