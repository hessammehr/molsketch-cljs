(ns molsketch-cljs.transfer
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-aromatic :as aromatic]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.chemistry :as chemistry]))

(defn download [content mime filename]
  (let [blob (js/Blob. #js [content] #js {:type mime})
        url (.createObjectURL js/URL blob)
        a (.createElement js/document "a")]
    (set! (.-href a) url)
    (set! (.-download a) filename)
    (.click a)
    (js/setTimeout #(.revokeObjectURL js/URL url) 10000)))

(defn read-smiles-input [lines style link-steps?]
  (let [read-line #(-> (reaction-smiles/read-record % style) (.then (fn [fragment] (m/with-import-style-mode fragment :generated))))]
    (-> (js/Promise.all (into-array (map read-line lines)))
        (.then #(chemistry/combine-records (vec %)))
        (.then #(if link-steps? (reaction-smiles/connect-records %) %))
        (.then #(cond-> % (nil? style) (m/with-import-style-mode nil))))))

(defn- restore-native-aromatic [document]
  (let [marked (aromatic/marked-bond-styles document)]
    (if (seq marked)
      (-> (chemistry/aromatic-depiction document (into #{} (map #(vector :bonds %)) (keys marked)) :circle)
          (.then (fn [{perceived :document}]
                   (let [restore (fn [{:keys [bonds] :as system}]
                                   (let [styles (map marked bonds)]
                                     ;; Recheck the chemistry and require a complete marked ring system.
                                     (when (and (seq styles) (every? some? styles) (apply = styles))
                                       (cond-> system (seq (first styles)) (assoc :circle-style (first styles))))))
                         entries (keep (fn [entry]
                                         (let [systems (into [] (keep restore) (:systems entry))]
                                           (when (seq systems) (assoc entry :systems systems))))
                                       (m/current-aromatic perceived))]
                     (if (seq entries)
                       (let [aromatic (into (m/current-aromatic document) entries)]
                         (-> document (assoc :aromatic aromatic)
                             (assoc-in [:cdx-source :baseline :aromatic] aromatic)
                             (assoc-in [:cdx-source :tree :aromatic-omissions] true)))
                       document)))))
      (js/Promise.resolve document))))

(defn read-binary [bytes]
  (restore-native-aromatic (chemdraw/read (cdx/read bytes))))

(defn- raster-document [object]
  (-> (raster-artwork/verify-display object)
      (.then #(assoc m/blank :objects {1 %}))))

(defn read-raster [bytes]
  (-> (js/Promise.resolve bytes)
      (.then raster-artwork/from-bytes)
      (.then raster-document)))

(defn read-text [text & [filename style {:keys [link-steps?]}]]
  (let [source text text (str/trimr text) name (str/lower-case (or filename ""))]
    (try
      (cond
        (or (str/ends-with? name ".rxn") (re-find #"^\uFEFF?\$RXN\b" text)) (js/Promise.resolve (rxn/read source style))
        (str/starts-with? (str/triml text) "{") (js/Promise.resolve (native/read text))
        (svg/data-url? (str/triml text)) (js/Promise.resolve (svg/read-data-url (str/triml text)))
        (raster-artwork/data-url? (str/triml text)) (raster-document (raster-artwork/from-data-url (str/triml text)))
        (re-find #"<CDXML\b" text) (restore-native-aromatic (cdxml/read source))
        (or (str/ends-with? name ".svg") (re-find #"<svg\b" text)) (js/Promise.resolve (svg/read text))
        (or (str/ends-with? name ".sdf") (str/includes? text "$$$$"))
        (js/Promise.resolve (chemistry/combine-records (mapv chemistry/display-mol (molfile/sdf-records text))))
        (re-find #"V(?:2000|3000)" text) (js/Promise.resolve (chemistry/read-mol source))
        (or (str/ends-with? name ".smi") (str/ends-with? name ".smiles")
            (> (count (remove str/blank? (str/split-lines text))) 1))
        (read-smiles-input (remove str/blank? (str/split-lines text)) style link-steps?)
        :else (read-smiles-input [text] style link-steps?))
      (catch :default error (js/Promise.reject error)))))

(defn raster-file? [file]
  (or (raster-artwork/filename? (.-name file)) (raster-artwork/mime? (.-type file))))

(defn read-file [file & [style]]
  (let [filename (.-name file)]
    (cond
      (str/ends-with? (str/lower-case filename) ".cdx") (.then (.arrayBuffer file) read-binary)
      (raster-file? file) (.then (.arrayBuffer file) read-raster)
      (= "image/svg+xml" (.-type file)) (.then (.text file) #(read-text % "artwork.svg" style))
      :else (.then (.text file) #(read-text % filename style)))))

(defn read-files [files style]
  (-> (js/Promise.all (into-array (map #(read-file % style) files)))
      (.then #(chemistry/combine-records (vec %)))))

(defn- write-deferred-text [clipboard text]
  ;; WebKit requires initiating the write during the original click or key press.
  (if (and (exists? js/ClipboardItem) (.-write clipboard))
    (.write clipboard
            #js [(js/ClipboardItem.
                  #js {"text/plain" (.then text #(js/Blob. #js [%] #js {:type "text/plain"}))})])
    (.then text #(.writeText clipboard %))))

(defn copy-chemdraw [document]
  (cond
    (empty? (m/all-items document))
    (js/Promise.reject (js/Error. "Draw or select artwork first."))

    (not (some-> js/navigator .-clipboard))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Use Save CDXML."))

    :else
    (let [clipboard (.-clipboard js/navigator)
          ordered? (some #(m/tetrahedral-order document %) (keys (:nodes document)))
          prepared (if ordered? (chemistry/prepare-chemdraw-stereo document) document)
          write (if ordered?
                  (write-deferred-text clipboard (.then prepared cdxml/write-for-transfer))
                  (.writeText clipboard (cdxml/write-for-transfer document)))]
      (-> (js/Promise.all #js [prepared write])
          (.then (fn [[document]]
                   (str/join " · " (cons "CDXML copied. Use Paste Special in ChemDraw."
                                         (cdxml/export-warnings document)))))))))

(defn copy-smiles [document]
  (-> (reaction-smiles/write document)
      (.then (fn [text]
               (if (.-clipboard js/navigator)
                 (-> (.writeText (.-clipboard js/navigator) text)
                     (.then (fn [] (str (cond (seq (:schemes document)) "Reaction SMILES copied"
                                              (str/includes? text " |") "CXSMILES copied"
                                              :else "SMILES copied")
                                        (when-let [warnings (seq (reaction-smiles/warnings document))]
                                                        (str " · " (str/join " " warnings)))))))
                 (js/Promise.reject (js/Error. "Clipboard access is unavailable. Save a SMILES file instead.")))))))

(defn copy-svg [document]
  (if-let [clipboard (.-clipboard js/navigator)]
    (let [export (svg/export-drawing document)
          source (.then export #(:source %))
          url (.then source svg/data-url)
          copy-link (fn []
                      (-> (write-deferred-text clipboard url)
                          (.then (constantly "SVG link copied for draw.io or molsketch. Use Save SVG for an artwork file."))))
          write (if (and (exists? js/ClipboardItem) (.-supports js/ClipboardItem)
                         (.supports js/ClipboardItem "image/svg+xml"))
                  (try
                    ;; Start the write during the click and let the browser
                    ;; wait for the PNG transcodes. draw.io reads the text URL.
                    (let [item (js/ClipboardItem.
                                #js {"image/svg+xml" (.then source #(js/Blob. #js [%] #js {:type "image/svg+xml"}))
                                     "text/plain" (.then url #(js/Blob. #js [%] #js {:type "text/plain"}))})]
                      (-> (.write clipboard #js [item])
                          (.then (constantly "SVG artwork copied"))
                          (.catch (fn [_] (copy-link)))))
                    (catch :default _ (copy-link)))
                  (copy-link))]
      (-> (js/Promise.all #js [write export])
          (.then (fn [[message {:keys [warnings]}]]
                   (str/join " · " (cons message (concat (drawing/artwork-warnings document) warnings)))))))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Use Save SVG."))))
