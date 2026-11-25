(ns molsketch-cljs.transfer
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-aromatic :as aromatic]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.drawio :as drawio]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.pdf :as pdf]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.raster-ink :as raster-ink]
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
  (let [marked (aromatic/marked-bond-presentations document)
        face-styles (aromatic/marked-face-styles document)]
    (if (seq marked)
      (-> (chemistry/aromatic-depiction document (into #{} (map #(vector :bonds %)) (keys marked)) :circle)
          (.then (fn [{perceived :document}]
                   (let [restore (fn [{:keys [bonds] :as system}]
                                   (let [presentations (map marked bonds)
                                         {:keys [style hidden?]} (first presentations)
                                         faces (when (seq face-styles)
                                                 (select-keys face-styles
                                                              (map :bonds (drawing/aromatic-face-bonds document system))))]
                                     ;; Recheck the chemistry and require a complete marked ring system.
                                     (when (and (seq presentations) (every? some? presentations) (apply = presentations))
                                       (cond-> system (seq style) (assoc :circle-style style)
                                         (seq faces) (assoc :face-styles faces)
                                         hidden? (assoc :hidden? true)))))
                         entries (keep (fn [entry]
                                         (let [systems (into [] (keep restore) (:systems entry))]
                                           (when (seq systems) (assoc entry :systems systems))))
                                       (m/current-aromatic perceived))]
                     (if (seq entries)
                       (let [aromatic (into (m/aromatic-entries document) entries)
                             fallback? (some (complement :hidden?) (mapcat :systems entries))]
                         (cond-> (-> document (assoc :aromatic aromatic)
                                     (assoc-in [:cdx-source :baseline :aromatic] aromatic))
                           fallback? (assoc-in [:cdx-source :tree :aromatic-omissions] true)))
                       document)))))
      (js/Promise.resolve document))))

(defn read-binary [bytes]
  (restore-native-aromatic (chemdraw/read (cdx/read bytes))))

(defn- raster-document [object]
  (-> (raster-artwork/verify-display object)
      (.then #(assoc m/blank :objects {1 %}))
      (.then raster-ink/prepare-document!)))

(defn read-raster [bytes]
  (-> (js/Promise.resolve bytes)
      (.then raster-artwork/from-bytes)
      (.then raster-document)))

(defn read-pdf [bytes]
  (-> (pdf/read-pages bytes)
      (.then (fn [pages]
               (when-not (seq pages) (throw (ex-info "The PDF has no pages." {})))
               (let [page (fn [[object omitted?]]
                            (cond-> (assoc m/blank :objects {1 object})
                              omitted?
                              (assoc :warnings [{:kind :svg-import :items #{[:objects 1]}
                                                 :message "Some PDF page artwork could not be represented in SVG."}])))]
                 (m/with-import-notice (chemistry/combine-records (mapv page pages))
                                       "PDF pages imported as artwork. Text uses available fonts."))))))

(defn- cdxml-text? [text] (re-find #"<CDXML\b" text))
(defn- rxn-text? [text] (re-find #"^\uFEFF?\$RXN\b" text))

(defn- read-text-document [text filename style {:keys [link-steps?]}]
  (let [source text text (str/trimr text) name (str/lower-case (or filename ""))]
    (try
      (cond
        (or (str/ends-with? name ".rxn") (rxn-text? text)) (js/Promise.resolve (rxn/read source style))
        (str/starts-with? (str/triml text) "{") (js/Promise.resolve (native/read text))
        (svg/data-url? (str/triml text)) (js/Promise.resolve (svg/read-data-url (str/triml text)))
        (raster-artwork/data-url? (str/triml text)) (raster-document (raster-artwork/from-data-url (str/triml text)))
        (or (str/ends-with? name ".drawio") (drawio/source? text)) (drawio/read-drawing source)
        (cdxml-text? text) (restore-native-aromatic (cdxml/read source))
        (or (str/ends-with? name ".svg") (re-find #"<svg\b" text)) (js/Promise.resolve (svg/read text))
        (or (str/ends-with? name ".sdf") (str/includes? text "$$$$"))
        (js/Promise.resolve (chemistry/combine-records (mapv chemistry/display-mol (molfile/sdf-records text))))
        (re-find #"V(?:2000|3000)" text) (js/Promise.resolve (chemistry/read-mol source))
        (or (str/ends-with? name ".smi") (str/ends-with? name ".smiles")
            (> (count (remove str/blank? (str/split-lines text))) 1))
        (read-smiles-input (remove str/blank? (str/split-lines text)) style link-steps?)
        :else (read-smiles-input [text] style link-steps?))
      (catch :default error (js/Promise.reject error)))))

(defn read-text [text & [filename style options]]
  (.then (read-text-document text filename style options) raster-ink/prepare-document!))

(defn- raster-file? [file]
  (or (raster-artwork/filename? (.-name file)) (raster-artwork/mime? (.-type file))))

(defn- svg-file? [file]
  (or (= "image/svg+xml" (.-type file)) (str/ends-with? (str/lower-case (.-name file)) ".svg")))

(defn- pdf-file? [file]
  (or (pdf/filename? (.-name file)) (pdf/mime? (.-type file))))

(defn read-file [file & [style]]
  (let [filename (.-name file)]
    (cond
      (str/ends-with? (str/lower-case filename) ".cdx") (.then (.arrayBuffer file) read-binary)
        (pdf-file? file) (-> (.arrayBuffer file) (.then read-pdf) (.then raster-ink/prepare-document!))
      (raster-file? file) (.then (.arrayBuffer file) read-raster)
      (svg-file? file) (.then (.text file) #(read-text % "artwork.svg" style))
      :else (.then (.text file) #(read-text % filename style)))))

(defn- read-file-result [file style]
  (-> (js/Promise.resolve file)
      (.then #(read-file % style))
      (.then #(hash-map :fragment %))
      (.catch #(hash-map :file (.-name file) :error (or (some-> % .-message) "Unreadable file")))))

(defn read-files [files style]
  (-> (js/Promise.all (into-array (map #(read-file-result % style) files)))
      (.then (fn [results]
               (let [results (array-seq results)
                     fragments (into [] (keep :fragment) results)
                     failures (filter :file results)
                     names (str/join ", " (map :file failures))]
                 (cond
                   (empty? failures) (chemistry/combine-records fragments)
                   (seq fragments) (m/with-import-notice (chemistry/combine-records fragments) (str "Skipped " names))
                   :else (throw (ex-info (if (next failures)
                                           (str "No readable files · " names)
                                           (str names " · " (:error (first failures)))) {}))))))))

(defn- clipboard-chemical-text [text]
  (cond
    (drawio/source? text) {:source text :format "draw.io" :filename "clipboard.drawio"}
    (cdxml-text? text) {:source text :format "CDXML" :filename "clipboard.cdxml"}
    (rxn-text? (str/triml text)) {:source (str/triml text) :format "RXN" :filename "clipboard.rxn"}
    (and (re-find #"(?m)^[0-9 \t]{6,}V(?:2000|3000)[ \t\r]*$" text)
         (re-find #"(?m)^M[ \t]+END[ \t\r]*$" text))
    (if (str/includes? text "$$$$")
      {:source text :format "SDF" :filename "clipboard.sdf"}
      {:source text :format "MOL" :filename "clipboard.mol"})))

(defn- transferred-svg [data text]
  (let [text (str/trim text)]
    (or (when (or (svg/data-url? text) (re-find #"<svg\b" text)) text)
        (not-empty (.getData data "image/svg+xml"))
        (some (fn [entry]
                (let [source (str/trim entry)]
                  (when (svg/data-url? source) source)))
              (str/split-lines (.getData data "text/uri-list")))
        (when-let [html (not-empty (.getData data "text/html"))]
          ;; A detached template keeps linked images and scripts inert.
          (let [template (.createElement js/document "template")
                _ (set! (.-innerHTML template) html)
                content (.-content template)]
            (or (when-let [element (.querySelector content "svg")]
                  (.serializeToString (js/XMLSerializer.) element))
                (some (fn [element]
                        (let [source (.getAttribute element "src")]
                          (when (svg/data-url? source) source)))
                      (array-seq (.querySelectorAll content "img[src]")))))))))

(defn- read-clipboard-format [{:keys [source filename files format]} style fallback]
  (let [read (-> (if files (read-files files style) (read-text source filename style))
                 (.then (fn [fragment]
                          (if (seq (m/all-items fragment)) fragment
                            (throw (ex-info (str "The clipboard’s " format " drawing is empty.") {}))))))]
    (cond-> read
      fallback (.catch (fn [_]
                         (-> (fallback)
                             (.then (fn [fragment]
                                      (update fragment :warnings
                                              #(into [{:kind :clipboard-format-fallback :items (m/all-items fragment)
                                                       :message (str "Could not read the " format ". Pasted another clipboard format.")}]
                                                     %))))))))))

(defn drop-kind [data]
  ;; A drag-over exposes MIME types, but the files and text can only be read at drop.
  (let [types (set (array-seq (some-> data .-types)))]
    (cond
      (types "Files")
      (let [file-types (into [] (comp (filter #(= "file" (.-kind %))) (map #(.-type %)))
                             (array-seq (.-items data)))]
        (if (and (seq file-types) (every? (some-fn raster-artwork/mime? pdf/mime?) file-types))
          :artwork :drawing))
      (types "image/svg+xml") :artwork
      (types "text/plain") :drawing
      (some types ["text/html" "text/uri-list"]) :artwork)))

(defn read-data [data style & [clipboard?]]
  (when data
    ;; Capture the files and strings while the browser's transfer event is live.
    (let [files (vec (or (seq (array-seq (.-files data)))
                         (keep (fn [item] (when (= "file" (.-kind item)) (.getAsFile item)))
                               (array-seq (.-items data)))))
          text (.getData data "text/plain")
          ;; Files and a full drawing take precedence over alternate artwork.
          dropped-svg (when (and (not clipboard?) (empty? files)
                                 (not (str/starts-with? (str/triml text) "{"))
                                 (not (clipboard-chemical-text text)))
                        (transferred-svg data text))
          pdf-preview? (and clipboard? (= 2 (count files)) (some pdf-file? files) (some raster-file? files))
          formats (when clipboard?
                    (into [] (keep identity)
                          [(when (every? (some-fn raster-file? svg-file? pdf-file?) files)
                             (clipboard-chemical-text text))
                           (when (every? (some-fn raster-file? pdf-file?) files)
                             (when-let [source (transferred-svg data text)]
                               {:source source :filename "clipboard.svg" :format "SVG"}))
                           (when pdf-preview?
                             {:files (filterv pdf-file? files) :format "PDF"})]))
          ordinary (cond
                     pdf-preview? #(read-files (filter raster-file? files) style)
                     (seq files) #(read-files files style)
                     dropped-svg #(read-text dropped-svg "artwork.svg" style)
                     (and (not (str/blank? text))
                          (not-any? (fn [entry] (= (str/trim text) (str/trim (:source entry)))) formats))
                     #(read-text text nil style))]
      (when-let [read (reduce (fn [fallback format] #(read-clipboard-format format style fallback))
                              ordinary (reverse formats))]
        (read)))))

(def ^:private clipboard-text-types #{"text/plain" "text/html" "image/svg+xml"})

(defn- read-clipboard-entry [item type]
  (-> (js/Promise.resolve nil)
      (.then #(.getType item type))
      (.then (fn [blob]
               (if (clipboard-text-types type)
                 (.then (.text blob) #(vector type %))
                 [type blob])))
      (.catch (constantly [type nil]))))

(defn- clipboard-transfer [entries]
  (let [data (js/DataTransfer.)]
    (doseq [[type value] entries]
      (if (clipboard-text-types type)
        (when (str/blank? (.getData data type))
          (.setData data type value))
        (.add (.-items data) (js/File. #js [value] "clipboard-image" #js {:type type}))))
    data))

(defn- read-clipboard-entries [entries style]
  (let [entries (array-seq entries)
        available (filter second entries)
        unreadable (map first (remove second entries))]
    (if-let [read (read-data (clipboard-transfer available) style true)]
      (let [formats (distinct (keep {"image/svg+xml" "SVG" "application/pdf" "PDF"}
                                    (remove (into #{} (map first) available) unreadable)))]
        (cond-> read
          (seq formats)
          (.then (fn [fragment]
                   (m/with-import-notice fragment
                     (str (when-let [notice (m/import-notice fragment)] (str notice " · "))
                          "Could not read the clipboard’s " (str/join " and " formats)
                          ". Using another clipboard format."))))))
      ;; A paste event may still expose the data if direct access to the bytes failed.
      (when-not (seq unreadable)
        (throw (ex-info "No supported drawing on the clipboard." {}))))))

(defn read-clipboard [style]
  (let [clipboard (.-clipboard js/navigator)]
    (if (and clipboard (.-read clipboard) (exists? js/DataTransfer))
      (-> (.read clipboard)
          (.catch (constantly nil))
          (.then (fn [items]
                   (when items
                     (let [entries (for [item (array-seq items)
                                         type (array-seq (.-types item))
                                         :when (or (clipboard-text-types type) (raster-artwork/mime? type) (pdf/mime? type))]
                                     (read-clipboard-entry item type))]
                       (-> (js/Promise.all (into-array entries))
                           (.then #(read-clipboard-entries % style))))))))
      ;; A normal Paste event can still provide access when Clipboard.read is unavailable.
      (js/Promise.resolve nil))))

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
  (if-let [clipboard (.-clipboard js/navigator)]
    (let [text (reaction-smiles/write document)
          write (write-deferred-text clipboard text)]
      (-> (js/Promise.all #js [text write])
          (.then (fn [[text]]
                   (str (cond (seq (:schemes document)) "Reaction SMILES copied"
                              (str/includes? text " |") "CXSMILES copied"
                              :else "SMILES copied")
                        (when-let [warnings (seq (reaction-smiles/warnings document))]
                          (str " · " (str/join " · " warnings))))))))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Save a SMILES file instead."))))

(defn copy-drawio [document]
  (cond
    (empty? (m/all-items document))
    (js/Promise.reject (js/Error. "Draw or select artwork first."))

    (not (some-> js/navigator .-clipboard))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Use Save draw.io."))

    :else
    (let [clipboard (.-clipboard js/navigator)
          export (drawio/clipboard-drawing document)
          write (if (map? export)
                  (.writeText clipboard (:source export))
                  (write-deferred-text clipboard (.then export #(:source %))))]
      (-> (js/Promise.all #js [export write])
          (.then (fn [[{:keys [warnings]}]]
                   (str/join " · " (cons "Diagram copied. Use Edit → Paste in draw.io."
                                         (concat (drawing/artwork-warnings document) warnings)))))))))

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
