(ns molsketch-cljs.transfer
  (:require [clojure.string :as str]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-aromatic :as aromatic]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.drawio :as drawio]
            [molsketch-cljs.formats.ket :as ket]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.pdf :as pdf]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.raster-pixels :as raster-pixels]
            [molsketch-cljs.chemistry :as chemistry]))

(defn export-title [opened fallback selection?]
  (let [stem (some-> opened (str/replace #"\.[^.]+$" "") str/trim not-empty)]
    (str (or stem fallback) (when selection? " selection"))))

(defn export-filename [opened fallback selection?]
  (let [[_ stem extension] (re-matches #"(.+)(\.[^.]+)" fallback)]
    (str (export-title opened stem selection?) extension)))

(defn download [content mime filename]
  (let [blob (js/Blob. #js [content] #js {:type mime})
        url (.createObjectURL js/URL blob)
        a (.createElement js/document "a")]
    (set! (.-href a) url)
    (set! (.-download a) filename)
    (.click a)
    (js/setTimeout #(.revokeObjectURL js/URL url) 10000)))

(defn drag-svg! [data source]
  (let [url (svg/data-url source)]
    (set! (.-effectAllowed data) "copy")
    (.setData data "image/svg+xml" source)
    (.setData data "text/uri-list" url)
    (.setData data "text/plain" url)))

(defn read-smiles-input [lines style link-steps?]
  (let [read-line #(-> (reaction-smiles/read-record % style) (.then (fn [fragment] (m/with-import-style-mode fragment :generated))))]
    (-> (js/Promise.all (into-array (map read-line lines)))
        (.then #(chemistry/combine-records (vec %)))
        (.then #(if link-steps? (reaction-smiles/connect-records %) %))
        (.then #(cond-> % (nil? style) (m/with-import-style-mode nil))))))

(defn- restore-marked-aromatic [document marked face-styles]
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
                                     hidden? (assoc :hidden? true)))))]
                 (into [] (keep (fn [entry]
                                  (let [systems (into [] (keep restore) (:systems entry))]
                                    (when (seq systems) (assoc entry :systems systems)))))
                       (m/current-aromatic perceived)))))))

(defn- restore-visible-aromatic [document]
  (let [marked (aromatic/marked-bond-presentations document)]
    (if (seq marked)
      (-> (restore-marked-aromatic document marked (aromatic/marked-face-styles document))
          (.then (fn [entries]
                   (if (seq entries)
                     (let [aromatic (into (m/aromatic-entries document) entries)
                           fallback? (some (complement :hidden?) (mapcat :systems entries))]
                       (cond-> (-> document (assoc :aromatic aromatic)
                                   (assoc-in [:cdx-source :baseline :aromatic] aromatic))
                         fallback? (assoc-in [:cdx-source :tree :aromatic-omissions] true)))
                     document))))
      (js/Promise.resolve document))))

(defn- abbreviation-aromatic [document [id {:keys [abbreviation cdx-path]}]]
  (when (and abbreviation cdx-path)
    (let [source (get-in (get-in document [:cdx-source :tree]) cdx-path)
          fragment (first (filter #(= 0x8003 (:tag %)) (:children source)))
          bonds (filter #(and (= 0x8005 (:tag %)) (contains? (:bonds abbreviation) (:id %))) (:children fragment))
          marked (aromatic/bond-presentations bonds)]
      (when (seq marked)
        (let [ports (if (seq (:ports abbreviation)) (map :atom (:ports abbreviation))
                        (when (seq (m/neighbours document id)) [(:attachment abbreviation)]))
              graph (reduce (fn [graph atom]
                              (let [[graph stub] (m/add-atom graph [0 0])]
                                (m/connect graph atom stub)))
                            (merge m/blank (select-keys abbreviation [:nodes :bonds])
                                   {:style (:style document)}) ports)
              atoms (vec (sort (keys (:nodes abbreviation))))
              signature (m/aromatic-signature abbreviation atoms)]
          (-> (restore-marked-aromatic graph marked (aromatic/face-styles bonds))
              (.then (fn [entries]
                       [id (mapv #(assoc % :atoms atoms :signature signature) entries)]))))))))

(defn- restore-native-aromatic [document]
  (-> (restore-visible-aromatic document)
      (.then (fn [document]
               (if-let [pending (seq (keep #(abbreviation-aromatic document %) (:nodes document)))]
                 (-> (js/Promise.all (into-array pending))
                     (.then (fn [entries]
                              (reduce (fn [document [id entries]]
                                        (if (seq entries)
                                          (-> document
                                              (assoc-in [:nodes id :abbreviation :aromatic] entries)
                                              (assoc-in [:cdx-source :baseline :nodes id :abbreviation :aromatic] entries))
                                          document)) document (array-seq entries)))))
                 document)))))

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

(def ^:private chemical-file-types
  {"chemical/x-cdx" [".cdx" "CDX"]
   "chemical/x-cdxml" [".cdxml" "CDXML"]
   "chemical/x-mdl-rxnfile" [".rxn" "RXN"]
   "chemical/x-mdl-sdfile" [".sdf" "SDF"]
   "chemical/x-mdl-molfile" [".mol" "MOL"]
   "chemical/x-daylight-smiles" [".smi" "SMILES"]})

(defn- mime-type [type]
  (-> (or type "") str/lower-case (str/replace #"^web " "") (str/split #";" 2) first str/trim))

(defn- read-svg [source]
  (or (drawio/read-exported-svg source) (js/Promise.resolve (svg/read source))))

(defn- read-text-document [text filename style {:keys [link-steps?]}]
  (let [source text text (str/trimr text) name (str/lower-case (or filename ""))]
    (try
      (cond
        (or (str/ends-with? name ".rxn") (rxn-text? text)) (js/Promise.resolve (rxn/read source style))
        (str/ends-with? name ".cdxml") (restore-native-aromatic (cdxml/read source))
        (str/ends-with? name ".ket") (js/Promise.resolve (ket/read source))
        (str/starts-with? (str/triml text) "{") (js/Promise.resolve (native/read text))
        (svg/data-url? (str/triml text)) (read-svg (svg/data-url-source (str/triml text)))
        (raster-artwork/data-url? (str/triml text)) (raster-document (raster-artwork/from-data-url (str/triml text)))
        (or (str/ends-with? name ".drawio") (drawio/source? text)) (drawio/read-drawing source)
        (cdxml-text? text) (restore-native-aromatic (cdxml/read source))
        (or (str/ends-with? name ".svg") (re-find #"<svg\b" text)) (read-svg text)
        (or (str/ends-with? name ".sdf") (str/includes? text "$$$$"))
        (js/Promise.resolve (chemistry/combine-records (mapv chemistry/display-mol (molfile/sdf-records text))))
        (or (str/ends-with? name ".mol") (re-find #"V(?:2000|3000)" text)) (js/Promise.resolve (chemistry/read-mol source))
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
  (let [name (.-name file)
        [extension] (chemical-file-types (mime-type (.-type file)))
        filename (if (and extension (not (str/ends-with? (str/lower-case name) extension)))
                   (str name extension)
                   name)]
    (cond
      (str/ends-with? (str/lower-case filename) ".cdx") (.then (.arrayBuffer file) read-binary)
      extension (.then (.text file) #(read-text % filename style))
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

(defn- transferred-artwork [get-data text include-raster?]
  (let [text (str/trim text)
        urls (map str/trim (str/split-lines (get-data "text/uri-list")))
        html (delay
               (when-let [source (not-empty (get-data "text/html"))]
                 ;; A detached template keeps linked images and scripts inert.
                 (let [template (.createElement js/document "template")]
                   (set! (.-innerHTML template) source)
                   (.-content template))))
        images (delay (when-let [content @html]
                        (map #(str/trim (.getAttribute % "src"))
                             (array-seq (.querySelectorAll content "img[src]")))))
        vector (or (when (or (svg/data-url? text) (re-find #"<svg\b" text)) text)
                   (not-empty (get-data "image/svg+xml"))
                   (first (filter svg/data-url? urls))
                   (when-let [element (some-> @html (.querySelector "svg"))]
                     (.serializeToString (js/XMLSerializer.) element))
                   (first (filter svg/data-url? @images)))
        raster (when include-raster?
                 (or (when (raster-artwork/data-url? text) text)
                     (first (filter raster-artwork/data-url? urls))
                     (first (filter raster-artwork/data-url? @images))))]
    (cond-> []
      vector (conj {:source vector :filename "artwork.svg" :format "SVG"})
      raster (conj {:source raster :format "embedded image"}))))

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

(defn- read-formats [formats style fallback]
  (when-let [read (reduce (fn [fallback format] #(read-clipboard-format format style fallback))
                          fallback (reverse formats))]
    (read)))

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
          get-data #(.getData data %)
          ;; Files and a full drawing take precedence over alternate artwork.
          chemical (clipboard-chemical-text text)
          pdf-preview? (and clipboard? (= 2 (count files)) (some pdf-file? files) (some raster-file? files))
          artwork? (if clipboard?
                     (every? (some-fn raster-file? pdf-file?) files)
                     (and (empty? files) (not chemical) (not (str/starts-with? (str/triml text) "{"))))
          formats (cond-> []
                    (and clipboard? chemical (every? (some-fn raster-file? svg-file? pdf-file?) files))
                    (conj chemical)
                    artwork? (into (transferred-artwork get-data text (empty? files)))
                    pdf-preview? (conj {:files (filterv pdf-file? files) :format "PDF"}))
          ordinary (cond
                     pdf-preview? #(read-files (filter raster-file? files) style)
                     (seq files) #(read-files files style)
                     (and (not (str/blank? text))
                          (not-any? (fn [entry] (= (str/trim text) (str/trim (:source entry)))) formats))
                     #(read-text text nil style))]
      (read-formats formats style ordinary))))

(def ^:private clipboard-text-types #{"text/plain" "text/html" "text/uri-list" "image/svg+xml"})

(def ^:private clipboard-format-rank
  (zipmap ["CDX" "CDXML" "draw.io" "RXN" "SDF" "MOL" "SMILES" "SVG" "PDF" "PNG" "WebP" "GIF" "JPEG"
           "embedded image"] (range)))

(defn- read-clipboard-entry [item type]
  (let [mime (mime-type type)
        [extension chemical] (chemical-file-types mime)
        artwork ({"image/svg+xml" "SVG" "application/pdf" "PDF"
                  "image/png" "PNG" "image/webp" "WebP" "image/gif" "GIF" "image/jpeg" "JPEG"} mime)
        format (or chemical artwork)]
    (when (or format (clipboard-text-types mime))
      (-> (js/Promise.resolve nil)
          (.then #(.getType item type))
          (.then (fn [blob]
                   (if (clipboard-text-types mime)
                     (.then (.text blob) #(hash-map :mime mime :text % :format format))
                     {:mime mime :format format
                      :files [(js/File. #js [blob] (str "clipboard" extension) #js {:type mime})]})))
          (.catch (constantly {:mime mime :format format :unreadable? true}))))))

(defn- read-item-representations [entries style]
  (let [unreadable (filter :unreadable? entries)
        available (remove :unreadable? entries)
        available-mimes (into #{} (map :mime) available)
        texts (into {} (comp (filter :text) (map (juxt :mime :text))) available)
        get-data #(get texts % "")
        text (get-data "text/plain")
        formats (sort-by #(clipboard-format-rank (:format %))
                         (concat (filter :files available)
                                 (when-let [chemical (clipboard-chemical-text text)] [chemical])
                                 (transferred-artwork get-data text true)))
        fallback (when (and (not (str/blank? text))
                            (not-any? #(= (str/trim text) (some-> (:source %) str/trim)) formats))
                   #(read-text text nil style))]
    (if-let [read (read-formats formats style fallback)]
      (.then read (fn [fragment]
                    ;; A missing optional bitmap does not limit an editable transfer.
                    (let [failed (distinct
                                  (keep (fn [{:keys [mime format]}]
                                          (when (and (not (available-mimes mime))
                                                     (or (chemical-file-types mime) (#{"SVG" "PDF"} format)))
                                            format))
                                        unreadable))]
                      (cond-> fragment
                        (seq failed)
                        (m/with-import-notice (str "Could not read the clipboard’s " (str/join " and " failed)
                                                   ". Using another clipboard format."))))))
      ;; A paste event may still receive the bytes if the direct read failed.
      (when-not (seq unreadable)
        (throw (ex-info "No supported drawing on the clipboard." {}))))))

(defn- read-clipboard-item [item style]
  (let [reads (into-array (keep #(read-clipboard-entry item %) (array-seq (.-types item))))]
    (if (pos? (alength reads))
      (-> (js/Promise.all reads)
          (.then #(read-item-representations (array-seq %) style))
          (.then #(hash-map :fragment %))
          (.catch #(hash-map :error %)))
      (js/Promise.resolve nil))))

(defn- combine-clipboard-items [results]
  (let [results (array-seq results)
        fragments (into [] (keep :fragment) results)
        skipped (- (count results) (count fragments))]
    (cond
      (seq fragments)
      (cond-> (chemistry/combine-records fragments)
        (pos? skipped) (m/with-import-notice (str "Skipped " skipped " clipboard item" (when (> skipped 1) "s") ".")))

      (some :error results) (throw (some :error results))
      (not-any? some? results) (throw (ex-info "No supported drawing on the clipboard." {})))))

(defn read-clipboard [style]
  (let [clipboard (.-clipboard js/navigator)
        representations (if (some-> clipboard .-read)
                          (-> (.read clipboard)
                              (.catch (constantly nil))
                              (.then (fn [items]
                                       (when-let [items (some-> items array-seq seq)]
                                         (-> (js/Promise.all (into-array (map #(read-clipboard-item % style) items)))
                                             (.then combine-clipboard-items))))))
                          (js/Promise.resolve nil))]
    (.then representations
           (fn [fragment]
             (or fragment
                 (when (some-> clipboard .-readText)
                   (-> (.readText clipboard)
                       (.catch (constantly nil))
                       (.then #(when-not (str/blank? %)
                                 (read-item-representations [{:mime "text/plain" :text %}] style))))))))))

(defn- write-deferred-text [clipboard text]
  ;; WebKit requires initiating the write during the original click or key press.
  (if (and (exists? js/ClipboardItem) (.-write clipboard))
    (.write clipboard
            #js [(js/ClipboardItem.
                  #js {"text/plain" (.then text #(js/Blob. #js [%] #js {:type "text/plain"}))})])
    (.then text #(.writeText clipboard %))))

(defn result-message [{:keys [message warnings]} separator]
  (str/join separator (cond->> warnings message (cons message))))

(defn copy-chemdraw [document]
  (cond
    (empty? (m/all-items document))
    (js/Promise.reject (js/Error. "Draw or select artwork first."))

    (not (some-> js/navigator .-clipboard))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Use Save CDXML."))

    :else
    (let [clipboard (.-clipboard js/navigator)
          ordered? (some #(m/tetrahedral-order document %) (keys (:nodes document)))
          deferred? (or ordered? (analysis/pending? document))
          prepared (if deferred?
                     (.then (analysis/await-pending document)
                            #(if ordered? (chemistry/prepare-chemdraw-stereo %) %)) document)
          write (if deferred?
                  (write-deferred-text clipboard (.then prepared cdxml/write-for-transfer))
                  (.writeText clipboard (cdxml/write-for-transfer document)))]
      (-> (js/Promise.all #js [prepared write])
          (.then (fn [[document]]
                   {:message "CDXML copied. Use Paste Special in ChemDraw."
                    :warnings (concat (analysis/warnings document) (cdxml/export-warnings document))}))))))

(defn copy-smiles [document]
  (if-let [clipboard (.-clipboard js/navigator)]
    (let [text (reaction-smiles/write document)
          ;; Some browsers reject a deferred clipboard write before the
          ;; chemical conversion has finished. Report its error first.
          write-result (.then (write-deferred-text clipboard text) (constantly nil) identity)]
      (-> (js/Promise.all #js [text write-result])
          (.then (fn [[text clipboard-error]]
                   (when clipboard-error (throw clipboard-error))
                   {:message (cond (and (seq (:schemes document)) (str/includes? text " |")) "Reaction CXSMILES copied"
                                   (seq (:schemes document)) "Reaction SMILES copied"
                                   (str/includes? text " |") "CXSMILES copied"
                                   :else "SMILES copied")
                    :warnings (concat (reaction-smiles/warnings document) (drawing/embedded-artwork-omission document))}))))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Save a SMILES file instead."))))

(defn copy-drawio [document]
  (cond
    (empty? (m/all-items document))
    (js/Promise.reject (js/Error. "Draw or select artwork first."))

    (not (some-> js/navigator .-clipboard))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Use Save draw.io."))

    :else
    (let [clipboard (.-clipboard js/navigator)
          prepared (analysis/await-pending document)
          export (if (analysis/pending? document) (.then prepared drawio/clipboard-drawing)
                    (drawio/clipboard-drawing document))
          write (if (map? export)
                  (.writeText clipboard (:source export))
                  (write-deferred-text clipboard (.then export #(:source %))))]
      (-> (js/Promise.all #js [export write prepared])
          (.then (fn [[{:keys [warnings]} _ document]]
                   {:message "Diagram copied. Use Edit → Paste in draw.io."
                    :warnings (concat (analysis/warnings document) (drawing/artwork-warnings document) warnings)}))))))

(defn copy-svg [document]
  (if-let [clipboard (.-clipboard js/navigator)]
    (let [prepared (analysis/await-pending document)
          export (.then prepared svg/export-drawing)
          source (.then export #(:source %))
          url (.then source svg/data-url)
          copy-link (fn []
                      (-> (write-deferred-text clipboard url)
                          (.then (constantly {:message "SVG link copied for draw.io or molsketch"
                                             :svg-link? true}))))
          write (if (and (exists? js/ClipboardItem) (.-supports js/ClipboardItem) (.-write clipboard))
                  (let [svg? (.supports js/ClipboardItem "image/svg+xml")
                        html? (.supports js/ClipboardItem "text/html")
                        data #js {"text/plain" (.then url #(js/Blob. #js [%] #js {:type "text/plain"}))}]
                    (when svg?
                      (aset data "image/svg+xml"
                            (.then source #(js/Blob. #js [%] #js {:type "image/svg+xml"}))))
                    (when html?
                      ;; PowerPoint imports an SVG embedded in an HTML image.
                      (aset data "text/html"
                            (.then url #(js/Blob. #js [(str "<html><body><img src=\"" % "\"></body></html>")]
                                                  #js {:type "text/html"}))))
                    (if (or svg? html?)
                      (try
                        ;; Start during the click so browsers can defer encoding the artwork.
                        (-> (.write clipboard #js [(js/ClipboardItem. data)])
                            (.then (constantly {:message "SVG artwork copied"}))
                            (.catch (fn [_] (copy-link))))
                        (catch :default _ (copy-link)))
                      (copy-link)))
                  (copy-link))]
      (-> (js/Promise.all #js [write export prepared])
          (.then (fn [[result {:keys [warnings]} document]]
                   (assoc result :warnings
                          (concat (analysis/warnings document) (drawing/artwork-warnings document) warnings))))))
    (js/Promise.reject (js/Error. "Clipboard access is unavailable. Use Save SVG."))))

(defn copy-picture [document]
  (let [clipboard (.-clipboard js/navigator)]
    (cond
      (empty? (m/all-items document))
      (js/Promise.reject (js/Error. "Draw or select artwork first."))

      (not (and (exists? js/ClipboardItem) clipboard (.-write clipboard)))
      (js/Promise.reject (js/Error. "Picture clipboard access is unavailable. Use Save SVG."))

      :else
      (let [prepared (analysis/await-pending document)
            export (.then prepared
                         (fn [document]
                           (let [frame (drawing/export-frame document)]
                             (.then (js/Promise.resolve (svg/prepare-drawing document frame))
                                    #(assoc % :frame frame)))))
            png (.then export (fn [{:keys [source frame]}] (raster-pixels/svg-png-blob source frame)))
            write (fn [svg?]
                    ;; PowerPoint prefers plain text to an image if the item contains both.
                    (let [data #js {"image/png" png}]
                      (when svg?
                        (aset data "image/svg+xml"
                              (.then export #(js/Blob. #js [(:source %)] #js {:type "image/svg+xml"}))))
                      (.write clipboard #js [(js/ClipboardItem. data)])))
            write-result (if (and (.-supports js/ClipboardItem) (.supports js/ClipboardItem "image/svg+xml"))
                           (try
                             (.catch (write true) (fn [_] (write false)))
                             (catch :default _ (write false)))
                           (write false))]
        (-> (js/Promise.all #js [write-result png export prepared])
            (.then (fn [[_ _ {:keys [warnings]} document]]
                     {:message "Picture copied"
                      :warnings (concat (analysis/warnings document) (drawing/artwork-warnings document) warnings)})))))))
