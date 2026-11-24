(ns molsketch-cljs.formats.drawio
  (:require [clojure.string :as str]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn- encoded-model? [text]
  (re-find #"(?i)^\s*%3c(?:mxfile|mxGraphModel)(?:%20|%3e|%09|%0[ad])" text))

(defn source? [text]
  (boolean (or (encoded-model? text)
               (re-find #"^\s*(?:(?:<\?[^?]*\?>|<!--[\s\S]*?-->)\s*)*<(?:mxfile|mxGraphModel)\b" text))))

(defn- children [element tag]
  (filter #(= tag (.-nodeName %)) (array-seq (some-> element .-childNodes))))

(defn- attribute [element key]
  (when element (not-empty (.getAttribute element key))))

(defn- root [source]
  (.-documentElement (xml/parse source)))

(defn- decompress [payload]
  (let [total (volatile! 0)
        ;; Bound the expanded, URL-encoded XML before materialising it as a string.
        limit (js/TransformStream.
               #js {:transform (fn [chunk controller]
                                 (if (> (vswap! total + (.-byteLength chunk)) (* 64 1024 1024))
                                   (.error controller (js/Error. "The compressed draw.io page is too large."))
                                   (.enqueue controller chunk)))})
        stream (-> (js/Blob. #js [(base64/decodeStringToUint8Array payload)])
                   .stream
                   (.pipeThrough (js/DecompressionStream. "deflate-raw"))
                   (.pipeThrough limit))]
    (-> (.text (js/Response. stream))
        (.then #(root (js/decodeURIComponent %))))))

(defn- page-model [diagram]
  (or (first (children diagram "mxGraphModel"))
      (when-let [payload (some-> diagram .-textContent str/trim not-empty)]
        (decompress payload))))

(defn- image-source [style]
  (when-let [[_ source encoding payload] (re-find #"(?i)(?:^|;)image=(data:image/svg\+xml(;base64)?,([^;]+))"
                                                   (or style ""))]
    ;; draw.io usually omits the MIME parameter for Base64 cell images.
    (if (and (nil? encoding) (re-matches #"[A-Za-z0-9+/=\s]+" payload))
      (str svg/data-url-prefix (str/replace payload #"\s+" ""))
      source)))

(defn- cell-entries [model]
  (let [layers (first (children model "root"))]
    (keep (fn [entry]
            (when-let [cell (if (= "mxCell" (.-nodeName entry)) entry (first (children entry "mxCell")))]
              {:id (or (attribute entry "id") (attribute cell "id"))
               :parent (attribute cell "parent")
               :vertex? (= "1" (attribute cell "vertex"))
               :edge? (= "1" (attribute cell "edge"))
               :label (or (attribute entry "label") (attribute cell "value"))
               :style (attribute cell "style")
               :geometry (first (children cell "mxGeometry"))}))
          (array-seq (some-> layers .-childNodes)))))

(defn- coordinate [element key]
  (js/Number (or (attribute element key) "0")))

(defn- cell-centre [cells {:keys [id parent geometry]}]
  (let [width (coordinate geometry "width") height (coordinate geometry "height")
        x (coordinate geometry "x") y (coordinate geometry "y")]
    (when (and (every? js/Number.isFinite [x y width height]) (pos? width) (pos? height)
               (not= "1" (attribute geometry "relative")))
      (loop [centre [(+ x (/ width 2)) (+ y (/ height 2))] parent parent seen #{id}]
        (if (nil? parent)
          (v/scale centre (/ 72 96))
          (when-let [{next-parent :parent geometry :geometry edge? :edge?} (get cells parent)]
            (let [offset [(coordinate geometry "x") (coordinate geometry "y")]]
              (when (and (not (seen parent)) (not edge?) (not= "1" (attribute geometry "relative"))
                         (every? js/Number.isFinite offset))
                (recur (v/translate centre offset) next-parent (conj seen parent))))))))))

(defn- read-image [cell]
  (when-let [source (image-source (:style cell))]
    (try
      (let [document (svg/read-data-url source)]
        (when (seq (m/all-items document)) document))
      (catch :default _ nil))))

(defn- arrange-in-row [documents]
  (when-let [first-document (first documents)]
    (let [[_ top right] (drawing/bounds first-document)
          gap (* 2 (:bond-length (drawing/style first-document {})))]
      (first
       (reduce (fn [[drawing cursor] document]
                 (let [[left page-top page-right] (drawing/bounds document)
                       offset [(- cursor left) (- top page-top)]]
                   [(first (m/append-document drawing document offset)) (+ cursor (- page-right left) gap)]))
               [first-document (+ right gap)] (rest documents))))))

(defn- place-on-page [images]
  (let [{origin :centre original :document} (first images)
        anchor (v/box-center (drawing/bounds original))]
    (reduce (fn [canvas {:keys [document centre]}]
              (let [target (v/translate anchor (v/displacement origin centre))
                    offset (v/displacement (v/box-center (drawing/bounds document)) target)]
                (first (m/append-document canvas document offset))))
            original (rest images))))

(defn- read-page [model]
  (when model
    (when-not (= "mxGraphModel" (.-nodeName model))
      (throw (ex-info "Expected a draw.io page." {})))
    (let [entries (cell-entries model)
          cells (into {} (map (juxt :id identity)) entries)
          {:keys [images skipped]}
          (reduce (fn [page {:keys [vertex? edge? style label] :as cell}]
                    (if-let [document (when vertex? (read-image cell))]
                      (cond-> (update page :images conj {:document document :centre (cell-centre cells cell)})
                        label (update :skipped inc))
                      (if (or edge? (and vertex? (or label (not (re-find #"(?:^|;)group(?:;|$)" (or style ""))))))
                        (update page :skipped inc)
                        page)))
                  {:images [] :skipped 0} entries)
          missing-positions? (and (next images) (some (comp nil? :centre) images))]
      {:document (cond
                   (empty? images) nil
                   missing-positions? (arrange-in-row (map :document images))
                   :else (place-on-page images))
       :skipped skipped
       :missing-positions? missing-positions?})))

(defn read-drawing [source]
  ;; Desktop copies URI-encoded XML. The web editor can copy the raw model.
  (let [element (root (if (encoded-model? source) (js/decodeURIComponent (str/trim source)) source))
        pages (case (.-nodeName element)
                "mxGraphModel" [element]
                "mxfile" (children element "diagram")
                (throw (ex-info "Expected a draw.io file or clipboard selection." {})))
        read-page! #(-> (js/Promise.resolve %)
                        (.then (if (= "mxfile" (.-nodeName element)) page-model identity))
                        (.then read-page))]
    (-> (reduce (fn [previous page]
                  (.then previous (fn [results] (.then (read-page! page) #(conj results %)))))
                (js/Promise.resolve []) pages)
        (.then (fn [results]
                 (let [documents (keep :document results)
                       skipped (reduce + (keep :skipped results))
                       notice (str/join " · " (cond-> ["Recovered SVG cells at their original size and orientation"]
                                                (pos? skipped) (conj (str "Skipped " skipped " diagram item" (when (> skipped 1) "s")))
                                                (some :missing-positions? results) (conj "Placed cells with unresolved positions in a row")))]
                   (if (seq documents)
                     (m/with-import-notice (arrange-in-row documents) notice)
                     (throw (ex-info "This draw.io diagram has no readable embedded SVG cells." {})))))))))

(defn- image-model [source {:keys [width height]}]
  ;; draw.io stores the SVG's base64 payload without the MIME parameter in cell styles.
  (let [image (str "data:image/svg+xml," (subs (svg/data-url source) (count svg/data-url-prefix)))
        model-length #(* % (/ 96 72))]
    [:mxGraphModel
     [:root
      [:mxCell {:id "0"}]
      [:mxCell {:id "1" :parent "0"}]
      [:mxCell {:id "2" :parent "1" :vertex 1
                :style (str "shape=image;imageAspect=1;aspect=fixed;image=" image ";")}
       [:mxGeometry {:as "geometry" :x 30 :y 30 :width (model-length width) :height (model-length height)}]]]]))

(defn- prepare-drawing [document wrap]
  (let [frame (drawing/export-frame document)
        svg (svg/prepare-drawing document frame)
        finish (fn [{:keys [source] :as result}]
                 (assoc result :source (xml/hiccup (wrap (image-model source frame)))))]
    (if (map? svg) (finish svg) (.then svg finish))))

(defn clipboard-drawing [document]
  (prepare-drawing document identity))

(defn export-drawing [document]
  (js/Promise.resolve
   (prepare-drawing document (fn [model] [:mxfile [:diagram {:id "drawing" :name "Drawing"} model]]))))
