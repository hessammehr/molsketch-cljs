(ns molsketch-cljs.formats.drawio
  (:require [clojure.string :as str]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.arrows :as arrows]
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

(defn- cell-frame [cells {:keys [id parent geometry]}]
  (let [width (coordinate geometry "width") height (coordinate geometry "height")
        x (coordinate geometry "x") y (coordinate geometry "y")]
    (when (and (every? js/Number.isFinite [x y width height]) (pos? width) (pos? height)
               (not= "1" (attribute geometry "relative")))
      (loop [centre [(+ x (/ width 2)) (+ y (/ height 2))] parent parent seen #{id}]
        (if (nil? parent)
          {:centre (v/scale centre 0.75) :size (v/scale [width height] 0.75)}
          (when-let [{next-parent :parent geometry :geometry edge? :edge?} (get cells parent)]
            (let [offset [(coordinate geometry "x") (coordinate geometry "y")]]
              (when (and (not (seen parent)) (not edge?) (not= "1" (attribute geometry "relative"))
                         (every? js/Number.isFinite offset))
                (recur (v/translate centre offset) next-parent (conj seen parent))))))))))

(defn- read-image [cell]
  (when-let [source (image-source (:style cell))]
    (try
      (let [{:keys [document] :as image} (svg/read-image-url source)]
        (when (seq (m/all-items document)) image))
      (catch :default _ nil))))

(defn- style-fields [style]
  (into {} (keep (fn [field]
                   (let [[key value] (str/split field #"=" 2)]
                     (when value [key value]))))
        (str/split (or style "") #";")))

(def ^:private style-dimensions
  (into [:bond-length :line-width :bold-width :bond-spacing-abs :margin :hash-spacing :font-size :line-spacing]
        arrows/head-dimensions))

(defn- scale-dimensions [values keys factor]
  (reduce (fn [result k] (cond-> result (number? (get result k)) (update k * factor))) values keys))

(defn- scale-ink [document factor]
  (let [style #(scale-dimensions % style-dimensions factor)
        entity (fn [item runs dimensions]
                 (cond-> (scale-dimensions item dimensions factor)
                   (:style item) (update :style style)
                   (seq (runs item)) (update runs #(mapv (fn [run] (scale-dimensions run [:size] factor)) %))))
        circle (fn [system]
                 (cond-> system
                   (:circle-style system) (update :circle-style style)
                   (:face-styles system) (update :face-styles update-vals style)))]
    (cond-> (-> document
                (assoc :style (style (drawing/style document {})))
                (update :nodes update-vals #(entity % :label-runs []))
                (update :bonds update-vals #(entity % :label-runs []))
                (update :objects update-vals #(entity % :runs [:shaft-spacing :no-go-size :wrap-width]))
                (m/rescale-mol-units factor))
      (seq (:aromatic document)) (update :aromatic #(mapv (fn [entry] (update entry :systems (fn [systems] (mapv circle systems)))) %)))))

(defn- orient-image [{:keys [centre size document editable?]} frame style]
  (let [fields (style-fields style)
        raw-angle (js/Number (get fields "rotation" "0"))
        flipped? #(or (= "1" (fields (str "flip" %))) (= "1" (fields (str "imageFlip" %))))
        flips [(flipped? "H") (flipped? "V")]
        turn? (and editable? (every? true? flips))
        angle (v/signed-angle (+ (if (js/Number.isFinite raw-angle) raw-angle 0) (if turn? 180 0)))
        ratios (if frame (mapv / (:size frame) size) [1 1])
        usable? (every? #(and (js/Number.isFinite %) (pos? %)) ratios)
        ratios (if usable? (mapv #(if (< (abs (- % 1)) 1e-10) 1 %) ratios) [1 1])
        [sx sy] ratios
        contain? (not= "0" (fields "imageAspect"))
        stretched? (and (not contain?) (> (abs (- sx sy)) (* 1e-6 (max sx sy))))
        factor (min sx sy)
        ratios (if (or contain? editable?) [factor factor] ratios)
        [sx sy] (mapv (fn [scale flip?] (if (and flip? (not editable?)) (- scale) scale)) ratios flips)
        pose (fn [point]
               (v/transform-with-origin
                (fn [[x y]] (v/rotate-degrees [(* sx x) (* sy y)] (- angle))) point centre))
        placed (if (and (= 1 sx sy) (zero? angle))
                 document
                 (cond-> (m/transform-selection document #{} pose false)
                   (and editable? (not= factor 1)) (scale-ink factor)
                   (not (zero? angle))
                   (update :objects update-vals
                           (fn [item]
                             (cond-> item (= :text (:kind item))
                               (update :rotation #(v/signed-angle (+ (or % 0) angle))))))))]
    {:document placed :source-centre centre :centre (:centre frame)
     :proportional? (and editable? stretched?)
     :unmirrored? (and editable? (not turn?) (some true? flips))
     :missing-size? (not usable?)}))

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
  (let [{origin :centre original :document anchor :source-centre} (first images)]
    (reduce (fn [canvas {:keys [document centre source-centre]}]
              (let [target (v/translate anchor (v/displacement origin centre))
                    offset (v/displacement source-centre target)]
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
                    (if-let [image (when vertex? (read-image cell))]
                      (cond-> (update page :images conj (orient-image image (cell-frame cells cell) style))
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
       :skipped skipped :proportional? (some :proportional? images)
       :unmirrored? (some :unmirrored? images) :missing-size? (some :missing-size? images)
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
                       notice (str/join " · " (cond-> ["Recovered SVG cells"]
                                                (pos? skipped) (conj (str "Skipped " skipped " diagram item" (when (> skipped 1) "s")))
                                                (some :proportional? results) (conj "Kept editable chemistry proportional in stretched cells")
                                                (some :unmirrored? results) (conj "Kept the original handedness of mirrored chemistry")
                                                (some :missing-size? results) (conj "Kept the original size of cells with unusable dimensions")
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
