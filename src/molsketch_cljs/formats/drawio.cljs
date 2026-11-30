(ns molsketch-cljs.formats.drawio
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.emf-svg :as geometry]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.svg-artwork :as artwork]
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
               :visible? (not (contains? #{"0" "false"} (attribute cell "visible")))
               :collapsed? (contains? #{"1" "true"} (attribute cell "collapsed"))
               :vertex? (= "1" (attribute cell "vertex"))
               :edge? (= "1" (attribute cell "edge"))
               :label (or (attribute entry "label") (attribute cell "value"))
               :style (attribute cell "style")
               :geometry (first (children cell "mxGeometry"))}))
          (array-seq (some-> layers .-childNodes)))))

(defn- visible-cell? [cells {:keys [id parent visible?]}]
  (and visible?
       (loop [parent parent seen #{id}]
         (if-let [ancestor (when parent (cells parent))]
           (cond
             (or (not (:visible? ancestor)) (:collapsed? ancestor)) false
             (seen parent) true
             :else (recur (:parent ancestor) (conj seen parent)))
           true))))

(defn- diagram-item? [{:keys [vertex? edge? style label]}]
  (or edge? (and vertex? (or label (not (re-find #"(?:^|;)group(?:;|$)" (or style "")))))))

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

(defn- read-image [cell rendered-source]
  (when-let [source (image-source (:style cell))]
    (try
      (when (or (nil? rendered-source) (= source rendered-source)
                (= (svg/data-url-source source) (svg/data-url-source rendered-source)))
        (let [{:keys [document] :as image} (svg/read-image-url source)]
          (when (seq (m/all-items document)) image)))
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
    {:document placed :source-centre centre :centre (:centre frame) :editable? editable? :angle angle
     :render-size (mapv #(* %1 (abs %2)) size [sx sy])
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

(defn- read-page [model & [visible]]
  (when model
    (when-not (= "mxGraphModel" (.-nodeName model))
      (throw (ex-info "Expected a draw.io page." {})))
    (let [entries (cell-entries model)
          cells (into {} (map (juxt :id identity)) entries)
          [shown hidden] (if visible
                           [(filter (comp visible :id) entries)]
                           (let [by-visibility (group-by (partial visible-cell? cells) entries)]
                             [(by-visibility true) (by-visibility false)]))
          {:keys [images skipped]}
          (reduce (fn [page {:keys [id vertex? style label] :as cell}]
                    (if-let [image (when vertex? (read-image cell (get visible id)))]
                      (cond-> (update page :images conj (assoc (orient-image image (cell-frame cells cell) style) :id id))
                        label (update :skipped inc))
                      (cond-> page (diagram-item? cell) (update :skipped inc))))
                  {:images [] :skipped 0} shown)
          missing-positions? (and (next images) (some (comp nil? :centre) images))]
      {:document (cond
                   (empty? images) nil
                   missing-positions? (arrange-in-row (map :document images))
                   :else (place-on-page images))
       :skipped skipped :omitted? (some diagram-item? hidden)
       :proportional? (some :proportional? images)
       :unmirrored? (some :unmirrored? images) :missing-size? (some :missing-size? images)
       :missing-positions? missing-positions?
       :images images :image-ids (into #{} (map :id) images) :editable? (some :editable? images)
       :positioned? (every? :centre images)})))

(defn- read-pages [source read-model]
  ;; Desktop copies URI-encoded XML. The web editor can copy the raw model.
  (let [element (root (if (encoded-model? source) (js/decodeURIComponent (str/trim source)) source))
        pages (case (.-nodeName element)
                "mxGraphModel" [element]
                "mxfile" (children element "diagram")
                (throw (ex-info "Expected a draw.io file or clipboard selection." {})))
        read-page! #(-> (js/Promise.resolve %)
                        (.then (if (= "mxfile" (.-nodeName element)) page-model identity))
                        (.then read-model))]
    (reduce (fn [previous page]
              (.then previous (fn [results] (.then (read-page! page) #(conj results %)))))
            (js/Promise.resolve []) pages)))

(defn- finish-import [results]
  (let [documents (keep :document results)
        skipped (reduce + (keep :skipped results))
        notice (str/join " · " (cond-> ["Recovered SVG cells"]
                                 (pos? skipped) (conj (str "Skipped " skipped " diagram item" (when (> skipped 1) "s")))
                                 (some :omitted? results) (conj "Omitted hidden or collapsed diagram items")
                                 (some :proportional? results) (conj "Kept editable chemistry proportional in stretched cells")
                                 (some :unmirrored? results) (conj "Kept the original handedness of mirrored chemistry")
                                 (some :missing-size? results) (conj "Kept the original size of cells with unusable dimensions")
                                 (some :missing-positions? results) (conj "Placed cells with unresolved positions in a row")))]
    (if (seq documents)
      (m/with-import-notice (arrange-in-row documents) notice)
      (throw (ex-info "This draw.io diagram has no readable visible SVG cells." {})))))

(defn read-drawing [source]
  (.then (read-pages source read-page) finish-import))

(defn- svg-href [node]
  (or (attribute node "href") (attribute node "xlink:href")))

(defn- rendered-parts [element]
  (let [symbols (into {} (for [symbol (array-seq (.getElementsByTagName element "symbol"))
                               :let [[image & others] (filter #(= 1 (.-nodeType %)) (array-seq (.-childNodes symbol)))]
                               :when (and (= "image" (some-> image .-localName)) (empty? others))]
                           [(str "#" (attribute symbol "id")) (svg-href image)]))]
    (letfn [(painted [node parent-id matrix]
              (when (= 1 (.-nodeType node))
                (let [id (or (attribute node "data-cell-id") parent-id)
                      tag (.-localName node)
                      matrix (geometry/multiply matrix (geometry/transform (attribute node "transform")))]
                  (cond
                    (#{"defs" "metadata" "style" "title" "desc" "view"} tag) nil
                    (#{"svg" "g" "a"} tag) (mapcat #(painted % id matrix) (array-seq (.-childNodes node)))
                    ;; Desktop places its non-SVG text compatibility banner outside the cell tree.
                    (and (= "switch" tag) (nil? id) (identical? element (.-parentNode node))) nil
                    :else [{:id id :node node :matrix matrix
                            :source (case tag "image" (svg-href node) "use" (symbols (svg-href node)) nil)}]))))]
      (vec (painted element nil geometry/identity-matrix)))))

(defn- rendered-frame [{:keys [node matrix]}]
  (let [[x y w h] (mapv #(coordinate node %) ["x" "y" "width" "height"])]
    (when (and (every? js/Number.isFinite [x y w h]) (pos? w) (pos? h))
      (let [origin (geometry/project matrix [x y])
            across (v/displacement origin (geometry/project matrix [(+ x w) y]))
            down (v/displacement origin (geometry/project matrix [x (+ y h)]))]
        {:centre (geometry/project matrix [(+ x (/ w 2)) (+ y (/ h 2))])
         :size (mapv v/len [across down])
         :axes (mapv #(v/normalize % 1) [across down])}))))

(defn- artwork-coordinates [images image-parts]
  (let [{origin :centre anchor :source-centre :as first-image} (first images)
        {display-centre :centre [display-width] :size} (rendered-frame (image-parts (:id first-image)))
        factor (when (pos? (or display-width 0)) (/ (first (:render-size first-image)) display-width))]
    (when (and factor (js/Number.isFinite factor) (pos? factor))
      (let [project #(v/translate anchor (v/scale (v/displacement display-centre %) factor))
            aligned? (fn [{:keys [id centre render-size angle]}]
                       (when-let [shown (rendered-frame (image-parts id))]
                         (and (every? #(< % 0.002)
                                      (map v/distance (:axes shown)
                                           (map #(v/rotate-degrees % (- angle)) [[1 0] [0 1]])))
                              (< (v/distance render-size (v/scale (:size shown) factor)) 0.1)
                              (< (v/distance (v/translate anchor (v/displacement origin centre))
                                             (project (:centre shown))) 0.1))))]
        (when (every? aligned? images) project)))))

(defn- static-switch [node]
  (if (= "switch" (:name node))
    (let [fallback (first (filter #(contains? #{"image" "text" "g"} (:name %)) (:children node)))]
      (cond-> node fallback (assoc :name "g" :children [fallback])))
    node))

(defn- artwork-tree [element parts imported-symbols]
  (let [keep-paint (set (map :node parts))]
    (letfn [(prune [node]
              (let [tag (.-localName node)]
                (cond
                  (keep-paint node) (walk/postwalk static-switch (xml/element-tree node))
                  (= "style" tag) (xml/element-tree node)
                  (= "defs" tag) (update (xml/element-tree node) :children
                                         #(filterv (fn [child] (not (imported-symbols (get-in child [:attrs "id"])))) %))
                  (#{"svg" "g" "a"} tag)
                  (when-let [children (seq (keep prune (array-seq (.-childNodes node))))]
                    (cond-> (assoc (xml/element-tree (.cloneNode node false)) :children (vec children))
                      (= "a" tag) (-> (assoc :name "g") (update :attrs dissoc "href" "xlink:href" "target"))))
                  :else nil)))]
      (update (prune element) :attrs
              (fn [attrs]
                (-> (dissoc attrs "content")
                    (update "style"
                            (fn [inline]
                              (when inline
                                (->> (str/split inline #";")
                                     (remove #(re-matches #"(?i)\s*(?:color-scheme\s*:.*|background(?:-color)?\s*:\s*transparent)\s*" %))
                                     (str/join ";")
                                     str/trim not-empty))))))))))

(defn- clipped-viewport [tree x y [left top right bottom]]
  {:name "svg"
   :attrs (assoc (select-keys (:attrs tree) ["xmlns" "xmlns:xlink"])
            "viewBox" (str/join " " [left top (- right left) (- bottom top)])
            "width" (- right left) "height" (- bottom top))
   ;; Preserve the original viewport in which percentage geometry resolves.
   :children [(update tree :attrs assoc "x" x "y" y)]})

(defn- import-artwork [document element parts symbols project band]
  (if (seq parts)
    (let [tree (artwork-tree element parts symbols)
          [x y w h] (mapv js/Number (str/split (str/trim (get-in tree [:attrs "viewBox"] "")) #"[,\s]+"))
          id (m/next-id document)]
      (when-not (and (every? js/Number.isFinite [x y w h]) (pos? w) (pos? h))
        (throw (ex-info "The exported diagram has no usable SVG viewport." {})))
      (let [tree (update tree :attrs assoc "width" w "height" h)
            [object omitted?] (try (artwork/from-source (xml/write-tree tree))
                                   (catch :default error
                                     (if (= :empty-svg (:feature (ex-data error))) [nil true] (throw error))))
            ;; A cropped viewport keeps a connector's frame close to its ink.
            [left top right bottom] (some-> (artwork/painted-outline object) :box)
            box (when (and left (< left right) (< top bottom))
                  (mapv (fn [value origin padding] (+ origin (/ (+ value padding) 0.75)))
                        [left top right bottom] [x y x y] [-0.5 -0.5 0.5 0.5]))
            [left top right bottom] (or box [x y (+ x w) (+ y h)])
            cropped (if box (first (artwork/from-source (xml/write-tree (clipped-viewport tree x y box))))
                        object)
            place #(project (v/translate [left top] (v/scale % (/ 1 0.75))))
            object (when cropped (assoc (m/transform-object cropped place)
                                        (if band :paint-band :layer) (or band -1)))]
        (cond-> document
          object (assoc-in [:objects id] object)
          omitted? (update :warnings (fnil conj []) {:kind :svg-import :items (if object #{[:objects id]} #{})
                                                     :message "Some draw.io artwork could not be imported."}))))
    document))

(defn- place-cell-bands [document first-band]
  (let [bands (m/paint-bands document)
        layers (m/artwork-layers document)
        positions (into {} (map (juxt identity #(subvec (m/paint-position layers bands %) 0 2)))
                        (remove #(= :bonds (first %)) (m/all-items document)))
        ordered (sort (set (vals positions)))
        numbers (zipmap ordered (iterate inc first-band))]
    [(reduce-kv (fn [result item position] (assoc-in result (conj item :paint-band) (numbers position)))
                document positions)
     (+ first-band (count ordered))]))

(defn- recover-with-artwork [{:keys [images] :as result} element parts image-parts]
  (when-let [project (artwork-coordinates images image-parts)]
    (let [recovered (into {} (map (fn [[id {:keys [node]}]] [node id])) image-parts)
          symbols (into #{} (keep (fn [node]
                                    (when (= "use" (.-localName node))
                                      (some-> (svg-href node) (subs 1))))) (keys recovered))
          image-id (comp recovered :node)
          cell-documents (into {} (map (juxt :id :document)) images)
          {:keys [cells artwork]}
          (reduce (fn [{:keys [band] :as order} run]
                    (if-let [id (image-id (first run))]
                      (let [[cell next-band] (place-cell-bands (cell-documents id) band)]
                        (-> order (assoc :band next-band) (assoc-in [:cells id] cell)))
                      (-> order (update :artwork conj [run (when (pos? band) band)]) (update :band inc))))
                  {:band 0 :cells {} :artwork []} (partition-by image-id parts))
          original (place-on-page (map #(assoc % :document (cells (:id %))) images))
          document (reduce (fn [canvas [run band]] (import-artwork canvas element run symbols project band))
                           original artwork)
          result (assoc result :document document)
          imported (finish-import [result])]
      (m/with-import-notice imported
        (str (m/import-notice imported)
             (when (> (count (:objects document)) (count (:objects original))) " · Preserved draw.io artwork"))))))

(defn- recover-exported-page [diagram element]
  (let [parts (rendered-parts element)
        images (filter (fn [{:keys [id source]}] (and id source (svg/data-url? source))) parts)
        image-parts (into {} (map (juxt :id identity)) images)
        visible (update-vals image-parts :source)]
    (when (and (seq visible) (= (count visible) (count images)))
      (let [ids (set (keys visible))]
        (-> (read-pages diagram (fn [model] (read-page model visible)))
            (.then (fn [results]
                     ;; Embedded diagrams can contain hidden layers or other pages.
                     (let [matches (filter #(= ids (:image-ids %)) results)
                           {:keys [editable? positioned? skipped proportional? unmirrored?] :as result} (first matches)]
                       (when (and editable? positioned? (nil? (next matches)))
                         (if (= (count parts) (count ids))
                           (when (zero? skipped) (finish-import matches))
                           (when-not (or proportional? unmirrored?)
                             (recover-with-artwork result element parts image-parts))))))))))))

(defn read-exported-svg
  "Recover identifiable drawing cells and surrounding artwork from an exported SVG page."
  [source]
  (when (and (str/includes? source "data-cell-id") (re-find #"\scontent\s*=" source))
    (let [element (root source)
          diagram (attribute element "content")]
      (when (and (= "svg" (.-localName element)) diagram (source? diagram))
        (-> (js/Promise.resolve nil)
            (.then #(recover-exported-page diagram element))
            (.catch (constantly nil))
            (.then #(or % (m/with-import-notice (svg/read source)
                            "Open the .drawio file to recover editable cells from this SVG"))))))))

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
