(ns molsketch-cljs.formats.drawio
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.embedded-artwork :as embedded]
            [molsketch-cljs.formats.emf-svg :as geometry]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-artwork :as raster]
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
  (when-let [[_ source mime encoding payload]
             (re-find #"(?i)(?:^|;)image=(data:(image/(?:svg\+xml|png|jpeg|gif|webp))(;base64)?,([^;]+))"
                      (or style ""))]
    ;; draw.io usually omits the MIME parameter for Base64 cell images.
    (if (and (nil? encoding) (re-matches #"[A-Za-z0-9+/=\s]+" payload))
      (str "data:" (str/lower-case mime) ";base64," (str/replace payload #"\s+" ""))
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
               :connected? (or (attribute cell "source") (attribute cell "target"))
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

(defn- parent-offset [cells {:keys [id parent]}]
  (loop [offset [0 0] parent parent seen #{id}]
    (if (nil? parent)
      offset
      (when-let [{next-parent :parent geometry :geometry edge? :edge?} (get cells parent)]
        (let [origin [(coordinate geometry "x") (coordinate geometry "y")]]
          (when (and (not (seen parent)) (not edge?) (not= "1" (attribute geometry "relative"))
                     (every? js/Number.isFinite origin))
            (recur (v/translate offset origin) next-parent (conj seen parent))))))))

(defn- cell-frame [cells {:keys [geometry] :as cell}]
  (let [width (coordinate geometry "width") height (coordinate geometry "height")
        x (coordinate geometry "x") y (coordinate geometry "y")]
    (when (and (every? js/Number.isFinite [x y width height]) (pos? width) (pos? height)
               (not= "1" (attribute geometry "relative")))
      (when-let [offset (parent-offset cells cell)]
        {:centre (v/scale (v/translate offset [(+ x (/ width 2)) (+ y (/ height 2))]) 0.75)
         :size (v/scale [width height] 0.75)}))))

(defn- read-image [cell rendered-source]
  (when-let [source (image-source (:style cell))]
    (try
      (when (or (nil? rendered-source) (= source rendered-source)
                (and (svg/data-url? source) (svg/data-url? rendered-source)
                     (= (svg/data-url-source source) (svg/data-url-source rendered-source))))
        (let [{:keys [document] :as image}
              (if (svg/data-url? source)
                (svg/read-image-url source)
                (when-let [object (raster/from-data-url source)]
                  {:document (assoc-in m/blank [:objects 1] object) :raster? true
                   :centre (:center object) :size (embedded/dimensions object)}))]
          (when (seq (m/all-items document)) image)))
      (catch :default _ nil))))

(defn- style-fields [style]
  (into {} (keep (fn [field]
                   (let [[key value] (str/split field #"=" 2)]
                     (when value [key value]))))
        (str/split (or style "") #";")))

(defn- style-number [fields key fallback]
  (let [n (js/Number (fields key fallback))]
    (if (js/Number.isFinite n) n fallback)))

(defn- ink-colour [fields key fallback]
  (let [value (fields key)]
    (if (and value (re-matches #"(?:#[\da-fA-F]{3,8}|none)" value)) value fallback)))

(defn- opacity [fields key]
  (/ (min 100 (max 0 (style-number fields key 100))) 100))

(defn- visible-label? [fields label]
  (and (not (str/blank? label)) (not= "1" (fields "noLabel")) (pos? (opacity fields "textOpacity"))))

(defn- stroke [fields]
  (let [width (max 0 (style-number fields "strokeWidth" 1))
        dash (str/split (str/trim (fields "dashPattern" "3 3")) #"\s+")]
    (cond-> {:stroke (ink-colour fields "strokeColor" "#000000") :stroke-width width
             :stroke-opacity (opacity fields "strokeOpacity") :stroke-miterlimit 10}
      (and (= "1" (fields "dashed")) (every? #(re-matches #"\d+(?:\.\d+)?" %) dash))
      (assoc :stroke-dasharray (str/join " " (map #(* (js/Number %) (if (= "1" (fields "fixDash")) 1 width)) dash))))))

(defn- vector-cell [centre [left top right bottom] paint]
  (let [w (- right left) h (- bottom top)
        svg (xml/hiccup [:svg {:xmlns "http://www.w3.org/2000/svg" :width w :height h
                               :viewBox (str/join " " [left top w h])} paint])
        [item omitted?] (artwork/from-source svg)]
    {:document (assoc-in m/blank [:objects 1] item) :source-centre (:center item)
     :centre centre :native? true :partial? omitted?}))

(defn- simple-label [fields text [w h]]
  (when (and text (not (str/blank? text)) (not= "0" (fields "horizontal"))
             (not-any? fields ["labelPosition" "verticalLabelPosition" "labelBackgroundColor" "labelBorderColor" "textRotation"])
             (not (re-find #"[\r\n]|<[^>]+>|&[\w#]+;" text)))
    (let [size (style-number fields "fontSize" 12)
          flags (style-number fields "fontStyle" 0)
          inset #(let [spacing (style-number fields "spacing" 2)] (+ spacing (style-number fields % 0)))
          left (inset "spacingLeft") right (inset "spacingRight") top (inset "spacingTop") bottom (inset "spacingBottom")
          alignment (fields "align" "center")
          attrs {:font-size size :font-family (fields "fontFamily" "Helvetica")
                 :font-weight (when (bit-test flags 0) "bold") :font-style (when (bit-test flags 1) "italic")
                 :text-decoration (when (bit-test flags 2) "underline")}
          {width :width [asc desc] :cell} (geometry/measure-text attrs text)
          y (case (fields "verticalAlign" "middle")
              "top" (- (+ 5 top) asc)
              "bottom" (- h bottom desc 5)
              (/ (- (+ h top) bottom asc desc) 2))]
      (when (and (pos? size) (not (bit-test flags 3)) (<= width (- w left right)) (<= 0 (+ y asc) (+ y desc) h))
        [:text (merge attrs {:y y :fill (ink-colour fields "fontColor" "#000000")
                             :opacity (opacity fields "textOpacity")
                             :x (case alignment "left" left "right" (- w right) (/ (- (+ w left) right) 2))
                             :text-anchor (case alignment "left" "start" "right" "end" "middle")}) text]))))

(defn- native-vertex [cells {:keys [style label] :as cell} fields]
  (let [named (remove #(or (str/blank? %) (str/includes? % "=")) (str/split (or style "") #";"))
        shape (fields "shape" (or (last named) "rectangle"))
        show-label? (visible-label? fields label)]
    (when (and (#{"rectangle" "ellipse" "text"} shape)
               (every? #{"rectangle" "ellipse" "text"} named)
               (not-any? #(= "1" (fields %)) ["shadow" "sketch" "glass" "multiple"])
               (not-any? fields ["direction" "image"])
               (contains? #{nil "none"} (fields "gradientColor")))
      (when-let [{:keys [centre size]} (cell-frame cells cell)]
        (let [[w h :as size] (v/scale size (/ 1 0.75))
              [rx ry] (v/scale size 0.5)
              stroke (stroke fields)
              fill {:fill (ink-colour fields "fillColor" (if (= "text" shape) "none" "#ffffff"))
                    :fill-opacity (opacity fields "fillOpacity")}
              style (merge stroke fill (when (= "text" shape) {:stroke (ink-colour fields "strokeColor" "none")}))
              rounded (when (= "1" (fields "rounded"))
                        (max 0 (min rx ry (if (= "1" (fields "absoluteArcSize"))
                                             (/ (style-number fields "arcSize" 20) 2)
                                             (* (min w h) (/ (style-number fields "arcSize" 15) 100))))))
              outline (if (= "ellipse" shape)
                        [:ellipse (assoc style :cx rx :cy ry :rx rx :ry ry)]
                        (when (or (not= "none" (:fill style)) (not= "none" (:stroke style)))
                          [:rect (assoc style :x 0 :y 0 :width w :height h :rx rounded)]))
              caption (when show-label? (simple-label fields label size))
              pad (max 1 (/ (:stroke-width style) 2))
              angle (style-number fields "rotation" 0)]
          (when (or outline caption)
            (let [item (vector-cell centre [(- pad) (- pad) (+ w pad) (+ h pad)]
                                    [:g {:opacity (opacity fields "opacity")} outline caption])
                  pivot (:source-centre item)
                  turn #(v/transform-with-origin (fn [p] (v/rotate-degrees p (- angle))) % pivot)]
              (cond-> item
                (and show-label? (nil? caption)) (assoc :partial? true)
                (not (zero? angle)) (update-in [:document :objects 1] m/transform-object turn)))))))))

(defn- edge-marker [fields end tip neighbour style]
  (let [key (if (= end :start) "start" "end")
        kind (fields (str key "Arrow") (if (= end :start) "none" "classic"))
        width (:stroke-width style)
        size (max 0 (style-number fields (str key "Size") 6))]
    (when-not (= "none" kind)
      (let [[ux uy :as unit] (v/normalize (v/displacement neighbour tip) 1)
            slim? (str/ends-with? kind "Thin")
            classic? (str/starts-with? kind "classic")
            reach (+ size width)
            apex (v/translate tip (v/scale unit (* -1.118 width)))
            base (v/translate apex (v/scale unit (- reach)))
            shaft (v/translate apex (v/scale unit (* (if classic? -0.75 -1) reach)))
            offset (v/scale [(- uy) ux] (/ reach (if slim? 3 2)))
            points (cond-> [apex (v/translate base offset)] classic? (conj shaft)
                           true (conj (v/displacement offset base)))]
        {:shaft shaft :points points
         :paint [:polygon (assoc (dissoc style :stroke-dasharray) :points (drawing/points points)
                                 :fill (if (= "0" (fields (str key "Fill"))) "none" (:stroke style))
                                 :fill-opacity (:stroke-opacity style))]}))))

(defn- connector-path [[start & tail] curved?]
  (str "M " (drawing/points [start]) " "
       (if (and curved? (next tail))
         (let [controls (butlast tail)
               joins (map (fn [[a b]] (v/scale (v/translate a b) 0.5)) (partition 2 1 controls))]
           (str/join " " (map (fn [control end] (str "Q " (drawing/points [control end])))
                              controls (concat joins [(last tail)]))))
         (str "L " (drawing/points tail)))))

(defn- native-connector [cells {:keys [connected? geometry label] :as cell} fields]
  (when (and (not connected?) (or (contains? #{nil "none"} (fields "edgeStyle")) (= "1" (fields "noEdgeStyle")))
             (contains? #{nil "connector"} (fields "shape"))
             (not-any? #(= "1" (fields %)) ["rounded" "shadow" "sketch"])
             (every? #(contains? #{nil "none" "classic" "classicThin" "block" "blockThin"} (fields %))
                     ["startArrow" "endArrow"]))
    (let [point #(mapv (partial coordinate %) ["x" "y"])
          ends (into {} (map (juxt #(attribute % "as") point)) (children geometry "mxPoint"))
          bends (first (filter #(= "points" (attribute % "as")) (children geometry "Array")))
          points (mapv first (partition-by identity (concat [(ends "sourcePoint")] (map point (children bends "mxPoint"))
                                                           [(ends "targetPoint")])))
          offset (parent-offset cells cell)
          style (stroke fields)]
      (when (and offset (ends "sourcePoint") (ends "targetPoint") (next points) (every? js/Number.isFinite (mapcat identity points))
                 (pos? (:stroke-width style)) (not= "none" (:stroke style)))
        (let [last-index (dec (count points))
              start (edge-marker fields :start (first points) (second points) style)
              end (edge-marker fields :end (peek points) (points (dec last-index)) style)
              route (cond-> points start (assoc 0 (:shaft start)) end (assoc last-index (:shaft end)))
              box (v/points-box (concat route (:points start) (:points end)))
              pad (+ 1 (* 5 (:stroke-width style)))
              [l t r b] (mapv + box [(- pad) (- pad) pad pad])
              art (vector-cell (v/scale (v/translate offset [(/ (+ l r) 2) (/ (+ t b) 2)]) 0.75) [l t r b]
                               [:g {:opacity (opacity fields "opacity")}
                                [:path (assoc style :fill "none" :d (connector-path route (= "1" (fields "curved"))))]
                                (:paint start) (:paint end)])]
          (cond-> art label (assoc :partial? true)))))))

(defn- read-native-cell [cells {:keys [edge? style] :as cell}]
  (let [fields (style-fields style)]
    (if edge? (native-connector cells cell fields) (native-vertex cells cell fields))))

(defn- transparent-image-label [cells cell fields]
  ;; draw.io paints an image's label separately from its image opacity.
  (native-vertex cells (dissoc cell :style)
                 (assoc (dissoc fields "image") "shape" "text" "opacity" "100"
                        "fillColor" "none" "strokeColor" "none")))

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

(defn- orient-image [{:keys [centre size document editable? raster?]} frame style]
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
                               (update :rotation #(v/signed-angle (+ (or % 0) angle))))))))
        alpha (opacity fields "opacity")
        placed (if (< 0 alpha 1)
                 (let [id (m/next-id placed)]
                   (-> placed
                       (assoc-in [:groups id] (m/group-members placed (m/all-items placed)))
                       (assoc-in [:group-opacity id] alpha)))
                 placed)]
    {:document placed :source-centre centre :centre (:centre frame) :editable? editable? :raster? raster? :angle angle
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

(declare place-cell-bands)

(defn- place-diagram-cells [items]
  (let [first-image (first (remove :native? items))
        [_ _ banded] (reduce (fn [[next-band rear? entries] {:keys [document native?] :as item}]
                               (let [[document following] (place-cell-bands document next-band)
                                     document (cond-> document
                                                (and rear? native?) (assoc-in [:objects 1 :layer] -1))]
                                 [following (and rear? native?) (conj entries (assoc item :document document))]))
                             [0 (boolean first-image) []] items)
        ;; Use the same drawing origin as an image-only import, even with a backdrop.
        [rear anchored] (split-with :native? banded)]
    (place-on-page (if first-image (concat anchored rear) banded))))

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
          {:keys [items skipped transparent?]}
          (reduce (fn [page {:keys [id vertex? style label] :as cell}]
                    (let [fields (when (and vertex? (not visible) (str/includes? (or style "") "opacity="))
                                   (style-fields style))
                          transparent? (and fields (zero? (opacity fields "opacity")) (image-source style))
                          image (when (and vertex? (not transparent?)) (read-image cell (get visible id)))]
                      (cond
                        transparent?
                        (let [label? (visible-label? fields label)
                              art (when label? (transparent-image-label cells cell fields))]
                          (cond-> (assoc page :transparent? true)
                            art (update :items conj art)
                            (and label? (nil? art)) (update :skipped inc)))
                        image
                        (cond-> (update page :items conj (assoc (orient-image image (cell-frame cells cell) style) :id id))
                          label (update :skipped inc))
                        (diagram-item? cell)
                        (if-let [art (when-not visible (read-native-cell cells cell))]
                          (cond-> (update page :items conj art) (:partial? art) (update :skipped inc))
                          (update page :skipped inc))
                        :else page)))
                  {:items [] :skipped 0} shown)
          images (remove :native? items)
          artwork? (boolean (some :native? items))
          missing-positions? (and (next items) (some (comp nil? :centre) items))]
      {:document (cond
                   (empty? items) nil
                   missing-positions? (arrange-in-row (map :document items))
                   (or artwork? (some :raster? images)) (place-diagram-cells items)
                   :else (place-on-page images))
       :skipped skipped :omitted? (some diagram-item? hidden) :artwork? artwork? :transparent? transparent?
       :proportional? (some :proportional? images)
       :unmirrored? (some :unmirrored? images) :missing-size? (some :missing-size? images)
       :missing-positions? missing-positions?
       :images images :image-ids (into #{} (map :id) images) :editable? (some :editable? images)
       :positioned? (every? :centre images)})))

(defn- read-pages [source read-model]
  ;; Desktop copies URI-encoded XML. The web editor can copy the raw model.
  (let [element (root (if (encoded-model? source) (js/decodeURIComponent (str/trim source)) source))
        file? (= "mxfile" (.-nodeName element))
        pages (case (.-nodeName element)
                "mxGraphModel" [element]
                "mxfile" (children element "diagram")
                (throw (ex-info "Expected a draw.io file or clipboard selection." {})))
        read-page! #(-> (js/Promise.resolve %)
                        (.then (if file? page-model identity))
                        (.then (fn [model] (read-model model (when file? %)))))]
    (reduce (fn [previous page]
              (.then previous (fn [results] (.then (read-page! page) #(conj results %)))))
            (js/Promise.resolve []) pages)))

(defn- finish-import [results]
  (let [documents (keep :document results)
        images (mapcat :images results)
        skipped (reduce + (keep :skipped results))
        notice (str/join " · " (cond-> []
                                 (some (complement :raster?) images) (conj "Recovered SVG cells")
                                 (or (some :raster? images) (some :rendered-raster? results)) (conj "Recovered raster cells")
                                 (some :artwork? results) (conj "Preserved draw.io artwork")
                                 (pos? skipped) (conj (str "Skipped " skipped " diagram item" (when (> skipped 1) "s")))
                                 (some :omitted? results) (conj "Omitted hidden or collapsed diagram items")
                                 (some :transparent? results) (conj "Omitted fully transparent images")
                                 (some :proportional? results) (conj "Kept editable chemistry proportional in stretched cells")
                                 (some :unmirrored? results) (conj "Kept the original handedness of mirrored chemistry")
                                 (some :missing-size? results) (conj "Kept the original size of cells with unusable dimensions")
                                 (some :missing-positions? results) (conj "Placed cells with unresolved positions in a row")
                                 (some :unrecovered-page? results) (conj "Open the .drawio file to recover unsupported SVG pages")))]
    (if (seq documents)
      (m/with-import-notice (arrange-in-row documents) notice)
      (throw (ex-info "This draw.io diagram has no readable visible artwork." {})))))

(defn read-drawing [source]
  (.then (read-pages source (fn [model _] (read-page model))) finish-import))

(defn- svg-href [node]
  (or (attribute node "href") (attribute node "xlink:href")))

(defn- transparent-svg-node? [node]
  (when-let [value (attribute node "opacity")]
    (<= (js/Number (str/replace (str/trim value) #"%$" "")) 0)))

(defn- rendered-parts [element]
  (let [symbols (into {} (for [symbol (array-seq (.getElementsByTagName element "symbol"))
                               :let [[image & others] (filter #(= 1 (.-nodeType %)) (array-seq (.-childNodes symbol)))]
                               :when (and (= "image" (some-> image .-localName)) (empty? others))]
                           [(str "#" (attribute symbol "id")) {:symbol symbol :image image}]))]
    (letfn [(painted [node parent-id matrix]
              (when (and (= 1 (.-nodeType node)) (not (transparent-svg-node? node)))
                (let [id (or (attribute node "data-cell-id") parent-id)
                      tag (.-localName node)
                      matrix (geometry/multiply matrix (geometry/transform (attribute node "transform")))]
                  (cond
                    (#{"defs" "metadata" "style" "title" "desc" "view"} tag) nil
                    (#{"svg" "g" "a"} tag) (mapcat #(painted % id matrix) (array-seq (.-childNodes node)))
                    ;; Desktop places its non-SVG text compatibility banner outside the cell tree.
                    (and (= "switch" tag) (nil? id) (identical? element (.-parentNode node))) nil
                    :else (let [{:keys [image symbol] :as reference} (when (= "use" tag) (symbols (svg-href node)))]
                            (when-not (or (transparent-svg-node? symbol) (transparent-svg-node? image))
                              [(merge reference {:id id :node node :matrix matrix
                                                 :source (svg-href (if (= "image" tag) node image))})]))))))]
      (vec (painted element nil geometry/identity-matrix)))))

(defn- image-rect [node]
  (let [[x y w h] (mapv #(coordinate node %) ["x" "y" "width" "height"])]
    (when (and (every? js/Number.isFinite [x y w h]) (pos? w) (pos? h)) [x y w h])))

(defn- rendered-frame [{:keys [node matrix]}]
  (when-let [[x y w h] (image-rect node)]
    (let [origin (geometry/project matrix [x y])
          across (v/displacement origin (geometry/project matrix [(+ x w) y]))
          down (v/displacement origin (geometry/project matrix [x (+ y h)]))]
      {:centre (geometry/project matrix [(+ x (/ w 2)) (+ y (/ h 2))])
       :size (mapv v/len [across down])
       :axes (mapv #(v/normalize % 1) [across down])})))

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

(defn- default-export-style? [declaration]
  (boolean (re-matches #"(?i)\s*(?:color-scheme\s*:.*|background(?:-color)?\s*:\s*transparent)\s*" declaration)))

(defn- view-box [source]
  (let [[_ _ w h :as values] (mapv js/Number (str/split (str/trim (or source "")) #"[,\s]+"))]
    (when (and (= 4 (count values)) (every? js/Number.isFinite values) (pos? w) (pos? h)) values)))

(defn- only-attributes? [node names]
  (every? #(names (.-name %)) (array-seq (.-attributes node))))

(defn- raster-viewport [element]
  (when (and (only-attributes? element #{"width" "height" "viewBox" "xmlns" "xmlns:xlink" "version" "content" "style"})
             (zero? (.-length (.getElementsByTagName element "style")))
             (every? default-export-style? (remove str/blank? (str/split (or (attribute element "style") "") #";"))))
    (view-box (attribute element "viewBox"))))

(def ^:private image-attributes
  #{"x" "y" "width" "height" "href" "xlink:href" "preserveAspectRatio" "transform" "data-cell-id"})

(defn- plain-image-part? [element node]
  (and (only-attributes? node image-attributes)
       ;; Keep effects on the image or its ancestors in the SVG artwork.
       (loop [parent (.-parentNode node)]
         (or (identical? parent element)
             (and (= "g" (.-localName parent)) (only-attributes? parent #{"data-cell-id" "transform"})
                  (recur (.-parentNode parent)))))))

(defn- slices-image? [aspect] (some-> aspect str/trim (str/ends-with? "slice")))

(defn- raster-image-placement [{:keys [node matrix symbol image]}]
  (if symbol
    ;; Desktop uses a symbol containing one image when several cells share the same payload.
    (when-let [[x y w h] (image-rect node)]
      (let [box (view-box (attribute symbol "viewBox"))
            aspect (attribute symbol "preserveAspectRatio")]
        (when (and box (= box (image-rect image)) (not (slices-image? aspect))
                   (only-attributes? symbol #{"id" "viewBox" "preserveAspectRatio"})
                   (only-attributes? image (disj image-attributes "transform")))
          [image (-> matrix
                     (geometry/multiply (geometry/translation x y))
                     (geometry/multiply (geometry/viewport-map [w h] box aspect)))])))
    [node matrix]))

(defn- rendered-raster [element [l t w h] project {:keys [id node source] :as part}]
  (when (and id source (raster/data-url? source) (plain-image-part? element node))
    (try
      (when-let [[image-node [a b c d :as matrix]] (raster-image-placement part)]
        (when-let [[x y width height] (image-rect image-node)]
          (let [aspect (attribute image-node "preserveAspectRatio")]
            (when (and (> (abs (- (* a d) (* b c))) 1e-12) (not (slices-image? aspect)))
              (let [{:keys [artwork] :as image} (raster/from-data-url source)
                    [pw ph] (:pixels artwork)
                    fit (-> matrix
                            (geometry/multiply (geometry/translation x y))
                            (geometry/multiply (geometry/viewport-map [width height] [0 0 pw ph] aspect)))
                    [left top right bottom] (v/points-box (map #(geometry/project fit %) (v/box-corners [0 0 pw ph])))
                    tolerance 1e-6]
                (when (and (<= (- l tolerance) left right (+ l w tolerance))
                           (<= (- t tolerance) top bottom (+ t h tolerance)))
                  (m/transform-object image #(project (geometry/project fit (v/scale % (/ 1 0.75)))))))))))
      (catch :default _ nil))))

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
                                     (remove default-export-style?)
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
          [x y w h :as viewport] (view-box (get-in tree [:attrs "viewBox"]))
          id (m/next-id document)]
      (when-not viewport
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
          rasters (when-let [viewport (raster-viewport element)]
                    (into {} (keep (fn [{:keys [node] :as part}]
                                      (when-let [image (rendered-raster element viewport project part)] [node image]))) parts))
          symbols (into #{} (keep (fn [node]
                                    (when (= "use" (.-localName node))
                                      (some-> (svg-href node) (subs 1))))) (keys recovered))
          break-at (fn [{:keys [node]}] (when (or (recovered node) (contains? rasters node)) node))
          cell-documents (into {} (map (juxt :id :document)) images)
          {:keys [cells artwork]}
          (reduce (fn [{:keys [band] :as order} run]
                    (if-let [id (recovered (:node (first run)))]
                      (let [[cell next-band] (place-cell-bands (cell-documents id) band)]
                        (-> order (assoc :band next-band) (assoc-in [:cells id] cell)))
                      (-> order (update :artwork conj [run (when (pos? band) band)]) (update :band inc))))
                  {:band 0 :cells {} :artwork []} (partition-by break-at parts))
          original (place-on-page (map #(assoc % :document (cells (:id %))) images))
          document (reduce (fn [canvas [run band]]
                             (if-let [image (get rasters (:node (first run)))]
                               (assoc-in canvas [:objects (m/next-id canvas)]
                                         (assoc image (if band :paint-band :layer) (or band -1)))
                               (import-artwork canvas element run symbols project band)))
                           original artwork)
          artwork? (> (count (:objects document)) (+ (count (:objects original)) (count rasters)))]
      (assoc result :document document :artwork? artwork? :rendered-raster? (boolean (seq rasters))))))

(defn- page-ink [element]
  (let [parts (rendered-parts element)
        images (filter (fn [{:keys [id source]}] (and id source (svg/data-url? source))) parts)
        image-parts (into {} (map (juxt :id identity)) images)
        visible (update-vals image-parts :source)]
    (when (and (seq visible) (= (count visible) (count images)))
      {:parts parts :image-parts image-parts :visible visible :ids (set (keys visible))})))

(defn- recover-painted-page [element {:keys [parts image-parts ids]} result]
  (let [{:keys [editable? positioned? skipped proportional? unmirrored? image-ids]} result]
    (when (and editable? positioned? (= ids image-ids))
      (if (= (count parts) (count ids))
        (when (zero? skipped) result)
        (when-not (or proportional? unmirrored?)
          (recover-with-artwork result element parts image-parts))))))

(defn- recover-exported-page [diagram element]
  (when-let [{:keys [visible ids] :as ink} (page-ink element)]
    (-> (read-pages diagram (fn [model _] (read-page model visible)))
        (.then (fn [results]
                 ;; Embedded diagrams can contain hidden layers or other pages.
                 (let [[result & others] (filter #(= ids (:image-ids %)) results)]
                   (when (empty? others)
                     (when-let [page (recover-painted-page element ink result)]
                       (finish-import [page])))))))))

(defn- exported-page-frames [element]
  ;; draw.io's all-pages SVG places the view named by the diagram ID
  ;; immediately before each nested SVG. Cell IDs only belong to that page.
  (let [elements (filter #(= 1 (.-nodeType %)) (array-seq (.-childNodes element)))
        frames (for [[view page] (partition 2 1 elements)
                     :when (and (= "view" (.-localName view)) (= "svg" (.-localName page)))
                     :let [id (attribute view "id")]
                     :when id]
                 [id page])
        by-id (into {} frames)]
    (when (and (< 1 (count by-id))
               (= (count (filter #(= "svg" (.-localName %)) elements)) (count frames) (count by-id)))
      by-id)))

(defn- standalone-page [element frame]
  (let [page (.cloneNode frame true)]
    (doseq [namespace ["xmlns" "xmlns:xlink"] :let [value (attribute element namespace)] :when value]
      (.setAttribute page namespace value))
    (.removeAttribute page "x")
    (.removeAttribute page "y")
    page))

(defn- page-as-artwork [page]
  (try
    (let [parts (rendered-parts page)]
      (when (seq parts)
        {:document (svg/read (xml/write-tree (artwork-tree page parts #{}))) :artwork? true}))
    (catch :default _ {:unrecovered-page? true})))

(defn- recover-exported-pages [diagram element frames]
  (-> (read-pages diagram
                  (fn [model page]
                    (let [id (attribute page "id")]
                      (when-let [frame (frames id)]
                        (let [element (standalone-page element frame)
                              result (or (when-let [{:keys [visible] :as ink} (page-ink element)]
                                           (recover-painted-page element ink (read-page model visible)))
                                         (page-as-artwork element))]
                          (assoc result :page-id id))))))
      (.then (fn [results]
               (let [pages (keep identity results)]
                 (when (and (= (count frames) (count pages))
                            (= (set (keys frames)) (into #{} (map :page-id) pages))
                            (some :document pages))
                   (finish-import pages)))))))

(defn read-exported-svg
  "Recover identifiable drawing cells and surrounding artwork from an exported SVG page."
  [source]
  (when (and (str/includes? source "data-cell-id") (re-find #"\scontent\s*=" source))
    (let [element (root source)
          diagram (attribute element "content")]
      (when (and (= "svg" (.-localName element)) diagram (source? diagram))
        (-> (js/Promise.resolve nil)
            (.then #(if-let [frames (exported-page-frames element)]
                      (recover-exported-pages diagram element frames)
                      (recover-exported-page diagram element)))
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
