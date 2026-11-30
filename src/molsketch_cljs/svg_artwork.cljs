(ns molsketch-cljs.svg-artwork
  "Static SVG artwork with local references, kept separate from chemical data."
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.emf-clip :as clipping]
            [molsketch-cljs.formats.emf-svg :as svg-geometry]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.embedded-artwork :as artwork]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.svg-styles :as styles]
            [molsketch-cljs.util :as v]))

(def svg-uri "http://www.w3.org/2000/svg")

(def ^:private filter-primitives
  #{"feDropShadow" "feGaussianBlur" "feOffset" "feFlood" "feComposite" "feMerge" "feMergeNode"
    "feColorMatrix" "feComponentTransfer"})

(def ^:private transfer-channels #{"feFuncR" "feFuncG" "feFuncB" "feFuncA"})
(def ^:private transfer-types #{"identity" "table" "discrete" "linear" "gamma"})
(def ^:private matrix-types #{"matrix" "saturate" "hueRotate" "luminanceToAlpha"})
(def ^:private transfer-coefficients #{"slope" "intercept" "amplitude" "exponent" "offset"})

(def ^:private elements
  (into #{"svg" "g" "defs" "symbol" "use" "path" "rect" "circle" "ellipse" "line" "polygon" "polyline"
          "text" "tspan" "clipPath" "mask" "linearGradient" "radialGradient" "stop" "pattern" "marker" "image" "filter"}
        (into filter-primitives transfer-channels)))

(def ^:private drawing-elements
  #{"use" "path" "rect" "circle" "ellipse" "line" "polygon" "polyline" "text" "image"})

(def ^:private numeric-attributes
  #{"x" "y" "x1" "x2" "y1" "y2" "cx" "cy" "r" "rx" "ry" "fx" "fy" "fr" "width" "height"
    "dx" "dy" "rotate" "viewBox" "pathLength" "stroke-width" "stroke-miterlimit" "stroke-dasharray" "stroke-dashoffset"
    "opacity" "fill-opacity" "stroke-opacity" "stop-opacity" "flood-opacity" "offset" "font-size" "letter-spacing"
    "word-spacing" "textLength" "refX" "refY" "markerWidth" "markerHeight"})

(def ^:private presentation-attributes
  (into #{"fill" "stroke" "color" "stop-color" "flood-color" "color-interpolation" "color-interpolation-filters"
          "stroke-linecap" "stroke-linejoin" "fill-rule" "clip-rule"
          "clip-path" "mask" "mask-type" "filter" "marker-start" "marker-mid" "marker-end" "display" "visibility" "vector-effect"
          "shape-rendering" "text-rendering" "paint-order" "font-family" "font-weight" "font-style" "font-stretch" "font-variant" "font-kerning"
          "text-anchor" "text-decoration" "dominant-baseline" "alignment-baseline" "baseline-shift"
          "overflow" "transform" "transform-origin" "transform-box" "white-space"}
        (remove #{"viewBox" "pathLength" "refX" "refY" "markerWidth" "markerHeight"}) numeric-attributes))

(def ^:private reference-attributes #{"fill" "stroke" "clip-path" "mask" "filter" "marker-start" "marker-mid" "marker-end"})

(def ^:private named-attributes
  (into presentation-attributes
        #{"preserveAspectRatio" "clipPathUnits" "maskUnits" "maskContentUnits"
          "gradientUnits" "spreadMethod" "patternUnits" "patternContentUnits" "markerUnits" "orient" "lengthAdjust"}))

(def ^:private fragment-id #"[-_A-Za-z0-9:.]+")
(def ^:private number-source "[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?")
(def ^:private number-pattern (re-pattern number-source))

(defn- local-ref [value]
  (second (re-matches #"#([-_A-Za-z0-9:.]+)" value)))

(defn- paint-ref [value]
  (second (re-matches #"url\(\s*['\"]?#([-_A-Za-z0-9:.]+)['\"]?\s*\)" value)))

(def ^:private functional-colour #"(?:rgb|hsl)a?\([0-9.,%+ /-]+\)")

(defn- finite-number? [value]
  (and (re-matches number-pattern value) (js/Number.isFinite (js/Number value))))

(defn- safe-value? [key value]
  (cond
    (= key "id") (re-matches fragment-id value)
    (= key "filter") (or (= "none" value) (paint-ref value))
    (#{"filterUnits" "primitiveUnits"} key) (#{"objectBoundingBox" "userSpaceOnUse"} value)
    (#{"in" "in2" "result"} key) (re-matches fragment-id value)
    (= key "type") (or (matrix-types value) (transfer-types value))
    (= key "values") (let [numbers (str/split value #"[,\s]+")]
                       (and (<= (count numbers) 20) (every? finite-number? numbers)))
    (= key "tableValues") (or (str/blank? value) (every? finite-number? (str/split value #"[,\s]+")))
    (and (transfer-coefficients key) (not= "offset" key)) (finite-number? value)
    (= key "operator") (#{"over" "in" "out" "atop" "xor"} value)
    (= key "edgeMode") (#{"none" "duplicate" "wrap"} value)
    (= key "stdDeviation") (let [numbers (str/split value #"[,\s]+")]
                             (and (<= 1 (count numbers) 2)
                                  (every? #(and (re-matches number-pattern %)
                                                (js/Number.isFinite (js/Number %)) (<= 0 (js/Number %))) numbers)))
    (#{"href" "xlink:href"} key) (local-ref value)
    (= key "xml:space") (#{"preserve" "default"} value)
    (= key "white-space") (#{"pre" "normal"} value)
    (reference-attributes key) (or (paint-ref value)
                                   (re-matches #"[#A-Za-z0-9.,%+ /-]+" value)
                                   (and (#{"fill" "stroke"} key) (re-matches functional-colour value)))
    (#{"color" "stop-color" "flood-color"} key) (or (re-matches functional-colour value)
                                                    (re-matches #"(?:#[a-fA-F0-9]+|[a-zA-Z]+)" value))
    (= key "font-family") (re-matches #"[\u0080-\uFFFFA-Za-z0-9\s_,'\"-]+" value)
    (#{"transform" "gradientTransform" "patternTransform"} key)
    (re-matches #"[A-Za-z0-9.,%+()\s-]+" value)
    (#{"d" "points"} key) (re-matches #"[MmLlHhVvQqTtSsCcAaZz0-9eE.,+\s-]+" value)
    (numeric-attributes key) (re-matches #"[A-Za-z0-9.,%+\s-]+" value)
    (named-attributes key) (re-matches #"[A-Za-z0-9.,%+\s-]+" value)))

(defn- allowed-css? [key value]
  (and (presentation-attributes key) (safe-value? key value)))

(defn- stylesheet-rules [root omitted!]
  (into [] (mapcat (fn [{:keys [name attrs children]}]
                     (when (= "style" name)
                       (if (and (contains? #{nil "text/css"} (attrs "type"))
                                (contains? #{nil "" "all"} (attrs "media")))
                         (styles/stylesheet (apply str (map #(if (string? %) % (:cdata %)) children))
                                             allowed-css? omitted!)
                         (omitted!)))))
        (filter map? (tree-seq #(and (map? %) (elements (:name %))) :children root))))

(defn- embedded-image-url [source]
  (try
    (some-> (raster-artwork/from-data-url (str/trim source)) :artwork raster-artwork/data-url)
    (catch :default _ nil)))

(defn- filter-children [children]
  (remove #(or (and (string? %) (str/blank? %)) (:comment %) (#{"title" "desc"} (:name %))) children))

(defn- valid-filter-attributes? [attrs]
  (and (not (or (attrs "href") (attrs "xlink:href")))
       (every? (fn [[key value]] (safe-value? key (str/trim value)))
               (select-keys attrs ["operator" "edgeMode" "stdDeviation" "in" "in2" "result" "filterUnits" "primitiveUnits"]))))

(defn- transfer-channel? [{:keys [name attrs children]}]
  (and (transfer-channels name)
       (valid-filter-attributes? attrs)
       (or (nil? (attrs "type")) (transfer-types (str/trim (attrs "type"))))
       (every? (fn [[key value]]
                 (let [value (str/trim value)]
                   (if (= key "tableValues") (safe-value? key value) (finite-number? value))))
               (select-keys attrs (conj transfer-coefficients "tableValues")))
       (empty? (filter-children children))))

(defn- supported-filter? [{:keys [attrs children]}]
  (let [primitives (filter-children children)
        [primitive & others] primitives]
    (and (valid-filter-attributes? attrs)
         (seq primitives)
         (every? #(valid-filter-attributes? (:attrs % {})) primitives)
         (if (some #(= "feDropShadow" (:name %)) primitives)
           (and (empty? others) (empty? (filter-children (:children primitive)))
                (contains? #{nil "SourceGraphic" "SourceAlpha"} (some-> (get-in primitive [:attrs "in"]) str/trim)))
           (every? (fn [{:keys [name attrs children]}]
                     (and (filter-primitives name)
                          (not= "feMergeNode" name)
                          (let [children (filter-children children)]
                            (case name
                              "feMerge" (every? #(and (= "feMergeNode" (:name %)) (valid-filter-attributes? (:attrs %))
                                                       (empty? (filter-children (:children %)))) children)
                              "feComponentTransfer" (every? transfer-channel? children)
                              "feColorMatrix" (and (empty? children)
                                                   (or (nil? (attrs "type")) (matrix-types (str/trim (attrs "type"))))
                                                   (or (nil? (attrs "values"))
                                                       (safe-value? "values" (str/trim (attrs "values")))))
                              (empty? children)))))
                   primitives)))))

(defn- static-tree [{:keys [name attrs children] :as node} rules ancestors omitted!]
  (cond
    (string? node) node
    (:cdata node) (:cdata node)
    (= "style" name) nil
    (and (= "filter" name) (not (supported-filter? node))) (omitted!)
    (elements name)
    (let [subject (when (seq rules) (styles/subject node))
          attrs (if-let [marker (get attrs "marker")]
                  (merge (zipmap styles/marker-properties (repeat marker)) (dissoc attrs "marker"))
                  attrs)
          inline (when-let [source (get attrs "style")] (styles/declarations source allowed-css? omitted!))
          attrs (if (or subject (seq inline))
                  (merge attrs (styles/attributes rules subject ancestors inline))
                  attrs)
          image? (= name "image")
          image-url (when image? (some-> (or (attrs "href") (attrs "xlink:href")) embedded-image-url))
          attrs (if image? (dissoc attrs "href" "xlink:href") attrs)]
      (if (and image? (nil? image-url))
        (omitted!)
        {:name name
         :attrs (into (if image-url {"xlink:href" image-url} {})
                      (keep (fn [[key raw]]
                              (let [value (str/trim raw)]
                                (cond
                                  (safe-value? key value) [key value]
                                  (or (reference-attributes key) (#{"href" "xlink:href"} key)
                                      (str/starts-with? key "on"))
                                  (omitted!))))) attrs)
         :children (into [] (keep #(static-tree % rules (cons subject ancestors) omitted!)) children)}))
    (or (:processing-instruction node) (and name (not (#{"metadata" "title" "desc" "namedview" "sodipodi:namedview"} name))))
    (omitted!)))

(def ^:private length-pattern (re-pattern (str "(" number-source ")(px|pt|pc|in|cm|mm|Q)?")))

(defn- svg-length [value]
  (when-let [[_ magnitude unit] (re-matches length-pattern (str/trim (or value "")))]
    (let [pixels (* (js/Number magnitude) ({"pt" (/ 96 72) "pc" 16 "in" 96 "cm" (/ 96 2.54)
                                           "mm" (/ 96 25.4) "Q" (/ 96 101.6)} unit 1))]
      (when (and (js/Number.isFinite pixels) (pos? pixels)) pixels))))

(defn- viewport [{:strs [width height viewBox]}]
  (let [parts (when viewBox (str/split (str/trim viewBox) #"[,\s]+"))
        [x y w h] (when (and (= 4 (count parts)) (every? #(re-matches number-pattern %) parts)) (mapv js/Number parts))
        ratio (when (and (every? js/Number.isFinite [x y w h]) (pos? w) (pos? h)) (/ w h))
        width (svg-length width)
        height (svg-length height)]
    (when (and viewBox (not ratio)) (throw (ex-info "The SVG viewBox must have a positive width and height." {})))
    (let [size [(or width (when (and height ratio) (* height ratio)) w 300)
                (or height (when (and width ratio) (/ width ratio)) h 150)]]
      (when-not (every? #(and (js/Number.isFinite %) (pos? %)) size)
        (throw (ex-info "The SVG has invalid artwork dimensions." {})))
      size)))

(defonce ^:private parsed-cache (js/WeakMap.))

(defn- parse-artwork [{:keys [source] :as artwork}]
  (or (.get parsed-cache artwork)
      (let [xml-document (xml/parse source)
            root (.-documentElement xml-document)
            omitted (volatile! false)
            omitted! #(do (vreset! omitted true) nil)]
        (when-not (and (= "svg" (.-nodeName root)) (or (nil? (.-namespaceURI root)) (= svg-uri (.-namespaceURI root))))
          (throw (ex-info "This file does not contain an SVG drawing." {})))
        (let [source-tree (xml/element-tree root)
              rules (stylesheet-rules source-tree omitted!)
              tree (static-tree source-tree rules nil omitted!)]
          (when-not (some #(and (map? %) (drawing-elements (:name %))) (tree-seq map? :children tree))
            (throw (ex-info "This SVG has no supported vector artwork." {:feature :empty-svg :omitted? @omitted})))
          (let [result {:tree tree :size (viewport (:attrs tree)) :omitted? @omitted}]
            (.set parsed-cache artwork result)
            result)))))

(defn from-source [source]
  (let [{:keys [tree size omitted?] :as parsed} (parse-artwork {:source source})
        source (xml/write-tree (update tree :attrs merge {"xmlns" svg-uri "xmlns:xlink" "http://www.w3.org/1999/xlink"}))
        asset {:source source}]
    (.set parsed-cache asset parsed)
    [(assoc (artwork/frame size) :kind :svg-artwork :artwork asset) omitted?]))

(defn size [object] (:size (parse-artwork (:artwork object))))

(defn overflow-visible? [object]
  (= "visible" (get-in (parse-artwork (:artwork object)) [:tree :attrs "overflow"])))

(defn validate [object]
  (when (#{:svg-artwork :math-formula} (:kind object))
    (parse-artwork (:artwork object))
    (artwork/validate-frame object)))

(defn- drop-shadow-steps [attrs]
  ;; Older SVG readers support the primitive sequence but skip the shorthand.
  (let [space (select-keys attrs [:color-interpolation-filters])
        area (select-keys attrs [:x :y :width :height :result])]
    [[:feGaussianBlur (merge space {:in "SourceAlpha" :stdDeviation (:stdDeviation attrs "2")})]
     [:feOffset (merge space {:dx (:dx attrs "2") :dy (:dy attrs "2") :result "shadow-offset"})]
     [:feFlood (merge space (select-keys attrs [:color :flood-color :flood-opacity]))]
     [:feComposite (merge space {:in2 "shadow-offset" :operator "in" :result "shadow-painted"})]
     [:feMerge (merge space area)
      [:feMergeNode {:in "shadow-painted"}]
      [:feMergeNode {:in (:in attrs "SourceGraphic")}]]]))

(defn- svg-node [{:keys [name attrs children] :as node} ids prefix]
  (if (string? node) node
    (let [css (select-keys attrs (cond-> ["font-kerning" "mask-type" "transform-origin" "transform-box"]
                                   (svg-geometry/css-transform? (attrs "transform")) (conj "transform")))
          attributes (into {}
                           (keep (fn [[key value]]
                                   (cond
                                     (= key "id") [:id (str prefix (ids value))]
                                     (= key "xml:space") [:xml-space value]
                                     (= key "white-space") nil
                                     (contains? css key) nil
                                     (and (= name "image") (= key "xlink:href")) [:xlink-href value]
                                     (#{"href" "xlink:href"} key) (when-let [id (ids (local-ref value))]
                                                                   [(if (= key "href") :href :xlink-href) (str "#" prefix id)])
                                     (and (reference-attributes key) (paint-ref value))
                                     (when-let [id (ids (paint-ref value))]
                                       [(keyword key) (str "url(#" prefix id ")")])
                                     :else [(keyword key) value])))
                           attrs)
          attributes (cond-> attributes
                       (seq css) (assoc :style (update-keys css keyword))
                       (attrs "white-space")
                       (assoc :xml-space (if (= "pre" (attrs "white-space")) "preserve" "default")))
          attributes (if (= "marker" name)
                       (try (svg-geometry/resolve-marker-reference attributes)
                            (catch cljs.core.ExceptionInfo _ attributes))
                       attributes)]
      (into [(keyword name) attributes]
            (mapcat (fn [child]
                      (let [rendered (svg-node child ids prefix)]
                        (if (= "feDropShadow" (:name child))
                          (drop-shadow-steps (second rendered))
                          [rendered]))))
            children))))

(def ^:private css-transform-properties [:transform :transform-origin :transform-box])

(defn- portable-transforms [svg size]
  (let [transforms (js/WeakMap.)
        capture! (fn [[_ {:keys [style]} :as node] matrix]
                   (when (and style (some style css-transform-properties) (not= "none" (:transform style)))
                     ;; A reused definition can resolve to different matrices in different viewports.
                     (let [prior (.get transforms node)]
                       (.set transforms node (if (or (nil? prior) (= prior matrix)) matrix :multiple)))))]
    (svg-geometry/scene svg (constantly nil) svg-geometry/measure-text
                        {:viewport size :stroke-box clipping/stroke-box :capture-transform! capture!})
    (letfn [(rewrite [[tag attrs & children :as node]]
              (let [matrix (.get transforms node)
                    attrs (if (vector? matrix)
                            (let [css (apply dissoc (:style attrs) css-transform-properties)
                                  coefficients (map #(if (< (js/Math.abs %) 1e-12) 0 %) matrix)]
                              (cond-> (assoc attrs :transform (str "matrix(" (str/join " " coefficients) ")"))
                                (seq css) (assoc :style css)
                                (empty? css) (dissoc :style)))
                            attrs)
                    element (into [tag attrs] (map #(if (vector? %) (rewrite %) %)) children)]
                ;; In SVG 1.1 the viewport needs an outer group to carry its transform.
                (if (and (vector? matrix) (= :svg tag) (nil? (:id attrs)))
                  [:g {:transform (:transform attrs)} (update element 1 dissoc :transform)]
                  element)))]
      (rewrite svg))))

(defn render [object prefix]
  (let [{:keys [tree size]} (parse-artwork (:artwork object))
        [w h] size
        all-nodes (tree-seq map? :children tree)
        ids (into {} (map-indexed (fn [index id] [id index]))
                  (distinct (keep #(get-in % [:attrs "id"]) all-nodes)))
        svg (update (svg-node tree ids prefix) 1 #(assoc % :x 0 :y 0 :width w :height h))
        css-transforms? (some (fn [{:keys [attrs]}]
                               (or (attrs "transform-origin") (attrs "transform-box")
                                   (svg-geometry/css-transform? (attrs "transform"))))
                             (filter map? all-nodes))]
    ;; Give unstyled text the same defaults in the editor and standalone files.
    [:g (cond-> {:transform (artwork/transform object size)}
          (some #(= "text" (:name %)) all-nodes) (merge svg-geometry/default-text-style))
     (if css-transforms? (portable-transforms svg size) svg)]))

(defn- painted-polygons [object]
  (try
    (let [unsupported? (volatile! false)
          warn! (fn [message] (when-not (= "partial SVG opacity" message) (vreset! unsupported? true)))
          items (svg-geometry/scene (render object "ink-") warn! svg-geometry/measure-text
                                    {:stroke-box clipping/stroke-box})]
      (when-not @unsupported? (clipping/painted-polygons items)))
    (catch :default _ nil)))

(defonce ^:private painted-outlines (js/WeakMap.))

(defn painted-outline
  "Return the occupied SVG region, including boundaries around transparent holes."
  [object]
  (if (.has painted-outlines object)
    (.get painted-outlines object)
    (let [outline (when-some [contours (painted-polygons object)]
                    (let [edges (into [] (mapcat v/polygon-edges) contours)]
                      (cond-> {:edges edges :contours contours}
                        (seq contours) (assoc :box (v/points-box (mapcat identity contours))
                                              :boundary (mapv #(vector % (v/segment-box % 0)) edges)))))]
      (.set painted-outlines object outline)
      outline)))

(defn- sampled-boundary? [tree]
  (let [nodes (tree-seq map? :children tree)
        definitions (into {} (keep (fn [node] (when-let [id (get-in node [:attrs "id"])] [id node]))) nodes)]
    (loop [pending (filter #(or (#{"clipPath" "mask"} (:name %))
                                (some-> (get-in % [:attrs "filter"]) paint-ref)) nodes)
           seen #{}]
      (when-let [{:keys [name attrs children]} (first pending)]
        (if (#{"mask" "text" "filter"} name) true
          (let [href (some-> (or (get attrs "href") (get attrs "xlink:href")) local-ref)
                links (remove seen (into (if href [href] [])
                                         (keep #(some-> (get attrs %) paint-ref)) reference-attributes))]
            (recur (concat (filter map? children) (keep definitions links) (rest pending))
                   (into seen links))))))))

(defn ink-sample-source
  "Return a viewport-sized SVG image when vector geometry cannot describe a paint effect."
  [object sample-size]
  (let [{:keys [tree size]} (parse-artwork (:artwork object))]
    (when (and (sampled-boundary? tree) (nil? (painted-outline object)))
      (let [[width height] (sample-size size)
            [_ _ svg] (render object "ink-sample-")
            source (xml/hiccup [:svg {:xmlns svg-uri :xmlns:xlink "http://www.w3.org/1999/xlink"
                                     :width width :height height
                                     :viewBox (str/join " " (into [0 0] size))
                                     :preserveAspectRatio "none"} svg])]
        {:mime "image/svg+xml" :pixels [width height] :bytes (.encode (js/TextEncoder.) source)}))))
