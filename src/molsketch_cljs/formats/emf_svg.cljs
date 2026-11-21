(ns molsketch-cljs.formats.emf-svg
  "Translate the editor's sanitised SVG artwork to paths, text and viewport clips."
  (:require [clojure.string :as str]
            ["colord" :as colour]
            ["colord/plugins/names" :as colour-names]
            ["svgpath" :as svgpath]
            [molsketch-cljs.util :as v]))

(colour/extend #js [(or (.-default colour-names) colour-names)])

(def identity-matrix [1 0 0 1 0 0])

(defn project [[a b c d e f] [x y]]
  [(+ (* a x) (* c y) e) (+ (* b x) (* d y) f)])

(defn multiply [[a b c d e f :as outer] [p q r s t u]]
  (into [(+ (* a p) (* c q)) (+ (* b p) (* d q))
         (+ (* a r) (* c s)) (+ (* b r) (* d s))]
        (project outer [t u])))

(defn translation [x y] [1 0 0 1 x y])

(defn- transform [source]
  (if (and source (not= "none" source))
    (let [points (volatile! [])
          basis (.transform (svgpath "M0 0L1 0L0 1") source)]
      (.iterate basis (fn [segment] (vswap! points conj [(aget segment 1) (aget segment 2)]) nil))
      (let [[o i j] @points]
        (into [] cat [(v/displacement o i) (v/displacement o j) o])))
    identity-matrix))

(defn- numbers [source]
  (when (seq (str/trim (or source "")))
    (mapv js/Number (str/split (str/trim source) #"[\s,]+"))))

(defn- length-in [value basis]
  (cond
    (nil? value) 0
    (number? value) value
    :else
    (if-let [[_ amount unit] (re-matches #"([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)(px|pt|pc|in|mm|cm|Q|%)?" value)]
      (let [resolved (* (js/Number amount) (case unit "%" (/ basis 100) "pt" (/ 96 72) "pc" 16 "in" 96
                                                    "mm" (/ 96 25.4) "cm" (/ 96 2.54) "Q" (/ 96 101.6) 1))]
        (when-not (js/Number.isFinite resolved) (throw (ex-info "invalid SVG lengths" {})))
        resolved)
      (throw (ex-info "SVG lengths with unsupported units" {})))))

(defn viewport-map [[width height] [x y w h] aspect]
  (let [[align fit] (str/split (str/replace (or aspect "xMidYMid meet") #"^defer\s+" "") #"\s+")
        sx (/ width w) sy (/ height h)
        scale ((if (= fit "slice") max min) sx sy)
        [sx sy] (if (= align "none") [sx sy] [scale scale])
        align-offset (fn [space axis]
                       (* space (cond (str/includes? align (str axis "Max")) 1
                                      (str/includes? align (str axis "Mid")) 0.5
                                      :else 0)))]
    [sx 0 0 sy
     (- (align-offset (- width (* sx w)) "x") (* sx x))
     (- (align-offset (- height (* sy h)) "Y") (* sy y))]))

(defn- node-parts [[tag & content]]
  (if (map? (first content)) [tag (first content) (rest content)] [tag {} content]))

(defn path-segments [data]
  (when (seq data)
    (let [path (svgpath data)
          result (volatile! [])]
      (when (seq (.-err path)) (throw (ex-info "malformed SVG paths" {})))
      (.iterate (-> path .abs .unshort .unarc)
                (fn [segment _ x y]
                  (let [[command & coords] (array-seq segment)
                        [a b c d] coords
                        step (case command
                               "M" [:move coords]
                               "L" [:line coords]
                               "H" [:line [a y]]
                               "V" [:line [x a]]
                               "C" [:cubic (partition 2 coords)]
                               "Q" (let [control [a b] target [c d]
                                         toward (fn [point] (v/translate point (v/scale (v/displacement point control) (/ 2 3))))]
                                     [:cubic [(toward [x y]) (toward target) target]])
                               "Z" [:close])]
                    (when-not (every? js/Number.isFinite coords)
                      (throw (ex-info "malformed SVG paths" {})))
                    (vswap! result conj step)
                    nil)))
      @result)))

(defn- rectangle-path [x y width height rx ry]
  (when (and (pos? width) (pos? height))
    (let [rx (min (/ width 2) rx) ry (min (/ height 2) ry)
          r (+ x width) b (+ y height)]
      (if (and (pos? rx) (pos? ry))
        (str "M" (+ x rx) " " y "H" (- r rx)
             "A" rx " " ry " 0 0 1 " r " " (+ y ry) "V" (- b ry)
             "A" rx " " ry " 0 0 1 " (- r rx) " " b "H" (+ x rx)
             "A" rx " " ry " 0 0 1 " x " " (- b ry) "V" (+ y ry)
             "A" rx " " ry " 0 0 1 " (+ x rx) " " y "Z")
        (str "M" x " " y "H" r "V" b "H" x "Z")))))

(defn- ellipse-path [cx cy rx ry]
  (when (and (pos? rx) (pos? ry))
    (str "M" (- cx rx) " " cy "A" rx " " ry " 0 1 0 " (+ cx rx) " " cy
         "A" rx " " ry " 0 1 0 " (- cx rx) " " cy "Z")))

(defn- geometry [tag attrs [width height]]
  (let [x #(length-in (attrs %) width) y #(length-in (attrs %) height)]
    (case tag
      :path (path-segments (:d attrs))
      :line [[:move [(x :x1) (y :y1)]] [:line [(x :x2) (y :y2)]]]
      (:polyline :polygon)
      (when-let [points (seq (partition 2 (numbers (:points attrs))))]
        (cond-> (into [[:move (first points)]] (map (fn [point] [:line point])) (rest points))
          (= tag :polygon) (conj [:close])))
      :rect (path-segments (rectangle-path (x :x) (y :y) (x :width) (y :height)
                                           (x (if (:rx attrs) :rx :ry)) (y (if (:ry attrs) :ry :rx))))
      :ellipse (path-segments (ellipse-path (x :cx) (y :cy) (x :rx) (y :ry)))
      :circle (let [r (length-in (:r attrs) (/ (v/len [width height]) (js/Math.sqrt 2)))]
                (path-segments (ellipse-path (x :cx) (y :cy) r r))))))

(def inherited-style
  [:color :fill :fill-opacity :fill-rule :stroke :stroke-opacity :stroke-width
   :stroke-dasharray :stroke-dashoffset :stroke-linecap :stroke-linejoin :stroke-miterlimit
   :font-family :font-size :font-weight :font-style :text-anchor :text-decoration :visibility :xml-space])

(defn- inherit [style attrs]
  (merge style (into {} (remove (fn [[_ value]] (= value "inherit"))) (select-keys attrs inherited-style))))

(defn- alpha [value]
  (if (nil? value) 1 (length-in value 1)))

(defn- paint-colour [{:keys [style warn!]} key]
  (let [source (style key)
        source (if (= "currentcolor" (some-> source str/lower-case)) (:color style) source)
        opacity (alpha (style ({:fill :fill-opacity :stroke :stroke-opacity} key)))]
    (when (and source (not= "none" source) (pos? opacity))
      (let [paint (colour/colord source)]
        (cond
          (str/starts-with? source "url(") (warn! "SVG gradients or patterns")
          (not (.isValid paint)) (warn! "unsupported SVG colours")
          (pos? (.alpha paint))
          (do (when (< (* opacity (.alpha paint)) 1) (warn! "partial SVG opacity"))
              (subs (.toHex paint) 0 7)))))))

(defn- path-style [{:keys [style viewport warn!] :as context} attrs]
  (let [scale (/ (v/len viewport) (js/Math.sqrt 2))
        width (length-in (:stroke-width style) scale)
        stroke (when (pos? width) (paint-colour context :stroke))
        dash (:stroke-dasharray style)
        dash (when (and stroke dash (not= dash "none"))
               (mapv #(length-in % scale) (str/split dash #"[\s,]+")))]
    (when (and stroke (or (= "non-scaling-stroke" (:vector-effect attrs))
                         (and (seq dash) (not (zero? (length-in (:stroke-dashoffset style) scale))))))
      (warn! "SVG stroke effects"))
    {:fill (paint-colour context :fill) :stroke stroke :stroke-width width
     :stroke-linecap (:stroke-linecap style) :stroke-linejoin (:stroke-linejoin style)
     :stroke-miterlimit (length-in (:stroke-miterlimit style "4") 1)
     :stroke-dasharray (when (some pos? dash) (if (odd? (count dash)) (into dash dash) dash))
     :fill-rule (:fill-rule style)}))

(defn- text-position [[x y] {:keys [viewport]} attrs]
  (let [[w h] viewport]
    [(+ (if-some [value (:x attrs)] (length-in value w) x) (length-in (:dx attrs) w))
     (+ (if-some [value (:y attrs)] (length-in value h) y) (length-in (:dy attrs) h))]))

(defn- text-commands [{:keys [style matrix warn! text-width] :as context} attrs children start chunk]
  (when (some attrs [:rotate :textLength :lengthAdjust :letter-spacing :word-spacing :dominant-baseline :baseline-shift])
    (warn! "some SVG text positioning"))
  (let [style (inherit style attrs)
        opacity (alpha (:opacity attrs))
        size (length-in (:font-size style) (get-in context [:viewport 1]))
        paint (paint-colour (assoc context :style style) :fill)
        settings (assoc style :font-size size :fill paint)
        start (text-position start context attrs)
        chunk (if (some attrs [:x :y]) (js-obj) chunk)]
    (when (and (pos? opacity) (or (< opacity 1) (paint-colour (assoc context :style style) :stroke)))
      (warn! "SVG text strokes or opacity"))
    (reduce (fn [{:keys [position items chunk] :as state} child]
              (if (string? child)
                (let [text (if (= "preserve" (:xml-space style))
                             (str/replace child #"[\r\n\t]" " ")
                             (str/replace child #"\s+" " "))]
                  (if (or (empty? text) (and (str/blank? text) (> (count children) 1)))
                    state
                    (let [[x y] position
                          width (text-width settings text)]
                      {:position [(+ x width) y] :chunk chunk
                       :items (conj items {:kind :text :matrix matrix :text text :width width :chunk chunk
                                          :style (assoc settings :x x :y y)
                                          :visible? (and (pos? size) paint (pos? opacity)
                                                         (not (#{"hidden" "collapse"} (:visibility style))))})})))
                (let [[tag attrs children] (node-parts child)]
                  (if (and (= :tspan tag) (not= "none" (:display attrs)))
                    (let [subspan (text-commands (assoc context :style style) attrs children position chunk)]
                      (update subspan :items #(into items %)))
                    state))))
            {:position start :items [] :chunk chunk} children)))

(defn- text-items [context attrs children]
  (let [items (:items (text-commands context attrs children [0 0] (js-obj)))]
    (into []
          (mapcat (fn [[first-run :as runs]]
                    (let [last-run (last runs)
                          width (- (+ (get-in last-run [:style :x]) (:width last-run)) (get-in first-run [:style :x]))
                          shift (case (get-in first-run [:style :text-anchor]) "middle" (/ width 2) "end" width 0)]
                      (for [run runs :when (:visible? run)]
                        (-> run (update :style #(-> % (dissoc :text-anchor) (update :x - shift))))))))
          (partition-by :chunk items))))

(declare walk with-clip)

(defn- viewport-clip [matrix width height items]
  [{:kind :clip
    :paths [{:matrix matrix :segments (path-segments (rectangle-path 0 0 width height 0 0))}]
    :items items}])

(defn- svg-viewport [{[pw ph] :viewport :keys [matrix] :as context} attrs children]
  (let [x (length-in (:x attrs) pw) y (length-in (:y attrs) ph)
        w (length-in (:width attrs pw) pw) h (length-in (:height attrs ph) ph)
        box (numbers (:viewBox attrs))
        local (multiply matrix (translation x y))]
    (when (and box (not (and (= 4 (count box)) (every? js/Number.isFinite box) (every? pos? (drop 2 box)))))
      (throw (ex-info "invalid SVG viewports" {})))
    (when (and (pos? w) (pos? h))
      (let [view-context (if box
                           (assoc context :viewport (subvec box 2)
                                  :matrix (multiply local (viewport-map [w h] box (:preserveAspectRatio attrs))))
                           (assoc context :viewport [w h] :matrix local))
            items (with-clip view-context (:clip-path attrs) (into [] (mapcat #(walk view-context %)) children))]
        (if (or (empty? items) (= "visible" (:overflow attrs)))
          items
          (viewport-clip local w h items))))))

(defn image-item [{[vw vh] :viewport :keys [matrix]} attrs]
  (let [x (length-in (:x attrs) vw) y (length-in (:y attrs) vh)
        w (length-in (:width attrs) vw) h (length-in (:height attrs) vh)
        source (or (:xlink-href attrs) (:href attrs))]
    (when (and source (pos? w) (pos? h))
      (let [local (multiply matrix (translation x y))
            aspect (:preserveAspectRatio attrs)
            items [{:kind :image :source source :matrix local :size [w h] :aspect aspect
                    :opacity (min 1 (alpha (:opacity attrs)))}]]
        (if (some-> aspect (str/ends-with? "slice"))
          (viewport-clip local w h items)
          items)))))

(defn- clipping-paths [matrix viewport nodes]
  (into []
        (mapcat (fn [node]
                  (when (vector? node)
                    (let [[tag attrs children] (node-parts node)
                          local (multiply matrix (transform (:transform attrs)))]
                      (when-not (or (= "none" (:display attrs)) (#{"collapse" "hidden"} (:visibility attrs)))
                        (if (= :g tag)
                          (clipping-paths local viewport children)
                          (if (#{:path :line :polygon :polyline :rect :ellipse :circle} tag)
                            (when-let [segments (seq (geometry tag attrs viewport))]
                              [{:matrix local :segments segments :rule (:clip-rule attrs)}])
                            (throw (ex-info "unsupported SVG clipping geometry" {})))))))))
        nodes))

(defn- with-clip [{:keys [ids matrix viewport]} source items]
  (if-let [[_ id] (some->> source (re-matches #"url\(#([^)]+)\)"))]
    (let [[tag attrs children] (some-> (ids id) node-parts)]
      (when-not (and (= tag :clipPath) (not= "objectBoundingBox" (:clipPathUnits attrs)))
        (throw (ex-info "unsupported SVG clipping geometry" {})))
      (let [paths (clipping-paths (multiply matrix (transform (:transform attrs))) viewport children)
            rule (or (:rule (first paths)) (:clip-rule attrs))]
        (when (and (seq items) (seq paths))
          [{:kind :clip :paths paths :rule rule :items items}])))
    items))

(defn- use-items [{[w h] :viewport :keys [matrix ids visiting warn!] :as context} attrs]
  (let [id (some-> (or (:href attrs) (:xlink-href attrs)) (subs 1))
        target (ids id)]
    (if (and target (not (visiting id)))
      (let [[tag props children] (node-parts target)
            translated (multiply matrix (translation (length-in (:x attrs) w) (length-in (:y attrs) h)))
            context (assoc context :matrix translated :visiting (conj visiting id))
            node (case tag
                   (:svg :symbol) (into [:svg (merge props (select-keys attrs [:width :height]))] children)
                   target)]
        (walk context node))
      (warn! "missing or circular SVG references"))))

(defn- walk [{:keys [matrix style viewport warn!] :as context} node]
  (when (vector? node)
    (let [[tag attrs children] (node-parts node)]
      (try
        (when (and (not= "none" (:display attrs)) (pos? (alpha (:opacity attrs))))
          (let [context (assoc context :matrix (multiply matrix (transform (:transform attrs)))
                               :style (inherit style attrs))
                visible? (not (#{"hidden" "collapse"} (get-in context [:style :visibility])))]
            (when (and (< (alpha (:opacity attrs)) 1) (not (#{:defs :symbol :image} tag)))
              (warn! "partial SVG opacity"))
            (with-clip
              context (when (not= :svg tag) (:clip-path attrs))
              (cond
                (#{:defs :symbol :mask :clipPath :marker :linearGradient :radialGradient :pattern} tag) nil
                (and (:mask attrs) (not= "none" (:mask attrs))) (warn! "masked SVG elements")
                (= :g tag) (into [] (mapcat #(walk context %)) children)
                (= :svg tag) (svg-viewport context attrs children)
                (= :use tag) (use-items context attrs)
                (= :text tag) (text-items context attrs children)
                (not visible?) nil
                (= :image tag) (image-item context attrs)
                :else
                (let [segments (geometry tag attrs viewport)
                      style (path-style context attrs)]
                  (when (and (seq segments) (or (:fill style) (:stroke style)))
                    (when (some #(let [value (attrs %)] (and value (not= value "none")))
                                [:marker-start :marker-mid :marker-end])
                      (warn! "SVG markers"))
                    [{:kind :path :matrix (:matrix context) :style style :segments segments}]))))))
        (catch cljs.core.ExceptionInfo error
          (warn! (ex-message error)))))))

(defn scene [node warn! text-width]
  (let [nodes (tree-seq vector? (fn [node] (nth (node-parts node) 2)) node)
        ids (into {} (keep (fn [node]
                            (when (vector? node)
                              (when-let [id (:id (second (node-parts node)))] [id node])))) nodes)]
    (walk {:matrix identity-matrix :viewport [300 150] :ids ids :visiting #{}
           :warn! warn! :text-width text-width
           :style {:color "#000000" :fill "#000000" :stroke-width 1
                   :font-size 16 :font-family "Arial, sans-serif"}} node)))
