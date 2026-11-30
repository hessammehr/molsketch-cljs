(ns molsketch-cljs.formats.emf-svg
  "Translate the editor's sanitised SVG artwork to paths, text and viewport clips."
  (:require [clojure.string :as str]
            ["colord" :as colour]
            ["colord/plugins/names" :as colour-names]
            ["svgpath" :as svgpath]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.svg-markers :as markers]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(colour/extend #js [(or (.-default colour-names) colour-names)])

(def identity-matrix [1 0 0 1 0 0])

(defn project [[a b c d e f] [x y]]
  [(+ (* a x) (* c y) e) (+ (* b x) (* d y) f)])

(defn multiply [[a b c d e f :as outer] [p q r s t u]]
  (into [(+ (* a p) (* c q)) (+ (* b p) (* d q))
         (+ (* a r) (* c s)) (+ (* b r) (* d s))]
        (project outer [t u])))

(defn inverse [[a b c d e f]]
  (let [det (- (* a d) (* b c))]
    (when (and (not (zero? det)) (js/Number.isFinite det))
      (mapv #(/ % det) [d (- b) (- c) a (- (* c f) (* d e)) (- (* b e) (* a f))]))))

(defn translation [x y] [1 0 0 1 x y])

(defn transform [source]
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

(defn length-in [value basis]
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

(defn css-transform? [source]
  (and (some? source) (not= "none" source)
       (not (re-matches #"(?:(?:matrix|translate|scale|rotate|skewX|skewY)\s*\([0-9.eE+\s,-]+\)[\s,]*)+"
                        (str/trim source)))))

(defn- angle-degrees [source]
  (when-let [[_ magnitude unit] (re-matches #"([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)(deg|rad|grad|turn)?" source)]
    (* (js/Number magnitude) (case unit "rad" (/ 180 js/Math.PI) "grad" 0.9 "turn" 360 1))))

(defn- unitless [source]
  (when (re-matches #"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?" source)
    (js/Number source)))

(defn- css-scale [source]
  (if (str/ends-with? source "%")
    (some-> (unitless (subs source 0 (dec (count source)))) (/ 100))
    (unitless source)))

(defn- css-skew [source]
  (some-> source angle-degrees (* (/ js/Math.PI 180)) js/Math.tan))

(defn- css-transform-function [[_ operation source] [w h]]
  (let [[x y z :as args] (str/split (str/trim source) #"[\s,]+")
        n (count args)
        [op values] (case (str/lower-case operation)
                      "matrix" (when (= 6 n) ["matrix" (map unitless args)])
                      "translate" (when (<= 1 n 2) ["translate" [(length-in x w) (length-in y h)]])
                      "translatex" (when (= 1 n) ["translate" [(length-in x w) 0]])
                      "translatey" (when (= 1 n) ["translate" [0 (length-in x h)]])
                      "scale" (when (<= 1 n 2) ["scale" [(css-scale x) (css-scale (or y x))]])
                      "scalex" (when (= 1 n) ["scale" [(css-scale x) 1]])
                      "scaley" (when (= 1 n) ["scale" [1 (css-scale x)]])
                      "rotate" (case n 1 ["rotate" [(angle-degrees x)]]
                                       3 ["rotate" [(angle-degrees x) (unitless y) (unitless z)]] nil)
                      "rotatez" (when (= 1 n) ["rotate" [(angle-degrees x)]])
                      "skewx" (when (= 1 n) ["skewX" [(angle-degrees x)]])
                      "skewy" (when (= 1 n) ["skewY" [(angle-degrees x)]])
                      "skew" (when (<= 1 n 2) ["matrix" [1 (css-skew (or y "0")) (css-skew x) 1 0 0]])
                      nil)]
    (when (and op (every? js/Number.isFinite values))
      (str op "(" (str/join " " values) ")"))))

(defn- css-transform [source size]
  (if (css-transform? source)
    (let [function #"([a-zA-Z]+)\s*\(([^()]*)\)"
          values (map #(css-transform-function % size) (re-seq function source))]
      (when-not (and (str/blank? (str/replace source function "")) (seq values) (every? some? values))
        (throw (ex-info "unsupported SVG CSS transforms" {})))
      (transform (str/join " " values)))
    (transform source)))

(defn- resolve-transform-origin [source [l t w h]]
  (let [[a b z :as parts] (str/split (or source "0 0") #"\s+")
        vertical? #{"top" "bottom"}
        horizontal? #{"left" "right"}
        [x y] (cond
                (and (nil? b) (vertical? a)) ["center" a]
                (nil? b) [a "center"]
                (or (vertical? a) (and (= "center" a) (horizontal? b))) [b a]
                :else [a b])
        offset (fn [token size start end]
                 (length-in (cond (= start token) "0" (= end token) "100%" (= "center" token) "50%" :else token)
                            size))]
    (when (or (> (count parts) 3) (and z (not (zero? (length-in z 1)))))
      (throw (ex-info "unsupported SVG transform origins" {})))
    [(+ l (offset x w "left" "right")) (+ t (offset y h "top" "bottom"))]))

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

(defn- path-segment [segment x y]
  (let [[command & coords] (array-seq segment)
        [a b c d] coords]
    (when-not (every? js/Number.isFinite coords)
      (throw (ex-info "malformed SVG paths" {})))
    (case command
      "M" [:move coords]
      "L" [:line coords]
      "H" [:line [a y]]
      "V" [:line [x a]]
      "C" [:cubic (partition 2 coords)]
      "Q" (let [control [a b] target [c d]
                toward (fn [point] (v/translate point (v/scale (v/displacement point control) (/ 2 3))))]
            [:cubic [(toward [x y]) (toward target) target]])
      "Z" [:close])))

(defn- marked-arc [segment x y]
  (let [path (.unarc (svgpath (str "M" x " " y "A" (str/join " " (rest (array-seq segment))))))
        steps (volatile! [])]
    (.iterate path (fn [part index x y]
                     (when (pos? index) (vswap! steps conj (path-segment part x y)))
                     nil))
    ;; Approximation cubics inside the same SVG arc do not create vertices.
    (conj (mapv #(with-meta % {:arc-interior? true}) (pop @steps)) (peek @steps))))

(defn path-segments [data & [marked?]]
  (when (seq data)
    (let [path (svgpath data)
          result (volatile! [])]
      (when (seq (.-err path)) (throw (ex-info "malformed SVG paths" {})))
      (let [path (-> path .abs .unshort)]
        (.iterate (if marked? path (.unarc path))
                (fn [segment _ x y]
                  (if (and marked? (= "A" (aget segment 0)))
                    (vswap! result into (marked-arc segment x y))
                    (vswap! result conj (path-segment segment x y)))
                  nil)))
      @result)))

(defn path-bounds [matrix segments]
  (let [project #(project matrix %)
        {:keys [points]}
        (reduce (fn [{:keys [current start] :as state} [command data]]
                  (case command
                    :move (assoc state :current data :start data)
                    :line (-> state (assoc :current data) (update :points into (map project [current data])))
                    :cubic (-> state (assoc :current (last data))
                               (update :points into (curves/bounds-points [(mapv project (cons current data))])))
                    :close (assoc state :current start)))
                {:points []} segments)]
    (when (seq points) (v/points-box points))))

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

(defn- geometry [tag attrs [width height] marked?]
  (let [x #(length-in (attrs %) width) y #(length-in (attrs %) height)
        path #(path-segments % marked?)]
    (case tag
      :path (path (:d attrs))
      :line [[:move [(x :x1) (y :y1)]] [:line [(x :x2) (y :y2)]]]
      (:polyline :polygon)
      (when-let [points (seq (partition 2 (numbers (:points attrs))))]
        (cond-> (into [[:move (first points)]] (map (fn [point] [:line point])) (rest points))
          (= tag :polygon) (conj [:close])))
      :rect (path (rectangle-path (x :x) (y :y) (x :width) (y :height)
                                  (x (if (:rx attrs) :rx :ry)) (y (if (:ry attrs) :ry :rx))))
      :ellipse (path (ellipse-path (x :cx) (y :cy) (x :rx) (y :ry)))
      :circle (let [r (length-in (:r attrs) (/ (v/len [width height]) (js/Math.sqrt 2)))]
                (path (ellipse-path (x :cx) (y :cy) r r))))))

(defn graphic-bounds [tag attrs viewport]
  (when (#{:path :line :polygon :polyline :rect :ellipse :circle} tag)
    (when-let [segments (seq (geometry tag attrs viewport false))]
      (path-bounds identity-matrix segments))))

(def inherited-style
  [:color :fill :fill-opacity :fill-rule :clip-rule :stroke :stroke-opacity :stroke-width
   :stroke-dasharray :stroke-dashoffset :stroke-linecap :stroke-linejoin :stroke-miterlimit :paint-order
   :marker-start :marker-mid :marker-end :color-interpolation-filters
   :font-family :font-size :font-weight :font-style :text-anchor :text-decoration :dominant-baseline
   :visibility :xml-space])

(def default-text-style {:font-size 16 :font-family "Arial, sans-serif"})

(def ^:private default-style
  (merge {:color "#000000" :fill "#000000" :stroke-width 1} default-text-style))

(defn- inherit [style attrs]
  (merge style (into {} (remove (fn [[_ value]] (= value "inherit"))) (select-keys attrs inherited-style))))

(defn- alpha [value]
  (if (nil? value) 1 (min 1 (max 0 (length-in value 1)))))

(defn- paint-owner [context key]
  (let [parent-key (case (some-> (get-in context [:style key]) str/lower-case)
                     "context-fill" :fill
                     "context-stroke" :stroke
                     nil)]
    (if parent-key
      (when-let [parent (:context-paint context)]
        (recur parent parent-key))
      [context key])))

(defn- paint-source [[owner key]]
  (let [source (get-in owner [:style key])]
    (if (= "currentcolor" (some-> source str/lower-case))
      (get-in owner [:style :color])
      source)))

(defn- rgb-channels [^js paint]
  (let [rgb (.toRgb paint)]
    [(aget rgb "r") (aget rgb "g") (aget rgb "b")]))

(defn- paint-colour [source opacity warn!]
  (when (and source (not= "none" source) (pos? opacity))
    (let [paint (colour/colord source)
          opacity (* opacity (.alpha paint))]
      (cond
        (str/starts-with? source "url(") (do (warn! "SVG gradients or patterns") nil)
        (not (.isValid paint)) (do (warn! "unsupported SVG colours") nil)
        (= opacity 1) (.toHex paint)
        (pos? opacity) {:rgb (rgb-channels paint) :opacity opacity}))))

(def ^:private gradient-attributes
  [:gradientUnits :gradientTransform :spreadMethod :x1 :y1 :x2 :y2 :cx :cy :r :fx :fy :fr])

(defn- gradient-style [style attrs]
  (merge style (into {} (remove (comp #{"inherit"} val))
                         (select-keys attrs [:color :color-interpolation :stop-color :stop-opacity]))))

(defn gradient-definition [ids id visiting]
  (when (visiting id) (throw (ex-info "circular SVG gradient references" {})))
  (when-let [{:keys [node style]} (ids id)]
    (let [[tag attrs children] (node-parts node)]
      (when (#{:linearGradient :radialGradient} tag)
        (let [parent (some-> (or (:href attrs) (:xlink-href attrs)) (subs 1))
              template (when parent (gradient-definition ids parent (conj visiting id)))
              own-stops (filterv (comp #{:stop} first) children)]
          {:tag tag
           :interpolation (:color-interpolation style "sRGB")
           :attrs (merge (:attrs template) (select-keys attrs gradient-attributes))
           :stops (if (seq own-stops) (mapv #(vector % style) own-stops) (:stops template))})))))

(defn- gradient-stops [stops opacity]
  (reduce (fn [result [[_ attrs] style]]
            (let [style (gradient-style style attrs)
                  source (get style :stop-color "#000000")
                  source (if (= "currentcolor" (str/lower-case source)) (:color style "#000000") source)
                  paint (colour/colord source)
                  [previous-offset] (peek result)
                  offset (min 1 (max (or previous-offset 0) (length-in (:offset attrs) 1)))
                  alpha (* opacity (.alpha paint) (alpha (:stop-opacity style)))]
              (when-not (.isValid paint)
                (throw (ex-info "unsupported SVG gradient stop colours" {})))
              (conj result [offset (rgb-channels paint) alpha])))
          [] stops))

(defn- gradient-paint-stops [stops]
  ;; Coincident stops can switch opacity while leaving a vector edge.
  (if (or (some (fn [[_ _ opacity]] (< 0 opacity 1)) stops)
          (some (fn [[[a _ x] [b _ y]]] (and (< a b) (not= x y))) (partition 2 1 stops)))
    {:alpha-stops stops}
    {:stops (mapv (fn [[offset rgb opacity]] [offset (when (= opacity 1) rgb)]) stops)}))

(defn- radial-circles [attrs [width height]]
  (let [diagonal (/ (v/len [width height]) (js/Math.sqrt 2))
        x (:cx attrs "50%") y (:cy attrs "50%")
        from [(length-in (:fx attrs x) width) (length-in (:fy attrs y) height)]
        to [(length-in x width) (length-in y height)]
        start (length-in (:fr attrs "0%") diagonal)
        end (length-in (:r attrs "50%") diagonal)]
    (when (or (neg? start) (neg? end))
      (throw (ex-info "negative SVG radial gradient radii" {})))
    (when (and (pos? end) (> (+ (v/distance from to) start) (+ end (* end 1e-10))))
      (throw (ex-info "SVG radial gradients with focal circles outside the outer circle" {})))
    [[from start] [to end]]))

(defn- gradient-geometry [{:keys [tag attrs]} viewport paint-box]
  (let [object-space? (not= "userSpaceOnUse" (:gradientUnits attrs))
        [w h :as space] (if object-space? [1 1] viewport)
        geometry (if (= tag :radialGradient)
                   {:circles (radial-circles attrs space)}
                   {:axis [[(length-in (:x1 attrs "0%") w) (length-in (:y1 attrs "0%") h)]
                           [(length-in (:x2 attrs "100%") w) (length-in (:y2 attrs "0%") h)]]})
        gradient-transform (transform (:gradientTransform attrs))
        matrix (if object-space?
                 (let [[l t r b] (force paint-box)]
                   (when (and l (< l r) (< t b))
                     (multiply [(- r l) 0 0 (- b t) l t] gradient-transform)))
                 gradient-transform)]
    (when matrix
      (if (inverse matrix)
        (assoc geometry :matrix matrix)
        (throw (ex-info "singular SVG gradient transforms" {}))))))

(defn- gradient-paint [{:keys [ids viewport paint-box]} id opacity]
  (let [{:keys [tag attrs stops interpolation] :as definition} (gradient-definition ids id #{})
        spread (:spreadMethod attrs "pad")]
    (when-not (and tag (#{"pad" "repeat" "reflect"} spread) (#{"sRGB" "linearRGB" "auto"} interpolation))
      (throw (ex-info "unsupported SVG gradient settings" {})))
    (when-let [geometry (gradient-geometry definition viewport paint-box)]
      (merge geometry {:spread spread :interpolation interpolation}
             (gradient-paint-stops (gradient-stops stops (min 1 opacity)))))))

(defn srgb->linear [channel]
  (let [value (/ channel 255)]
    (if (<= value 0.04045)
      (/ value 12.92)
      (js/Math.pow (/ (+ value 0.055) 1.055) 2.4))))

(defn linear->srgb [value]
  (* 255 (if (<= value 0.0031308)
           (* 12.92 value)
           (- (* 1.055 (js/Math.pow value (/ 1 2.4))) 0.055))))

(defn- linear-parameter [matrix [start end]]
  (let [direction (v/displacement start end)
        length (v/len-squared direction)]
    (when (pos? length)
      (let [[a b c d e f] (inverse matrix)
            [dx dy] (v/scale direction (/ 1 length))]
        [[(+ (* a dx) (* b dy)) (+ (* c dx) (* d dy))]
         (v/inner-product (v/displacement start [e f]) [dx dy])]))))

(defn linear-axis-in-user-space [definition viewport bounds]
  (when-let [{:keys [matrix axis]} (gradient-geometry definition viewport bounds)]
    (let [start (project matrix (first axis))]
      ;; The inverse transpose preserves the level lines under shear or nonuniform scaling.
      (if-let [[normal] (linear-parameter matrix axis)]
        [start (v/translate start (v/scale normal (/ 1 (v/len-squared normal))))]
        [start start]))))

(defn- gradient-parameter [{:keys [matrix axis circles spread]}]
  (if axis
    (if-let [[[tx ty] origin] (linear-parameter matrix axis)]
      (fn [x y] (+ (* tx x) (* ty y) origin))
      :last)
    (let [[a b c d e f] (inverse matrix)
          [[[sx sy :as start] r0] [end r1]] circles
          [dx dy :as direction] (v/displacement start end)
          growth (- r1 r0)
          quadratic (- (* growth growth) (v/len-squared direction))]
        (cond
          (zero? r1) :last
          (= (first circles) (peek circles)) nil
          (and (not= spread "pad") (not (pos? quadratic)))
          (throw (ex-info "SVG repeating radial gradients with tangent focal circles" {}))
          :else
          (fn [x y]
            (let [px (- (+ (* a x) (* c y) e) sx)
                  py (- (+ (* b x) (* d y) f) sy)
                  linear (+ (* px dx) (* py dy) (* r0 growth))
                  constant (- (+ (* px px) (* py py)) (* r0 r0))]
              ;; Solve for the expanding circle that passes through the sample.
              (cond
                (and (= spread "pad") (neg? constant)) js/-Infinity
                (zero? constant) 0
                (pos? quadratic) (let [root (js/Math.sqrt (max 0 (+ (* linear linear) (* quadratic constant))))]
                                   (if (pos? linear) (/ constant (+ root linear)) (/ (- root linear) quadratic)))
                (pos? linear) (/ constant (* 2 linear))
                :else js/Infinity)))))))

(defn- upper-stop [stops offset]
  (loop [left 0 right (count stops)]
    (if (= left right) left
      (let [middle (quot (+ left right) 2)]
        (if (<= (first (stops middle)) offset)
          (recur (inc middle) right)
          (recur left middle))))))

(defn gradient-sample
  "Return a page-space sampler whose result is an RGB triplet and separate opacity."
  [{:keys [alpha-stops interpolation spread] :as gradient}]
  (when-let [parameter (gradient-parameter gradient)]
    (if (or (= :last parameter) (= 1 (count alpha-stops))) (constantly (subvec (peek alpha-stops) 1))
      (let [linear? (= "linearRGB" interpolation)
            stops (if linear?
                    (mapv (fn [[offset rgb opacity]] [offset (mapv srgb->linear rgb) opacity]) alpha-stops)
                    alpha-stops)
            wrap (case spread
                   "repeat" #(mod % 1)
                   "reflect" #(- 1 (abs (- 1 (mod % 2))))
                   identity)]
        (fn [x y]
          (let [offset (wrap (parameter x y))
                index (upper-stop stops offset)
                last-index (dec (count stops))
                [u from opacity-from] (stops (max 0 (dec index)))
                [v to opacity-to] (stops (min index last-index))
                fraction (if (= u v) 0 (/ (- offset u) (- v u)))
                interpolate #(+ %1 (* fraction (- %2 %1)))
                rgb (mapv interpolate from to)]
            ;; Interpolate unassociated colours and premultiply only for the EMF bitmap.
            [(if linear? (mapv linear->srgb rgb) rgb) (interpolate opacity-from opacity-to)]))))))

(declare child-items with-clip)

(def ^:private pattern-attributes
  [:x :y :width :height :viewBox :preserveAspectRatio :patternUnits :patternContentUnits :patternTransform
   :overflow :clip-path :opacity])

(defn- pattern-definition [ids id visiting]
  (when (visiting id) (throw (ex-info "circular SVG pattern references" {})))
  (let [{:keys [node style]} (ids id)
        [tag attrs children] (node-parts node)]
    (when-not (= tag :pattern) (throw (ex-info "missing SVG pattern definitions" {})))
    (let [parent (some-> (or (:href attrs) (:xlink-href attrs)) (subs 1))
          template (when parent (pattern-definition ids parent (conj visiting id)))
          own-content (filterv vector? children)]
      (assoc (if (seq own-content) {:items own-content :style style} template)
             :attrs (merge (:attrs template) (select-keys attrs pattern-attributes))))))

(defn view-box [attrs]
  (when-let [box (numbers (:viewBox attrs))]
    (when-not (and (= 4 (count box)) (every? js/Number.isFinite box) (every? pos? (drop 2 box)))
      (throw (ex-info "invalid SVG viewports" {})))
    box))

(defn- pattern-paint [{:keys [ids viewport pattern-stack warn! paint-box] :as context} id opacity]
  (when (pattern-stack id) (throw (ex-info "circular SVG pattern references" {})))
  (let [{:keys [attrs items style]} (pattern-definition ids id #{})
        relative-tile? (not= "userSpaceOnUse" (:patternUnits attrs))
        box (view-box attrs)
        relative-content? (and (nil? box) (= "objectBoundingBox" (:patternContentUnits attrs)))
        [l t r b] (when (or relative-tile? relative-content?) (force paint-box))
        [bw bh] (when l [(- r l) (- b t)])
        dimensions (if relative-tile? [1 1] viewport)
        [width height :as size] (mapv length-in ((juxt :width :height) attrs) dimensions)
        [x y] (mapv length-in ((juxt :x :y) attrs) dimensions)]
    (when (and (pos? width) (pos? height) (seq items) (pos? (alpha (:opacity attrs)))
               (or (not (or relative-tile? relative-content?)) (and bw (pos? bw) (pos? bh))))
      (when (or (< opacity 1) (< (alpha (:opacity attrs)) 1)) (warn! "partial SVG pattern opacity"))
      (when (= "visible" (:overflow attrs)) (warn! "SVG patterns with visible overflow"))
      (let [[sx sy] (if relative-tile? [bw bh] [1 1])
            to-user (if relative-tile? [sx 0 0 sy l t] identity-matrix)
            matrix (multiply (multiply to-user (transform (:patternTransform attrs))) (translation x y))
            content-scale (cond box (viewport-map [(* width sx) (* height sy)] box (:preserveAspectRatio attrs))
                                relative-content? [bw 0 0 bh 0 0]
                                :else identity-matrix)
            content (assoc context :style (merge default-style style) :pattern-stack (conj pattern-stack id)
                           :matrix (multiply [(/ 1 sx) 0 0 (/ 1 sy) 0 0] content-scale)
                           :viewport (cond box (subvec box 2) relative-content? [1 1] :else viewport))]
        (when-not (inverse matrix) (throw (ex-info "singular SVG pattern transforms" {})))
        {:matrix matrix :size size :items (with-clip content (:clip-path attrs) #(child-items % items))}))))

(defn- paint-in-frame [origin destination paint]
  (when paint
    (if (identical? origin destination)
      paint
      (when-let [local (inverse (:matrix destination))]
        ;; Keep the host's paint fixed on the page as the marker rotates or scales.
        (let [to-local (multiply local (:matrix origin))]
          (update paint :matrix #(multiply to-local %)))))))

(defn- path-paint [{:keys [style warn!] :as context} key]
  (let [[owner :as reference] (paint-owner context key)
        source (paint-source reference)
        [_ id] (some->> source (re-matches #"url\(#([^)]+)\)"))
        opacity (alpha (style ({:fill :fill-opacity :stroke :stroke-opacity} key)))]
    (if (and id (pos? opacity))
      (try
        (let [pattern? (= :pattern (first (get-in owner [:ids id :node])))
              paint (if pattern?
                      (pattern-paint owner id opacity)
                      (gradient-paint owner id opacity))]
          (when-let [local (paint-in-frame owner context paint)]
            {(keyword (str (name key) (if pattern? "-pattern" "-gradient"))) local}))
        (catch cljs.core.ExceptionInfo error
          (warn! (ex-message error))
          nil))
      (when-let [colour (paint-colour source opacity warn!)] {key colour}))))

(defn- stroke-scale [viewport]
  (/ (v/len viewport) (js/Math.sqrt 2)))

(defn- stroke-style [{:keys [style viewport warn!]} attrs stroke width]
  (let [scale (stroke-scale viewport)
        dash (:stroke-dasharray style)
        dash (when (and stroke dash (not= dash "none"))
               (mapv #(length-in % scale) (str/split dash #"[\s,]+")))
        dash (when (and (some pos? dash) (every? #(<= 0 %) dash))
               (if (odd? (count dash)) (into dash dash) dash))
        path-length (when-let [length (:pathLength attrs)] (length-in length 1))]
    (when (and dash (= 0 path-length))
      (warn! "SVG dashes with a zero pathLength"))
    {:stroke-width width :stroke-linecap (:stroke-linecap style) :stroke-linejoin (:stroke-linejoin style)
     :stroke-miterlimit (length-in (:stroke-miterlimit style "4") 1)
     :stroke-dasharray dash :stroke-dashoffset (length-in (:stroke-dashoffset style) scale)
     :stroke-path-length path-length :fill-rule (:fill-rule style)
     :non-scaling-stroke? (and stroke (= "non-scaling-stroke" (:vector-effect attrs)))
     :stroke-first? (= "stroke" (first (filter #{"stroke" "fill"}
                                                (str/split (:paint-order style "normal") #"\s+"))))}))

(defn- path-style [{:keys [style viewport] :as context} attrs]
  (let [width (length-in (:stroke-width style) (stroke-scale viewport))
        stroke (when (pos? width) (path-paint context :stroke))]
    (merge (path-paint context :fill) stroke (stroke-style context attrs stroke width))))

(def ^:private fill-paints [:fill :fill-gradient :fill-pattern])
(def ^:private stroke-paints [:stroke :stroke-gradient :stroke-pattern])
(def ^:private paints (into fill-paints stroke-paints))

(defn- text-position [[x y] {:keys [viewport]} attrs]
  (let [[w h] viewport]
    [(+ (if-some [value (:x attrs)] (length-in value w) x) (length-in (:dx attrs) w))
     (+ (if-some [value (:y attrs)] (length-in value h) y) (length-in (:dy attrs) h))]))

(defn font-settings [{:keys [font-family font-weight font-style]}]
  {:family (-> (str/split font-family #",\s*") first (str/replace #"^['\"]|['\"]$" ""))
   :bold? (boolean (#{"bold" "600" "700" "800" "900"} font-weight))
   :italic? (boolean (#{"italic" "oblique"} font-style))})

(defn measure-text [{:keys [font-size text-decoration dominant-baseline] :as style} text]
  (let [{:keys [family bold? italic?]} (font-settings style)
        font (str family (when bold? " Bold") (when italic? " Italic"))
        style {:font font :font-size font-size}
        {:keys [units ascent descent glyphs]} (:metrics (typography/font style {}))
        scale (/ font-size units)
        offset (case dominant-baseline
                 "central" (/ (+ ascent descent) 2)
                 "middle" (/ (get-in glyphs [120 4]) 2) ;; The top of the lowercase x.
                 "text-before-edge" ascent
                 "text-after-edge" descent
                 0)
        face (if (= text-decoration "underline") 4 0)]
    (assoc (typography/measure-run style {:text text :face face})
           :baseline-offset (* offset scale)
           :cell [(* (- ascent) scale) (* (- descent) scale)])))

(defn- text-commands [{:keys [style matrix warn! measure-text measure? clip-shape?] :as context} attrs children start chunk]
  (let [style (inherit style attrs)
        context (assoc context :style style)
        opacity (alpha (:opacity attrs))
        size (length-in (:font-size style) (get-in context [:viewport 1]))
        visible? (and (pos? size)
                      (or measure? (and (or clip-shape? (pos? opacity))
                                        (not (#{"hidden" "collapse"} (:visibility style))))))
        settings (assoc style :font-size size)
        start (text-position start context attrs)
        chunk (if (some attrs [:x :y]) (js-obj) chunk)]
    (when (or (some attrs [:rotate :textLength :lengthAdjust :letter-spacing :word-spacing :baseline-shift])
              (not (contains? #{nil "auto" "alphabetic" "central" "middle" "text-before-edge" "text-after-edge"}
                              (:dominant-baseline style))))
      (warn! "some SVG text positioning"))
    (when (and (not (or measure? clip-shape?)) (< 0 opacity 1))
      (warn! "partial SVG opacity"))
    (reduce (fn [{:keys [position items chunk] :as state} child]
              (if (string? child)
                (let [text (if (= "preserve" (:xml-space style))
                             (str/replace child #"[\r\n\t]" " ")
                             (str/replace child #"\s+" " "))]
                  (if (or (empty? text) (and (str/blank? text) (> (count children) 1)))
                    state
                    (let [[x y] position
                          {:keys [width cell box baseline-offset] :or {baseline-offset 0}} (measure-text settings text)]
                      {:position [(+ x width) y] :chunk chunk
                       :items (conj items {:kind :text :matrix matrix :text text :width width :cell cell :chunk chunk
                                          :ink-box box :attrs attrs
                                          :style (assoc settings :x x :y (+ y baseline-offset)) :visible? visible?})})))
                (let [[tag attrs children] (node-parts child)]
                  (if (and (= :tspan tag) (not= "none" (:display attrs)))
                    (let [subspan (text-commands context attrs children position chunk)]
                      (update subspan :items #(into items %)))
                    state))))
            {:position start :items [] :chunk chunk} children)))

(defn- text-cell-box [{:keys [style width cell]}]
  (let [{:keys [x y]} style [top bottom] cell]
    [x (+ y top) (+ x width) (+ y bottom)]))

(defn- anchor-text [items]
  (into []
        (mapcat (fn [[first-run :as runs]]
                  (let [last-run (last runs)
                        width (- (+ (get-in last-run [:style :x]) (:width last-run)) (get-in first-run [:style :x]))
                        shift (case (get-in first-run [:style :text-anchor]) "middle" (/ width 2) "end" width 0)]
                    (for [run runs]
                      (-> run (dissoc :chunk) (update :style #(-> % (dissoc :text-anchor) (update :x - shift))))))))
        (partition-by :chunk items)))

(defn- text-items [{:keys [measure? clip-shape?] :as context} attrs children]
  (let [runs (anchor-text (:items (text-commands context attrs children [0 0] (js-obj))))
        ;; Object-relative paint uses the entire text element's glyph cells, including sibling spans.
        paint-box (delay (let [cells (filter #(pos? (get-in % [:style :font-size])) runs)]
                           (when (seq cells)
                             (v/points-box (mapcat (comp v/box-corners text-cell-box) cells)))))
        context (assoc context :paint-box paint-box)]
    (into []
          (keep (fn [{:keys [visible? style attrs] :as run}]
                  (when visible?
                    (let [run (dissoc run :visible? :attrs)]
                      (cond
                        measure? run
                        clip-shape? (assoc run :rule (:clip-rule style)
                                                :style (dissoc style :text-decoration))
                        :else
                        (let [paint (path-style (assoc context :style style) attrs)]
                          (when (some paint paints)
                            (assoc run :style (merge (dissoc style :fill :stroke) paint)))))))))
          runs)))

(declare walk with-clip with-paint-boundaries)

(defn- opacity-items [items opacity]
  (when (and (pos? opacity) (seq items))
    (if (= 1 opacity) items
      [{:kind :opacity-group :opacity opacity :items items}])))

(defn- child-items [context children]
  (into [] (mapcat #(walk context %)) children))

(defn- viewport-clip [matrix width height items]
  [{:kind :clip
    :paths [{:kind :path :matrix matrix :segments (path-segments (rectangle-path 0 0 width height 0 0))}]
    :items items}])

(defn- marker-angle [orient {:keys [angle property]}]
  (case orient
    "auto" angle
    "auto-start-reverse" (if (= property :marker-start) (+ angle js/Math.PI) angle)
    (if-let [[_ value unit] (re-matches #"([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)(deg|rad|grad|turn)?" orient)]
      (* (js/Number value) (case unit "rad" 1 "grad" (/ js/Math.PI 200) "turn" (* 2 js/Math.PI) (/ js/Math.PI 180)))
      (throw (ex-info "unsupported SVG marker orientations" {})))))

(defn- reference-coordinate [value origin extent]
  (let [value (get {"left" "0%" "top" "0%" "center" "50%" "right" "100%" "bottom" "100%"} value value)]
    (+ (if (and (string? value) (str/ends-with? value "%")) origin 0)
       (length-in value extent))))

(defn resolve-marker-reference [attrs]
  ;; Numeric references keep the marker anchor independent of the browser's
  ;; percentage basis. The authored SVG remains available for editing.
  (if-let [[x y width height] (view-box attrs)]
    (cond-> attrs
      (:refX attrs) (update :refX reference-coordinate x width)
      (:refY attrs) (update :refY reference-coordinate y height))
    attrs))

(defn- marker-items [{:keys [ids visiting viewport matrix warn!] :as context}
                     stroke-width {:keys [point property] :as vertex}]
  (when-let [[_ id] (some->> (get-in context [:style property]) (re-matches #"url\(#([^)]+)\)"))]
    (let [{:keys [node style]} (ids id)
          [tag attrs children] (node-parts node)]
      (cond
        (visiting id) (do (warn! "circular SVG marker references") nil)
        (= tag :marker)
        (try
          (let [[w h] (mapv length-in [(:markerWidth attrs 3) (:markerHeight attrs 3)] viewport)
                scale (if (= "userSpaceOnUse" (:markerUnits attrs)) 1 stroke-width)]
            (when (and (pos? w) (pos? h) (pos? scale))
              (let [[l t vw vh :as box] (or (view-box attrs) [0 0 w h])
                    mapped (if (:viewBox attrs) (viewport-map [w h] box (:preserveAspectRatio attrs)) identity-matrix)
                    reference (project mapped [(reference-coordinate (:refX attrs) l vw)
                                               (reference-coordinate (:refY attrs) t vh)])
                    angle (marker-angle (:orient attrs "0") vertex)
                    c (* scale (js/Math.cos angle)) s (* scale (js/Math.sin angle))
                    local (multiply (multiply matrix (into [c s (- s) c] point))
                                    (apply translation (v/invert reference)))
                    content (assoc context :matrix (multiply local mapped) :viewport [vw vh]
                                   :style (merge default-style style) :visiting (conj visiting id)
                                   :context-paint context)
                    items (with-clip content (:clip-path attrs) #(child-items % children))]
                (opacity-items (if (or (empty? items) (= "visible" (:overflow attrs)))
                                 items
                                 (viewport-clip local w h items))
                               (alpha (:opacity attrs))))))
          (catch cljs.core.ExceptionInfo error
            (warn! (ex-message error))
            nil))))))

(defn- svg-viewport [{[pw ph] :viewport :keys [matrix measure?] :as context} attrs children]
  (let [x (length-in (:x attrs) pw) y (length-in (:y attrs) ph)
        w (length-in (:width attrs pw) pw) h (length-in (:height attrs ph) ph)
        box (view-box attrs)
        local (multiply matrix (translation x y))]
    (when (and (pos? w) (pos? h))
      (let [view-context (if box
                           (assoc context :viewport (subvec box 2)
                                  :matrix (multiply local (viewport-map [w h] box (:preserveAspectRatio attrs))))
                           (assoc context :viewport [w h] :matrix local))
            items (with-paint-boundaries view-context attrs #(child-items % children))]
        (if (or measure? (empty? items) (= "visible" (:overflow attrs)))
          items
          (viewport-clip local w h items))))))

(defn image-item [{[vw vh] :viewport :keys [matrix measure?]} attrs]
  (let [x (length-in (:x attrs) vw) y (length-in (:y attrs) vh)
        w (length-in (:width attrs) vw) h (length-in (:height attrs) vh)
        source (or (:xlink-href attrs) (:href attrs))]
    (when (and source (pos? w) (pos? h))
      (let [local (multiply matrix (translation x y))
            aspect (:preserveAspectRatio attrs)
            items [{:kind :image :source source :matrix local :size [w h] :aspect aspect
                    :opacity (min 1 (alpha (:opacity attrs)))}]]
        (if (and (not measure?) (some-> aspect (str/ends-with? "slice")))
          (viewport-clip local w h items)
          items)))))

(defn- geometry-box [items & [stroke-box]]
  (let [points (mapcat (fn [{:keys [kind matrix segments size stroke-bounds] :as item}]
                         (concat
                           (case kind
                             :path (some-> (path-bounds matrix segments) v/box-corners)
                             :image (let [[w h] size] (map #(project matrix %) (v/box-corners [0 0 w h])))
                             :text (map #(project matrix %) (v/box-corners (text-cell-box item))))
                           (when (and stroke-box stroke-bounds)
                             (some-> (stroke-box (assoc item :style stroke-bounds)) v/box-corners))))
                       items)]
    (when (seq points) (v/points-box points))))

(defn- bounding-box-matrix [context render]
  ;; Measure in the clipped element's own space before applying its clip or paint.
  (when-let [[l t r b] (geometry-box (render (assoc context :measure? true :matrix identity-matrix)))]
    (when (and (< l r) (< t b))
      [(- r l) 0 0 (- b t) l t])))

(defn- with-clip [{:keys [ids matrix measure? clip-stack warn!] :as context} source render]
  (let [items (render context)
        [_ id] (when (and (seq items) (not measure?)) (some->> source (re-matches #"url\(#([^)]+)\)")))]
    (cond
      (nil? id) items
      (clip-stack id) (warn! "circular SVG clip references")
      :else
      (let [{:keys [node style]} (ids id)
            [tag attrs children] (some-> node node-parts)
            relative? (= "objectBoundingBox" (:clipPathUnits attrs))
            transformed (multiply matrix (transform (:transform attrs)))
            local (if relative?
                    (some->> (bounding-box-matrix context render) (multiply transformed))
                    transformed)]
        (when-not (= tag :clipPath) (throw (ex-info "unsupported SVG clipping geometry" {})))
        (when local
          (let [clip-context (assoc context :matrix local :style (merge default-style style)
                                    :clip-shape? true :clip-stack (conj clip-stack id))
                paths (with-clip clip-context (:clip-path attrs) #(child-items % children))]
            (when (seq paths) [{:kind :clip :paths paths :items items}])))))))

(defn- effect-area [matrix [width height] attrs]
  (let [x (length-in (:x attrs "-10%") width)
        y (length-in (:y attrs "-10%") height)
        w (length-in (:width attrs "120%") width)
        h (length-in (:height attrs "120%") height)]
    (when-let [rectangle (rectangle-path x y w h 0 0)]
      {:kind :path :matrix matrix :segments (path-segments rectangle)})))

(defn- with-mask [{:keys [ids matrix viewport measure? clip-shape? mask-stack] :as context} source render]
  (let [items (render context)
        [_ id] (when (and (seq items) (not (or measure? clip-shape?)))
                 (some->> source (re-matches #"url\(#([^)]+)\)")))]
    (cond
      (nil? id) items
      (mask-stack id) (throw (ex-info "circular SVG mask references" {}))
      :else
      (let [{:keys [node style]} (ids id)
            [tag attrs children] (some-> node node-parts)
            extent-relative? (not= "userSpaceOnUse" (:maskUnits attrs))
            content-relative? (= "objectBoundingBox" (:maskContentUnits attrs))
            bounds (when (or extent-relative? content-relative?)
                     (some->> (bounding-box-matrix context render) (multiply matrix)))
            extent-matrix (if extent-relative? bounds matrix)
            content-matrix (if content-relative? bounds matrix)
            opacity (alpha (:opacity attrs))]
        (when-not (= tag :mask) (throw (ex-info "missing SVG mask" {})))
        (when (and extent-matrix content-matrix (pos? opacity))
          (when-let [area (effect-area extent-matrix (if extent-relative? [1 1] viewport) attrs)]
            (when (< opacity 1)
              (throw (ex-info "partial SVG mask opacity" {})))
            (let [mask-context (assoc context :matrix content-matrix
                                      :viewport (if content-relative? [1 1] viewport)
                                      :style (merge default-style style)
                                      :mask-stack (conj mask-stack id)
                                      :warn! #(throw (ex-info % {})))
                  content (try
                            (with-clip mask-context (:clip-path attrs) #(child-items % children))
                            (catch cljs.core.ExceptionInfo error
                              (throw (ex-info (str "SVG mask paint: " (ex-message error)) {}))))]
              (when (seq content)
                [{:kind :mask :area area :mask-items content
                  :type (if (= "alpha" (or (get-in attrs [:style :mask-type]) (:mask-type attrs))) :alpha :luminance)
                  :linear? (= "linearRGB" (:color-interpolation style))
                  :items items}]))))))))

(defn- takes-output? [consumer input producer previous?]
  (if-let [reference (consumer input)]
    (= reference (:result producer))
    previous?))

(defn- drop-shadow-operations [children]
  (let [steps (mapv node-parts (filter vector? children))
        tags (mapv first steps)
        names (keep (comp :result second) steps)]
    (when (and (= (count names) (count (set names)))
               (not-any? #{"SourceGraphic" "SourceAlpha"} names)
               (not-any? #(some (second %) [:x :y :width :height]) steps))
      (case tags
        [:feGaussianBlur :feOffset :feFlood :feComposite :feMerge]
        (let [[blur offset flood composite] (mapv second steps)
              merge-nodes (mapv node-parts (filter vector? (get-in steps [4 2])))
              [back front] (mapv second merge-nodes)]
          (when (and (contains? #{nil "SourceAlpha" "SourceGraphic"} (:in blur))
                     (takes-output? offset :in blur true)
                     (= "in" (:operator composite))
                     (takes-output? composite :in flood true)
                     (takes-output? composite :in2 offset false)
                     (= [:feMergeNode :feMergeNode] (mapv first merge-nodes))
                     (takes-output? back :in composite true)
                     (= "SourceGraphic" (:in front)))
            [blur offset flood]))

        [:feFlood :feComposite :feGaussianBlur :feOffset :feComposite]
        (let [[flood matte blur offset over] (mapv second steps)]
          (when (and (= "in" (:operator matte))
                     (takes-output? matte :in flood true)
                     (#{"SourceAlpha" "SourceGraphic"} (:in2 matte))
                     (takes-output? blur :in matte true)
                     (takes-output? offset :in blur true)
                     (contains? #{nil "over"} (:operator over))
                     (= "SourceGraphic" (:in over))
                     (takes-output? over :in2 offset false))
            [blur offset flood]))
        nil))))

(defn- blur-deviation [{:keys [stdDeviation edgeMode]}]
  (let [[sx sy :as values] (if (nil? stdDeviation) [0] (numbers stdDeviation))]
    (when (and (contains? #{nil "none"} edgeMode)
               (<= 1 (count values) 2) (every? #(and (js/Number.isFinite %) (<= 0 %)) values))
      [sx (or sy sx)])))

(defn- drop-shadow-parameters [[blur offset flood] color]
  (let [deviation (blur-deviation blur)
        delta (mapv #(if-let [value (offset %)] (unitless (str value)) 0) [:dx :dy])
        color (:color flood color)
        tint (:flood-color flood "#000000")
        tint (if (= "currentcolor" (str/lower-case tint)) (or color "#000000") tint)
        paint (colour/colord tint)]
    (when (and deviation (every? js/Number.isFinite delta) (.isValid paint))
      {:deviation deviation :offset delta :rgb (rgb-channels paint)
       :opacity (* (.alpha paint) (alpha (:flood-opacity flood)))})))

(defn- gaussian-blur-parameters [children style]
  (let [[[tag attrs] :as steps] (mapv node-parts (filter vector? children))]
    (when (and (= :feGaussianBlur tag) (= 1 (count steps))
               (contains? #{nil "SourceGraphic" "SourceAlpha"} (:in attrs))
               (not-any? attrs [:x :y :width :height]))
      (when-let [deviation (blur-deviation attrs)]
        {:kind :svg-blur :deviation deviation :offset [0 0]
         :source-alpha? (= "SourceAlpha" (:in attrs))
         :linear? (not= "sRGB" (:color-interpolation-filters (inherit style attrs)))}))))

(def ^:private identity-colour [[1 0 0 0 0] [0 1 0 0 0] [0 0 1 0 0] [0 0 0 1 0]])

(defn- hue-matrix [angle]
  (let [cosine (js/Math.cos angle)
        sine (js/Math.sin angle)]
    (conj (mapv (fn [diagonal extra]
                  (into (mapv (fn [weight identity shift]
                                (+ weight (* cosine (- identity weight)) (* sine shift)))
                              [0.213 0.715 0.072] diagonal extra)
                        [0 0]))
                [[1 0 0] [0 1 0] [0 0 1]]
                [[-0.213 -0.715 0.928] [0.143 0.140 -0.283] [-0.787 0.715 0.072]])
          (peek identity-colour))))

(defn- color-matrix-rows [{:keys [type values]}]
  (let [[amount :as values] (numbers values)
        angle (* (or amount 0) (/ js/Math.PI 180))]
    (when (every? js/Number.isFinite values)
      (case type
        (nil "matrix") (if (= 20 (count values)) (mapv vec (partition 5 values)) identity-colour)
        "saturate" (if (= 1 (count values))
                     (conj (mapv (fn [diagonal]
                                   (into (mapv #(+ (* (- 1 amount) %1) (* amount %2))
                                               [0.213 0.715 0.072] diagonal) [0 0]))
                               [[1 0 0] [0 1 0] [0 0 1]])
                           (peek identity-colour))
                     identity-colour)
        "hueRotate" (if (= 1 (count values)) (hue-matrix angle) identity-colour)
        "luminanceToAlpha" [[0 0 0 0 0] [0 0 0 0 0] [0 0 0 0 0] [0.2126 0.7152 0.0722 0 0]]
        nil))))

(def ^:private identity-transfer [:linear 1 0])

(defn- transfer-curve [{:keys [type tableValues slope intercept amplitude exponent offset]}]
  (case type
    "linear" [:linear (js/Number (or slope 1)) (js/Number (or intercept 0))]
    "gamma" [:gamma (js/Number (or amplitude 1)) (js/Number (or exponent 1)) (js/Number (or offset 0))]
    ("table" "discrete") (if-let [values (seq (numbers tableValues))]
                           [(keyword type) (vec values)]
                           identity-transfer)
    identity-transfer))

(defn transfer-channel [[kind p q r] value]
  (let [out (case kind
              :linear (+ (* p value) q)
              :gamma (+ (if (zero? p) 0 (* p (js/Math.pow value q))) r)
              :table (let [last-index (dec (count p))
                           position (* value last-index)
                           i (js/Math.floor position)
                           fraction (- position i)]
                       (+ (* (- 1 fraction) (p i)) (* fraction (p (min (inc i) last-index)))))
              :discrete (p (min (dec (count p)) (js/Math.floor (* value (count p))))))]
    (max 0 (min 1 out))))

(defn- transfer-functions [children]
  ;; The last function for each channel wins. Missing functions are identity.
  (let [curves (into {} (map (fn [[tag attrs]] [tag (transfer-curve attrs)])) (filter vector? children))
        ordered (mapv #(get curves % identity-transfer) [:feFuncR :feFuncG :feFuncB :feFuncA])]
    (if (every? #(= :linear (first %)) ordered)
      ;; A linear function is a diagonal colour matrix, so simple recolouring can stay vector.
      {:rows (mapv (fn [index [_ slope intercept]]
                     (assoc [0 0 0 0 intercept] index slope))
                   (range 4) ordered)}
      {:curves ordered})))

(defn- color-filter-parameters [children style]
  (let [[[tag attrs functions] :as steps] (mapv node-parts (filter vector? children))]
    (when (and (= 1 (count steps))
               (contains? #{nil "SourceGraphic" "SourceAlpha"} (:in attrs))
               (not-any? attrs [:x :y :width :height]))
      (when-let [{:keys [rows curves] :as transfer}
                 (case tag
                   :feColorMatrix (when-let [rows (color-matrix-rows attrs)] {:rows rows})
                   :feComponentTransfer (transfer-functions functions)
                   nil)]
        (let [alpha (peek (or rows curves))
              space (:color-interpolation-filters (inherit style attrs))]
          (assoc transfer :kind :svg-color-filter
                 :preserves-alpha? (= alpha (if rows (peek identity-colour) identity-transfer))
                 :paints-transparent? (pos? (if rows (peek alpha) (transfer-channel alpha 0)))
                 :source-alpha? (= "SourceAlpha" (:in attrs)) :linear? (not= "sRGB" space)))))))

(defn color-matrix-channel [[ar ag ab aa bias] r g b a]
  (max 0 (min 1 (+ (* ar r) (* ag g) (* ab b) (* aa a) bias))))

(defn- affine-srgb? [{:keys [rows preserves-alpha? linear?]}]
  ;; An unclamped affine RGB conversion commutes with source-over and sRGB interpolation.
  (and rows preserves-alpha? (not linear?)
       (every? (fn [[r g b a bias]]
                 (and (zero? a)
                      (<= -1e-12 (+ bias (min 0 r) (min 0 g) (min 0 b)))
                      (<= (+ bias (max 0 r) (max 0 g) (max 0 b)) (+ 1 1e-12))))
               (pop rows))))

(defn- recolor-items [items {:keys [rows source-alpha?] :as parameters}]
  (let [recolor (fn [[r g b]]
                  (let [[r g b] (if source-alpha? [0 0 0] [(/ r 255) (/ g 255) (/ b 255)])]
                    (mapv #(* 255 (color-matrix-channel % r g b 1)) (pop rows))))
        solid (fn [paint]
                (if (map? paint) (update paint :rgb recolor)
                  (let [[r g b] (recolor (rgb-channels (colour/colord paint)))]
                    (.toHex (colour/colord #js {:r r :g g :b b})))))
        gradient (fn [paint]
                   (let [key (if (:alpha-stops paint) :alpha-stops :stops)]
                     (update paint key #(mapv (fn [stop] (update stop 1 (fn [rgb] (some-> rgb recolor)))) %))))
        recolor-item (fn recolor-item [{:keys [kind style] :as item}]
                       (case kind
                         (:clip :opacity-group :mask) (update item :items #(mapv recolor-item %))
                         (:path :text)
                         (if (or (some style [:fill-pattern :stroke-pattern])
                                 (some #(= "linearRGB" (:interpolation (style %))) [:fill-gradient :stroke-gradient]))
                           (throw (ex-info "SVG paint requires compositing before colour conversion" {}))
                           (update item :style #(cond-> %
                                                 (:fill %) (update :fill solid)
                                                 (:stroke %) (update :stroke solid)
                                                 (:fill-gradient %) (update :fill-gradient gradient)
                                                 (:stroke-gradient %) (update :stroke-gradient gradient))))
                         (throw (ex-info "SVG source requires compositing before colour conversion" {}))))]
    (cond
      (and (= rows identity-colour) (not source-alpha?)) items
      (affine-srgb? parameters)
      (try (mapv recolor-item items) (catch cljs.core.ExceptionInfo _ nil)))))

(defn- with-filter [{:keys [ids matrix viewport measure? clip-shape? warn!] :as context} source render]
  (let [items (render context)
        [_ id] (when-not (or measure? clip-shape?)
                 (some->> source (re-matches #"url\(#([^)]+)\)")))]
    (if-not id items
      (let [{:keys [node style]} (ids id)
            [tag attrs children] (some-> node node-parts)
            extent-relative? (not= "userSpaceOnUse" (:filterUnits attrs))
            primitive-relative? (= "objectBoundingBox" (:primitiveUnits attrs))
            color-filter (when (= tag :filter) (color-filter-parameters children style))
            blur (when (and (= tag :filter) (seq items)) (gaussian-blur-parameters children style))
            shadow (when (and (= tag :filter) (seq items))
                     (some-> (drop-shadow-operations children) (drop-shadow-parameters (:color style))))]
        (if-not (or color-filter blur shadow)
          (do (when (seq items) (warn! "SVG filter effects")) items)
          (let [bounds (when (or extent-relative? (and (or blur shadow) primitive-relative?))
                         (some->> (bounding-box-matrix context render) (multiply matrix)))
                extent (if extent-relative? bounds matrix)
                primitive (if primitive-relative? bounds matrix)]
            (if (and extent (or color-filter primitive))
              (when-let [area (effect-area extent (if extent-relative? [1 1] viewport) attrs)]
                (cond
                  color-filter
                  (if-let [vectors (recolor-items items color-filter)]
                    [{:kind :clip :paths [area] :items vectors}]
                    [(assoc color-filter :items items :area area)])
                  blur
                  (if (or (:source-alpha? blur) (some pos? (:deviation blur)))
                    [(assoc blur :items items :area area :matrix primitive)]
                    [{:kind :clip :paths [area] :items items}])
                  :else
                  [{:kind :clip :paths [area]
                    :items (if (pos? (:opacity shadow))
                             (into [(assoc shadow :kind :svg-shadow :items items :area area :matrix primitive)] items)
                             items)}]))
              ;; A widthless or heightless object has no objectBoundingBox coordinate system.
              items)))))))

(defn- with-paint-boundaries [context attrs render]
  (with-mask context (:mask attrs)
             #(with-clip % (:clip-path attrs) (fn [local] (with-filter local (:filter attrs) render)))))

(def ^:private shapes #{:path :line :polygon :polyline :rect :ellipse :circle})
(def ^:private clip-shapes (conj shapes :text))

(defn- use-items [{:keys [ids visiting warn! clip-shape?] :as context} attrs]
  (let [id (some-> (or (:href attrs) (:xlink-href attrs)) (subs 1))
        target (:node (ids id))]
    (cond
      (or (nil? target) (visiting id)) (warn! "missing or circular SVG references")
      (and clip-shape? (not (clip-shapes (first target)))) (warn! "unsupported SVG clipping geometry")
      :else
      (let [[tag props children] (node-parts target)
            context (update context :visiting conj id)
            node (case tag
                   (:svg :symbol) (into [:svg (merge props (select-keys attrs [:width :height]))] children)
                   target)]
        (walk context node)))))

(defn- shape-items [{:keys [style matrix viewport measure? measure-stroke? clip-shape?] :as context} attrs segments marked?]
  (let [context (assoc context :paint-box (delay (path-bounds identity-matrix segments)))
        paint (when-not (or measure? clip-shape?) (path-style context attrs))
        path {:kind :path :matrix matrix :style paint :segments segments}
        painted? (and paint (some paint paints))
        symbols (when marked? (into [] (mapcat #(marker-items context (:stroke-width paint) %))
                                    (markers/vertices segments)))]
    (cond
      clip-shape? [(assoc path :rule (:clip-rule style))]
      measure? [(if-let [source (when measure-stroke? (:stroke style))]
                  (let [width (length-in (:stroke-width style) (stroke-scale viewport))]
                    (if (and (not= "none" source) (pos? width))
                      (assoc path :stroke-bounds (stroke-style (update context :style dissoc :stroke-dasharray :stroke-dashoffset)
                                                            (dissoc attrs :pathLength :vector-effect) true width))
                      path))
                  path)]
      (empty? symbols) (when painted? [path])
      (not painted?) symbols
      :else
      (let [layers ["fill" "stroke" "markers"]
            order (distinct (concat (filter (set layers) (str/split (:paint-order style "normal") #"\s+")) layers))]
        (if (= "markers" (last order))
          (into [path] symbols)
          (into [] (mapcat (fn [layer]
                             (case layer
                               "markers" symbols
                               "fill" (when (some paint fill-paints) [(update path :style #(apply dissoc % stroke-paints))])
                               "stroke" (when (some paint stroke-paints) [(update path :style #(apply dissoc % fill-paints))]))))
                order))))))

(defn- element-items [{:keys [viewport warn! measure? clip-shape?] :as context} tag attrs children]
  (cond
    (#{:defs :symbol :mask :clipPath :filter :marker :linearGradient :radialGradient :pattern} tag) nil
    (= :g tag) (child-items context children)
    (= :use tag) (use-items context attrs)
    (and clip-shape? (not (clip-shapes tag))) (warn! "unsupported SVG clipping geometry")
    (= :svg tag) (svg-viewport context attrs children)
    (= :text tag) (text-items context attrs children)
    (and (not measure?) (#{"hidden" "collapse"} (get-in context [:style :visibility]))) nil
    (= :image tag) (image-item context attrs)
    :else (let [marked? (and (#{:path :line :polygon :polyline} tag)
                            (not (or measure? clip-shape?))
                            (some #(when-let [value (get-in context [:style %])] (not= "none" value))
                                  markers/properties))]
            (when-let [segments (seq (geometry tag attrs viewport marked?))]
              (shape-items context attrs segments marked?)))))

(defn- transform-reference [{[w h] :viewport :keys [stroke-box] :as context} box-type render]
  (case box-type
    ("fill-box" "content-box" "stroke-box" "border-box")
    (let [stroke? (#{"stroke-box" "border-box"} box-type)
          options (assoc context :measure? true :measure-stroke? stroke? :matrix identity-matrix
                                 :capture-transform! nil :clip-shape? false)
          [l t r b] (or (geometry-box (render options) (when stroke? stroke-box)) [0 0 0 0])]
      [l t (- r l) (- b t)])
    ;; CSS percentages in SVG use the viewport dimensions, even with a nonzero viewBox minimum.
    [0 0 w h]))

(defn- element-transform [context attrs render]
  (let [{:keys [transform-origin transform-box]} (:style attrs)
        source (or (get-in attrs [:style :transform]) (:transform attrs))]
    (if (or (nil? source) (= "none" source) (not (or transform-origin transform-box (css-transform? source))))
      (transform source)
      (let [[_ _ w h :as box] (transform-reference context transform-box render)
            [x y] (resolve-transform-origin transform-origin box)]
        (-> (translation x y)
            (multiply (css-transform source [w h]))
            (multiply (translation (- x) (- y))))))))

(defn- walk [{[w h] :viewport :keys [matrix style warn! measure? clip-shape? capture-transform!] :as context} node]
  (when (vector? node)
    (let [[tag attrs children] (node-parts node)
          opacity (alpha (:opacity attrs))]
      (try
        (when (and (not= "none" (:display attrs)) (or measure? clip-shape? (pos? opacity)))
          (let [image-opacity? (and (= :image tag) (contains? #{nil "none"} (:filter attrs)))
                element-attrs (if (or (= :text tag) (and (= :image tag) (not image-opacity?)))
                                (dissoc attrs :opacity) attrs)
                render #(element-items % tag element-attrs children)
                context (assoc context :style (inherit style attrs))
                step (element-transform context attrs render)
                _ (when capture-transform! (capture-transform! node step))
                local (multiply matrix step)
                local (if (= :use tag)
                        (multiply local (translation (length-in (:x attrs) w) (length-in (:y attrs) h)))
                        local)
                context (assoc context :matrix local)
                items (if (= :svg tag) (render context)
                        (with-paint-boundaries context attrs render))]
            (if (or measure? clip-shape? image-opacity?) items
              (opacity-items items opacity))))
        (catch cljs.core.ExceptionInfo error
          (warn! (ex-message error)))))))

(defn- references [style node]
  (if (and (vector? node) (keyword? (first node)))
    (let [[_ attrs children] (node-parts node)
          style (gradient-style (inherit style attrs) attrs)]
      (concat (when-let [id (:id attrs)] [[id {:node node :style style}]])
              (mapcat #(references style %) children)))
    (when (sequential? node) (mapcat #(references style %) node))))

(defn reference-index [node]
  (into {} (references {} node)))

(defn scene [node warn! measure-text & [options]]
  (walk (merge {:matrix identity-matrix :viewport [300 150] :ids (reference-index node) :visiting #{} :clip-stack #{}
                :pattern-stack #{} :mask-stack #{}
                :warn! warn! :measure-text measure-text :style default-style}
               options)
        node))
