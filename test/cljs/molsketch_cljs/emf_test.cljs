(ns molsketch-cljs.emf-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.emf-bitmap :as emf-bitmap]
            [molsketch-cljs.formats.emf-clip :as emf-clip]
            [molsketch-cljs.stroke :as stroke]
            [molsketch-cljs.formats.emf-svg :as emf-svg]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-artwork :as raster]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.svg-markers :as markers]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.model-test :refer [ethanol]]
            ["fs" :as fs]))

(defn records [file]
  (let [view (js/DataView. (.-buffer file))]
    (loop [offset 0 result []]
      (if (= offset (.-length file)) result
        (let [tag (.getUint32 view offset true)
              size (.getUint32 view (+ offset 4) true)]
          (when (or (< size 8) (not (zero? (mod size 4))) (> (+ offset size) (.-length file)))
            (throw (ex-info "Bad EMF record length" {:offset offset :size size})))
          (recur (+ offset size) (conj result [tag (js/DataView. (.-buffer file) offset size)])))))))

(defn record-text [view]
  (let [count (.getUint32 view 44 true)
        offset (.getUint32 view 48 true)]
    (apply str (for [i (range count)]
                 (js/String.fromCharCode (.getUint16 view (+ offset (* i 2)) true))))))

(defn- pixel-at [{[left top right bottom] :bounds :keys [width height pixels]} [x y]]
  (if (and (<= left x) (< x right) (<= top y) (< y bottom))
    (let [column (js/Math.floor (* width (/ (- x left) (- right left))))
          row (js/Math.floor (* height (/ (- y top) (- bottom top))))
          pixel (aget pixels (+ (* row width) column))]
      (mapv #(bit-and 255 (unsigned-bit-shift-right pixel %)) [16 8 0 24]))
    [0 0 0 0]))

(deftest angular-svg-stroke-bounds-use-the-specified-join
  (let [corner "M20 85L55 27L90 85"
        bounds (fn [path style]
                 (let [scene (emf-svg/scene [:svg {:width 120 :height 100 :overflow "visible"}
                                             [:path (merge {:d path :stroke "#247b85" :stroke-width 14
                                                            :fill "none"} style)]]
                                            #(throw (js/Error. %)) (constantly {}))]
                   (emf-clip/stroke-box (first scene))))
        arm-length (js/Math.hypot 35 58)
        bevel-top (- 27 (* 7 (/ 35 arm-length)))
        miter-top (- 27 (* 7 (/ arm-length 35)))
        top #(second (bounds corner %))]
    (doseq [style [{:stroke-linejoin "bevel"}
                   {:stroke-miterlimit 1.75}
                   {:stroke-miterlimit 1.93}]]
      (is (< (abs (- (top style) bevel-top)) 0.001) (str style)))
    (doseq [limit [1.94 2.25 4]]
      (is (< (abs (- (top {:stroke-miterlimit limit}) miter-top)) 0.001) (str limit)))
    (is (< (abs (- (second (bounds "M40 80L55 10L70 80" {}))
                   (- 10 (* 7 (/ 15 (js/Math.hypot 15 70)))))) 0.001))
    (is (= [13 30 97 44] (bounds "M20 37H90" {:stroke-linecap "square"})))
    (is (every? #(< (abs %) 0.004)
                (map - [13 30 97 44] (bounds "M20 37H90" {:stroke-linecap "round"}))))
    (is (every? #(< (abs %) 0.004)
                (map - [13 30 27 44] (bounds "M20 37h0" {:stroke-linecap "round"}))))
    (is (nil? (bounds "M20 37h0" {})))))

(deftest unsupported-filter-inputs-are-removed-without-altering-surrounding-artwork
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='60' height='30'><defs>"
                    "<filter id='remote'><feImage href='https://example.org/source.png'/></filter>"
                    "<filter id='mixed'><feGaussianBlur stdDeviation='1'/><feTurbulence/></filter>"
                    "</defs><rect width='20' height='20' fill='#407d88' filter='url(#mixed)'/>"
                    "<rect x='30' width='20' height='20' fill='#ad7c24' filter='url(https://example.org/#remote)'/>"
                    "</svg>")
        [artwork omitted?] (svg-artwork/from-source source)
        rendered (svg-artwork/render artwork "filter-check-")
        nodes (filter vector? (tree-seq vector? #(drop 2 %) rendered))
        rectangles (filter #(= :rect (first %)) nodes)]
    (is omitted?)
    (is (= ["#407d88" "#ad7c24"] (mapv #(get-in % [1 :fill]) rectangles)))
    (is (not-any? #(or (= :filter (first %)) (get-in % [1 :filter])) nodes))))

(deftest svg-shadow-composites-source-alpha-in-primitive-space
  (let [blur [:feGaussianBlur {:in "SourceAlpha" :stdDeviation "0"}]
        offset [:feOffset {:dx ".75" :dy ".25" :result "offset"}]
        flood [:feFlood {:flood-color "#4080c0" :flood-opacity ".75" :result "paint"}]
        filter-props {:id "shadow" :filterUnits "userSpaceOnUse" :primitiveUnits "objectBoundingBox"
                      :x 0 :y 0 :width 45 :height 45}
        sequence-a [blur offset flood [:feComposite {:in2 "offset" :operator "in" :result "shadow"}]
                    [:feMerge {} [:feMergeNode {:in "shadow"}] [:feMergeNode {:in "SourceGraphic"}]]]
        sequence-b [flood [:feComposite {:in "paint" :in2 "SourceGraphic" :operator "in" :result "tinted"}]
                    (assoc-in blur [1 :in] "tinted") offset
                    [:feComposite {:in "SourceGraphic" :in2 "offset" :operator "over"}]]
        source (fn [steps]
                 [:svg {:width 90 :height 90}
                  [:defs (into [:filter filter-props] steps)]
                  [:g {:filter "url(#shadow)" :transform "translate(70 5) rotate(90)"}
                   [:rect {:x 10 :y 10 :width 25 :height 20 :fill "#ee8800" :fill-opacity 0.5}]
                   [:rect {:x 20 :y 10 :width 20 :height 20 :fill "#ccaaff" :fill-opacity 0.5}]]])
        reject! (fn [warning] (throw (js/Error. warning)))
        prepare (fn [steps]
                  (let [scene (emf-svg/scene (source steps) reject! (constantly {}))
                        shadow (first (filter #(= :svg-shadow (:kind %))
                                              (tree-seq :items :items (first (emf-clip/prepare scene reject! (constantly {}))))))]
                    (emf-bitmap/prepare-convolution shadow {} reject!)))
        bitmap (prepare sequence-a)
        sample (partial pixel-at bitmap)
        equivalent (prepare sequence-b)]
    (is (= (:bounds bitmap) (:bounds equivalent)))
    (is (every? true? (map = (array-seq (:pixels bitmap)) (array-seq (:pixels equivalent)))))
    (is (= [24 48 72 96] (sample [48 40])))
    (is (= [36 72 108 144] (sample [48 49])))
    (is (= [0 0 0 0] (sample [48 51])))
    (is (= [0 0 0 0] (sample [57 48])))))

(deftest svg-color-matrix-uses-unpremultiplied-source-and-crops-the-result
  (let [source [:svg {:width 36 :height 24 :overflow "visible"}
                [:defs {:color-interpolation-filters "sRGB"}
                 [:filter {:id "tone" :filterUnits "userSpaceOnUse" :x 2 :y 2 :width 28 :height 16}
                  [:feColorMatrix {:in "SourceGraphic"
                                   :values "0 1 0 0 0, 0 0 0 0 0, 0 0 0 0 0, 0 0 0 .5 .25"}]]
                 [:clipPath {:id "hole"}
                  [:path {:d "M1 1H32V20H1Z M14 5H16V10H14Z" :clip-rule "evenodd"}]]]
                [:g {:filter "url(#tone)" :clip-path "url(#hole)"}
                 [:rect {:x 6 :y 4 :width 18 :height 9 :fill "#008000" :fill-opacity ".5"}]]]
        reject! (fn [warning] (throw (js/Error. warning)))
        [cropped] (emf-clip/prepare (emf-svg/scene source reject! (constantly {})) reject! (constantly {}))
        [filter-item] (:items cropped)
        sample (partial pixel-at (emf-bitmap/prepare-color-filter filter-item {} reject!))]
    (is (= :svg-color-filter (:kind filter-item)))
    (is (= [64 0 0 128] (sample [8 6])))
    (is (= [0 0 0 0] (sample [15 6])))
    (is (= [0 0 0 64] (sample [28 6])))
    (is (= [0 0 0 0] (sample [31 6])))))

(deftest svg-component-transfer-maps-composited-colour-and-alpha
  (let [source [:svg {:width 36 :height 24 :overflow "visible"}
                [:defs
                 [:filter {:id "channels" :filterUnits "userSpaceOnUse" :x 2 :y 2 :width 28 :height 16
                           :color-interpolation-filters "sRGB"}
                  [:feComponentTransfer {}
                   [:feFuncR {:type "linear" :slope "0"}]
                   [:feFuncR {:type "table" :tableValues "0 .25 1"}]
                   [:feFuncG {:type "gamma" :exponent "2"}]
                   [:feFuncB {:type "discrete" :tableValues "0 .5 1"}]
                   [:feFuncA {:type "table" :tableValues ".25 .75"}]]]]
                [:rect {:x 6 :y 4 :width 18 :height 9 :fill "#80bf40" :fill-opacity ".5"
                        :filter "url(#channels)"}]]
        reject! (fn [warning] (throw (js/Error. warning)))
        measure (constantly {})
        [item] (emf-clip/prepare (emf-svg/scene source reject! measure) reject! measure)
        sample (partial pixel-at (emf-bitmap/prepare-color-filter item {} reject!))]
    (is (= [32 72 0 128] (sample [8 6])))
    (is (= [0 0 0 64] (sample [28 6])))
    (is (= [0 0 0 0] (sample [31 6])))))

(deftest svg-linear-component-transfer-keeps-vector-paint
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='60' height='30'>"
                    "<defs><filter id='tone' color-interpolation-filters='sRGB'>"
                    "<feComponentTransfer><feFuncR type='linear' slope='0.5'/><feFuncG type='identity'/>"
                    "<feFuncB type='linear' slope='0' intercept='0.5'/></feComponentTransfer></filter></defs>"
                    "<rect width='50' height='25' fill='#804000' filter='url(#tone)'/></svg>")
        [artwork omitted?] (svg-artwork/from-source source)
        {:keys [bytes warnings]} (emf/export (assoc m/blank :objects {1 artwork}))
        records (records bytes)
        tags (set (map first records))]
    (is (not omitted?))
    (is (empty? warnings))
    (is (contains? tags (emf/record-types :fill-path)))
    (is (not (contains? tags (emf/record-types :alpha-blend))))
    (is (some (fn [[tag view]]
                (and (= tag (emf/record-types :brush))
                     (= 0x804040 (.getUint32 view 16 true))))
              records))))

(deftest unrecognised-static-svg-filter-still-exports-its-source-paths
  (let [[artwork] (svg-artwork/from-source
                   "<svg xmlns='http://www.w3.org/2000/svg' width='60' height='30'><defs><filter id='blur'><feGaussianBlur stdDeviation='1' edgeMode='wrap'/></filter></defs><rect width='50' height='25' fill='#407d88' filter='url(#blur)'/></svg>")
        {:keys [bytes warnings]} (emf/export (assoc m/blank :objects {1 artwork}))
        tags (set (map first (records bytes)))]
    (is (= ["EMF could not fully preserve SVG filter effects. Save SVG for the complete artwork."] warnings))
    (is (contains? tags (emf/record-types :fill-path)))
    (is (not (contains? tags (emf/record-types :alpha-blend))))))

(deftest gaussian-svg-blur-convolves-premultiplied-colour-and-axis-specific-alpha
  (let [filter-attrs {:id "soft" :filterUnits "userSpaceOnUse" :x 2 :y 2 :width 36 :height 20}
        reject! (fn [warning] (throw (js/Error. warning)))
        measure (constantly {})
        samples (fn [space input crop]
                  (let [source [:svg {:width 40 :height 24 :overflow "visible"}
                                [:defs [:filter (assoc (merge filter-attrs crop) :color-interpolation-filters space)
                                        [:feGaussianBlur {:in input :stdDeviation "3 0"}]]]
                                [:g {:filter "url(#soft)"}
                                 [:rect {:x 6 :y 7 :width 12 :height 10 :fill "#ff0000"}]
                                 [:rect {:x 18 :y 7 :width 12 :height 10 :fill "#0000ff"}]]]
                        [item] (emf-clip/prepare (emf-svg/scene source reject! measure) reject! measure)]
                    (is (= :svg-blur (:kind item)))
                    (partial pixel-at (emf-bitmap/prepare-convolution item {} reject!))))
        srgb (samples "sRGB" "SourceGraphic" nil)
        linear (samples "linearRGB" "SourceGraphic" nil)
        matte (samples "linearRGB" "SourceAlpha" nil)
        cropped (samples "sRGB" "SourceGraphic" {:x 12 :width 14})]
    (let [[r g b a] (srgb [12 10])]
      (is (and (<= 241 r 255) (zero? g) (<= 0 b 9) (<= 246 a 255))
          "The centre of a wide unbroken channel remains nearly opaque"))
    (let [[r _ b a] (srgb [18 10])
          [light-r _ light-b light-a] (linear [18 10])]
      (is (<= 118 r 137))
      (is (<= 118 b 137))
      (is (= 255 a light-a))
      (is (> light-r (+ r 50)))
      (is (> light-b (+ b 50))))
    (let [[r g b a] (srgb [5 10])]
      (is (<= 65 a 115) "The horizontal fade extends outside the original geometric bounds")
      (is (= [r g b] [a 0 0]))
      (is (= [0 0 0 a] (matte [5 10]))))
    (is (= [0 0 0 0] (srgb [6.5 6])) "The zero vertical deviation leaves a sharp edge")
    (is (= [0 0 0 0] (srgb [1.5 10])) "The filter region crops the horizontal fade")
    (is (= [0 0 0 0] (cropped [11.9 10])))
    (is (> (peek (cropped [12.1 10])) 247) "Ink outside the crop still contributes to the convolution")))

(deftest a-degenerate-object-bounds-filter-leaves-the-stroke-visible
  (let [original "<svg xmlns='http://www.w3.org/2000/svg' width='65' height='30'><defs><filter id='shadow'><feDropShadow/></filter></defs><line x1='10' y1='15' x2='50' y2='15' fill='none' stroke='#407d88' stroke-width='2' filter='url(#shadow)'/></svg>"
        write (fn [source]
                (let [[artwork] (svg-artwork/from-source source)]
                  (emf/export (assoc m/blank :objects {1 artwork}))))
        baseline (:bytes (write (str/replace original " filter='url(#shadow)'" "")))
        {:keys [bytes warnings]} (write original)]
    (is (empty? warnings))
    (is (some #(= (emf/record-types :stroke-path) (first %)) (records bytes)))
    (is (= (.-length baseline) (.-length bytes)))
    (is (nil? (first (remove #(= (aget baseline %) (aget bytes %)) (range (.-length bytes))))))))

(deftest svg-image-opacity-applies-after-the-image-and-its-shadow-composite
  (let [source [:svg {:width 30 :height 20 :overflow "visible"}
                [:defs
                 [:filter {:id "shadow" :x "-50%" :width "225%"}
                  [:feGaussianBlur {:in "SourceAlpha"}]
                  [:feOffset {:dx "5" :result "offset"}]
                  [:feFlood {}]
                  [:feComposite {:in2 "offset" :operator "in"}]
                  [:feMerge {} [:feMergeNode {}] [:feMergeNode {:in "SourceGraphic"}]]]]
                [:image {:href "test-image" :x 5 :y 5 :width 10 :height 10
                         :filter "url(#shadow)" :opacity ".5"}]]
        reject! (fn [warning] (throw (js/Error. warning)))
        [group] (emf-clip/prepare (emf-svg/scene source reject! (constantly {})) reject! (constantly {}))
        image {:width 1 :height 1 :rgba (js/Uint8ClampedArray. #js [255 0 0 128])}
        sample (partial pixel-at (emf-bitmap/prepare-group group {"test-image" image} reject!))]
    (is (= [64 0 0 64] (sample [8 9])))
    (is (= [64 0 0 96] (sample [12 9])))
    (is (= [0 0 0 64] (sample [17 9])))))

(deftest svg-group-opacity-composites-children-once-in-paint-order
  (let [source [:svg {:width 88 :height 28 :overflow "visible"}
                [:defs
                 [:clipPath {:id "frame"}
                  [:path {:d "M0 0H88V28H0Z M12 8H16V16H12Z" :clip-rule "evenodd"}]]
                 [:linearGradient {:id "ramp"}
                  [:stop {:offset 0 :stop-color "#ff0000"}]
                  [:stop {:offset 1 :stop-color "#0000ff"}]]]
                [:g {:opacity "50%" :clip-path "url(#frame)"}
                 [:rect {:width 24 :height 28 :fill "#ff0000"}]
                 [:rect {:x 16 :width 24 :height 28 :fill "#0000ff"}]
                 [:g {:opacity ".5" :transform "translate(32 0)"}
                  [:rect {:width 24 :height 28 :fill "#00ff00"}]]
                 [:rect {:x 58 :width 16 :height 28 :fill "url(#ramp)" :fill-opacity ".5"}]
                 [:image {:href "test-image" :x 80 :y 0 :width 8 :height 28 :preserveAspectRatio "none"}]
                 [:rect {:x 74 :width 6 :height 28 :opacity 0}]]]
        reject! (fn [message] (throw (js/Error. message)))
        scene (emf-svg/scene source reject! (constantly {}))
        [group :as ink] (emf-clip/prepare scene reject! (constantly {}))
        image {:width 1 :height 1 :rgba (js/Uint8ClampedArray. #js [255 255 0 128])}
        sample (partial pixel-at (emf-bitmap/prepare-group group {"test-image" image} reject!))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))]
    (is (= [:opacity-group] (mapv :kind ink)))
    (is (= [128 0 0 128] (sample [8 10])))
    (is (= [0 0 128 128] (sample [20 10]) (sample [29 10])))
    (is (= [0 64 64 128] (sample [36 10])))
    (is (= [0 64 0 64] (sample [50 10])))
    (is (= [32 0 33 64] (sample [66 10])))
    (is (= [64 64 0 64] (sample [84 14])))
    (is (= [0 0 0 0] (sample [14 10]) (sample [77 10])))
    (is (v/inside-polygon? edges [20 10]))
    (is (not-any? #(v/inside-polygon? edges %) [[14 10] [77 10]]))))

(deftest svg-element-opacity-composites-a-stroke-with-its-fill
  (let [source [:svg {:width 40 :height 40 :overflow "visible"}
                [:rect {:x 5 :y 5 :width 30 :height 30 :fill "#ff0000"
                        :stroke "#0000ff" :stroke-width 6 :opacity ".5"}]]
        reject! (fn [message] (throw (js/Error. message)))
        [group] (emf-clip/prepare (emf-svg/scene source reject! (constantly {})) reject! (constantly {}))
        sample (partial pixel-at (emf-bitmap/prepare-group group {} reject!))]
    (is (= [0 0 128 128] (sample [4 20]) (sample [6 20])))
    (is (= [128 0 0 128] (sample [10 20])))))

(deftest an-underlined-caption-keeps-live-text-and-a-vector-underline
  (let [caption {:kind :text :pos [20 30] :text "Heat"
                 :runs [{:text "Heat" :font "Times New Roman" :size 10 :color "#407d88" :face 4}]}
        {:keys [bytes warnings]} (emf/export (assoc m/blank :objects {1 caption}))
        packets (records bytes)
        find-record (fn [kind] (second (first (filter #(= (emf/record-types kind) (first %)) packets))))
        label (find-record :text)
        [_ baseline] (map #(.getInt32 label % true) [36 40])
        y-offsets (into #{} (keep (fn [[tag view]]
                                   (when (#{27 54} tag) (- (.getInt32 view 12 true) baseline)))) packets)]
    (is (empty? warnings))
    (is (= "Heat" (record-text label)))
    (is (zero? (.getUint8 (find-record :font) 33)))
    (is (= (emf/color-ref "#407d88") (.getUint32 (find-record :brush) 16 true)))
    ;; This face uses a top 223 units below the baseline and a 100-unit stroke at 2048 units/em.
    (is (= #{54 79} y-offsets))
    (is (some? (find-record :fill-path)))))

(deftest clipped-labels-become-vector-ink-with-their-enclosing-regions
  (let [fixture (fs/readFileSync "test/fixtures/transfer/clipped-text-artwork.svg" "utf8")
        {:keys [bytes warnings]} (emf/export (svg/read fixture))
        {:keys [clips labels brushes]}
        (reduce (fn [state [tag record]]
                  (case tag
                    33 (update state :clips conj false)
                    34 (update state :clips pop)
                    39 (update state :brushes conj [(count (filter true? (:clips state))) (.getUint32 record 16 true)])
                    67 (assoc-in state [:clips (dec (count (:clips state)))] true)
                    84 (update state :labels conj [(count (filter true? (:clips state))) (record-text record)])
                    state))
                {:clips [] :labels [] :brushes []} (records bytes))]
    (is (empty? warnings))
    (is (empty? clips))
    (is (= [[1 "Wavelength (nm)"]] labels))
    (is (= [[2 0x9a9578] [2 0x675d30] [3 0x2c5396]] brushes))))

(deftest a-pattern-text-layer-outlines-the-paint-at-tile-boundaries
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='50' height='20'>"
                    "<defs><pattern id='lettering' patternUnits='userSpaceOnUse' width='20' height='20'>"
                    "<text x='-8' y='14' font-family='Arial' font-size='14'>WIDE</text>"
                    "</pattern></defs><rect width='40' height='20' fill='url(#lettering)'/></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))
        packets (records bytes)]
    (is (empty? warnings))
    (is (= 1 (count (filter #(= 62 (first %)) packets))))
    (is (not-any? #{84 81 114} (map first packets)))))

(deftest svg-text-stroke-order-and-clipping-survive-as-vector-paint
  (let [source (fs/readFileSync "test/fixtures/transfer/svg-text-strokes.svg" "utf8")
        {:keys [bytes warnings]} (emf/export (svg/read source))
        packets (records bytes)
        paint (into [] (keep (fn [[tag record]]
                               (case tag
                                 39 [:fill (.getUint32 record 16 true)]
                                 95 [:stroke (.getUint32 record 40 true)]
                                 nil))) packets)]
    (is (empty? warnings))
    (is (some #{[[:stroke 0xffffff] [:fill 0x5d5124]]} (partition 2 1 paint)))
    ;; The default fill and stroke share a paint operation. The first label
    ;; needs separate stroke then fill commands to keep its dark interior.
    (is (some #{[[:stroke 0x8d7647] [:fill 0xffffff] [:fill 0x2f5199]]}
              (partition 3 1 paint)))
    (is (some #(= 63 (first %)) packets))
    (is (= ["Time (s)"] (into [] (keep (fn [[tag view]] (when (= 84 tag) (record-text view)))) packets)))
    (is (not-any? #{81 114} (map first packets)))))

(deftest clipped-unsupported-fonts-retain-native-text-and-report-the-limit
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='90' height='30'>"
                    "<defs><clipPath id='crop'><rect x='6' width='20' height='30'/></clipPath></defs>"
                    "<text x='0' y='20' font-family='Georgia' font-size='16' clip-path='url(#crop)'>Three</text></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))]
    (is (some #(str/includes? % "without vector outlines") warnings))
    (is (= ["Three"] (into [] (keep (fn [[tag view]] (when (= 84 tag) (record-text view)))) (records bytes))))))

(deftest unsupported-outlined-fonts-retain-their-live-fill-and-report-the-stroke
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='180' height='45'>"
                    "<text x='8' y='21' font-family='Georgia' font-size='16' stroke='#327761'>Filled</text>"
                    "<text x='78' y='21' font-family='Georgia' font-size='16' stroke='#327761' fill='none'>Outline only</text></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))]
    (is (some #(str/includes? % "outlined SVG text in fonts or scripts without vector outlines") warnings))
    (is (= ["Filled"] (into [] (keep (fn [[tag view]] (when (= 84 tag) (record-text view)))) (records bytes))))))

(deftest object-relative-text-paint-spans-all-anchored-glyph-cells
  (let [warnings (volatile! [])
        scene (emf-svg/scene
               [:svg {:width "200" :height "100" :overflow "visible"}
                [:defs
                 [:linearGradient {:id "spectrum"} [:stop {:offset "0" :stop-color "#296659"}]
                  [:stop {:offset "1" :stop-color "#247cad"}]]
                 [:pattern {:id "dots" :width ".4" :height ".5" :viewBox "0 0 1 1"}
                  [:circle {:cx ".5" :cy ".5" :r ".45" :fill "#89452d"}]]]
                [:text {:x "120" :y "40" :text-anchor "middle" :fill "#000"}
                 "AA" [:tspan {:fill "url(#spectrum)"} "BC"]
                 [:tspan {:x "170" :y "65" :text-anchor "end" :fill "none" :stroke "url(#dots)"} "D"]]]
               #(vswap! warnings conj %)
               (fn [_ text] {:width (* 10 (count text)) :cell [-8 2]}))
        [plain gradient pattern :as styles] (mapv :style scene)]
    (is (empty? @warnings))
    (is (= [[100 40] [120 40] [160 65]] (mapv (juxt :x :y) styles)))
    (is (= "#000000" (:fill plain)))
    (is (= [70 0 0 35 100 32] (get-in gradient [:fill-gradient :matrix])))
    (is (= [70 0 0 35 100 32] (get-in pattern [:stroke-pattern :matrix])))
    (is (= [0.4 0.5] (get-in pattern [:stroke-pattern :size])))
    (is (nil? (:stroke pattern)))))

(deftest svg-marker-vertices-follow-real-seams-and-path-tangents
  (let [segments (emf-svg/path-segments "M0 20 a20 20 0 1 1 40 0 L60 20 M80 20 h10 v10 z" true)
        vertices (markers/vertices segments)]
    (is (= 7 (count vertices)))
    (is (every? #(< % 1e-10) (map v/distance [[0 20] [40 20] [60 20] [80 20] [90 20] [90 30] [80 20]]
                                        (map :point vertices))))
    (is (= [:marker-start :marker-mid :marker-mid :marker-mid :marker-mid :marker-mid :marker-end]
           (mapv :property vertices)))
    (is (every? true? (map #(< (abs (- (:angle %1) %2)) 1e-10)
                          (take 3 vertices) [(- (/ js/Math.PI 2)) (/ js/Math.PI 4) 0])))
    (is (= (:angle (nth vertices 3)) (:angle (peek vertices)))))
  (is (= [[0 0] [20 0] [0 0] [0 0] [40 0]]
         (mapv :point (markers/vertices (emf-svg/path-segments "M0 0 L20 0 Z L40 0" true))))))

(deftest svg-markers-honour-paint-order-and-local-reference-position
  (let [warnings (volatile! [])
        scene (emf-svg/scene
               [:g
                [:defs [:marker {:id "square" :markerUnits "userSpaceOnUse" :viewBox "4 6 4 4"
                                 :markerWidth 8 :markerHeight 12 :refX 6 :refY 8 :overflow "visible"}
                        [:rect {:x 5 :y 7 :width 2 :height 2 :fill "context-fill"}]]]
                [:path {:d "M10 10 H30 V20 Z" :fill "red" :stroke "green"
                        :paint-order "markers stroke" :marker-start "url(#square)"}]]
               #(vswap! warnings conj %) (constantly {}))
        [marker stroke fill :as layers] scene]
    (is (empty? @warnings))
    (is (= 3 (count layers)))
    (is (= ["#ff0000" "#008000" "#ff0000"]
           [(get-in marker [:style :fill]) (get-in stroke [:style :stroke]) (get-in fill [:style :fill])]))
    (is (= [8 8 12 12] (emf-svg/path-bounds (:matrix marker) (:segments marker))))))

(deftest a-context-gradient-keeps-the-shafts-paint-coordinates
  (let [warnings (volatile! [])
        scene (emf-svg/scene
               [:g
                [:defs
                 [:linearGradient {:id "ink"} [:stop {:stop-color "#407d88"}]
                  [:stop {:offset 1 :stop-color "#346661"}]]
                 [:marker {:id "head" :viewBox "0 0 6 4" :refX 6 :refY 2 :orient "auto"}
                  [:path {:d "M0 0 L6 2 L0 4 Z" :fill "context-stroke"}]]]
                [:g {:transform "translate(18 3) scale(.8 1.2)"}
                 [:path {:d "M6 10 L46 18" :fill "none" :stroke "url(#ink)" :marker-end "url(#head)"}]]]
               #(vswap! warnings conj %) (constantly {}))
        [shaft frame] scene
        [marker] (:items frame)
        brush (get-in shaft [:style :stroke-gradient])
        inherited (get-in marker [:style :fill-gradient])
        world (fn [part paint] (emf-svg/multiply (:matrix part) (:matrix paint)))]
    (is (empty? @warnings))
    (is (= 2 (count scene)))
    (is (= :clip (:kind frame)))
    (is (seq (:stops inherited)))
    (is (= (dissoc brush :matrix) (dissoc inherited :matrix)))
    (is (every? #(< (abs %) 1e-9) (map - (world shaft brush) (world marker inherited))))))

(deftest enhanced-metafile-retains-vector-artwork
  (let [from [36 0] to [80 0]
        arrow {:kind :arrow :from from :to to :arrow-type :fishhook
               :arc (arrows/arc-through from [54 30] to)}
        caption {:kind :text :pos [35 38] :runs [{:text "ΔG° — 𝛼" :face 7 :color "#174b76"}]}
        document (-> ethanol
                     (assoc-in [:bonds 4 :display] :dash)
                     (assoc :objects {6 arrow 7 caption}))
        file (emf/write document)
        packets (records file)
        kinds (map first packets)
        header (second (first packets))
        frame (drawing/export-frame document)
        paints (filter (fn [[tag]] (= 95 tag)) packets)
        texts (keep (fn [[tag view]] (when (= tag 84) (record-text view))) packets)]
    (is (= [1 14] [(first kinds) (last kinds)]))
    (is (= 0x464d4520 (.getUint32 header 40 true)))
    (is (= (.-length file) (.getUint32 header 48 true)))
    (is (= (count packets) (.getUint32 header 52 true)))
    (is (<= (abs (- (:width frame) (* (/ 72 2540) (.getInt32 header 32 true)))) 0.015))
    (is (some #{[5 60 64]} (partition 3 1 kinds)) "An unstyled arrow group preserves its cubic shaft")
    (is (some #{[61 60 62]} (partition 3 1 kinds)) "The fishhook head retains its closed contour without an outline")
    (is (some #(< 0 (.getUint32 (second %) 48 true)) paints) "Dashes retain explicit lengths")
    (is (some #{"ΔG° — 𝛼"} texts) "The text run and supplementary UTF-16 character survive")
    (is (every? (set (vals emf/record-types)) kinds) "Only vector and drawing-state records are emitted")))

(deftest embedded-svg-retains-clipping-vector-paths-and-transformed-text
  (let [artwork (svg/read (fs/readFileSync "test/fixtures/transfer/affine-svg-artwork.svg" "utf8"))
        {:keys [bytes warnings]} (emf/export (assoc ethanol :objects (:objects artwork)))
        packets (records bytes)
        kind-values (fn [kind f] (keep (fn [[tag view]] (when (= tag (emf/record-types kind)) (f view))) packets))
        clips (kind-values :select-clip-path #(.getUint32 % 8 true))
        masks (kind-values :fill-mode #(.getUint32 % 8 true))
        texts (kind-values :text record-text)
        cubics (kind-values :bezier-to #(.getUint32 % 24 true))
        solid-fills (kind-values :brush #(.getUint32 % 16 true))
        lines (kind-values :line-to #(.getUint32 % 8 true))
        matrices (kind-values :world-transform (fn [view] (mapv #(.getFloat32 view (+ 8 (* 4 %)) true) (range 6))))]
    (is (empty? warnings))
    (is (= [1 1] clips) "The viewport and local clipping path both intersect the clip region")
    (is (some #{1} masks) "The icon opening uses even-odd fill")
    (is (= #{"Time" "Rate"} (set (filter #{"Time" "Rate"} texts))))
    (is (<= 4 (count cubics)) "The elliptical point inside the clip retains cubic segments")
    (is (< 50 (count lines)) "The crossing stroke is outlined and clipped as vector geometry")
    (is (= 2 (count (filter #{(emf/color-ref "#4682B4")} solid-fills))) "Both the curve and point keep their inherited colour")
    (is (some (fn [[a b c d]] (and (< (abs a) 1e-5) (< (abs (+ b 1)) 1e-5)
                                    (< (abs (- c 1)) 1e-5) (< (abs d) 1e-5))) matrices)
        "The rate label keeps its quarter-turn")))

(deftest svg-text-uses-its-dominant-baseline-without-moving-the-next-span
  (let [source [:svg {:width 240 :height 110 :overflow "visible"}
                [:g {:dominant-baseline "central" :font-family "Arial"}
                 [:text {:x 15 :y 30 :font-size 28} "H" [:tspan {:font-size 14 :dy 6} "x"] "t"]]
                [:text {:x 15 :y 58 :font-size 28 :font-family "Arial" :dominant-baseline "middle"} "Time"]
                [:text {:x 15 :y 75 :font-size 14 :font-family "Arial" :dominant-baseline "text-before-edge"} "Top"]
                [:text {:x 170 :y 75 :font-size 14 :font-family "Arial" :dominant-baseline "text-after-edge"} "Bottom"]]
        scene (emf-svg/scene source #(throw (js/Error. %)) emf-svg/measure-text)
        expected [39.70703125 40.853515625 45.70703125 65.259765625 87.673828125 72.033203125]]
    (is (= ["H" "x" "t" "Time" "Top" "Bottom"] (mapv :text scene)))
    (doseq [[run baseline] (map vector scene expected)]
      (is (< (abs (- (get-in run [:style :y]) baseline)) 0.001) (:text run)))))

(deftest object-relative-clips-match-the-equivalent-fixed-svg-coordinates
  (let [relative (fs/readFileSync "test/fixtures/transfer/bounds-clipped-svg.svg" "utf8")
        fixed (-> relative
                  (str/replace "id=\"lens\" clipPathUnits=\"objectBoundingBox\""
                               "id=\"lens\" transform=\"matrix(42 0 0 40 11 12)\"")
                  (str/replace "id=\"plot\" clipPathUnits=\"objectBoundingBox\" transform=\"translate(.025 0)\""
                               "id=\"plot\" transform=\"translate(.025 0) scale(54 48)\""))
        output (fn [source] (emf/export (svg/read source)))
        {:keys [bytes warnings]} (output relative)
        expected (output fixed)
        types (map first (records bytes))]
    (is (empty? warnings))
    (is (= (vec (:bytes expected)) (vec bytes)))
    (is (= 3 (count (filter #{(emf/record-types :select-clip-path)} types))))))

(deftest object-relative-clips-resolve-percentages-and-hide-zero-area-geometry
  (let [root "<svg xmlns='http://www.w3.org/2000/svg' width='100' height='50'>"
        source (str root "<defs><clipPath id='area' clipPathUnits='objectBoundingBox'>"
                    "<rect x='.25%' y='.2%' width='.5%' height='1.6%'/></clipPath></defs>"
                    "<rect x='10' y='11' width='40' height='24' fill='#407D88' clip-path='url(#area)'/>"
                    "<path d='M60 20H94' stroke='#AD7C24' stroke-width='3' clip-path='url(#area)'/></svg>")
        expected (-> source
                     (str/replace "x='.25%' y='.2%' width='.5%' height='1.6%'" "x='.25' y='.1' width='.5' height='.8'")
                     (str/replace "<path d='M60 20H94' stroke='#AD7C24' stroke-width='3' clip-path='url(#area)'/>" ""))
        output (fn [source] (emf/export (svg/read source)))
        {:keys [bytes warnings]} (output source)]
    (is (empty? warnings))
    (is (= (vec (:bytes (output expected))) (vec bytes)))))

(deftest svg-css-pivots-and-offsets-match-explicit-svg-matrices
  (let [source (fs/readFileSync "test/fixtures/transfer/svg-transform-origins.svg" "utf8")
        reference (fs/readFileSync "test/fixtures/transfer/svg-transform-origins-reference.svg" "utf8")
        actual (emf/export (svg/read source))
        expected (emf/export (svg/read reference))
        [artwork omitted?] (svg-artwork/from-source source)
        [comparison] (svg-artwork/from-source reference)]
    (is (not omitted?))
    (is (empty? (:warnings actual)))
    (is (= (vec (:bytes expected)) (vec (:bytes actual))))
    (is (= (svg-artwork/painted-outline comparison) (svg-artwork/painted-outline artwork)))))

(deftest reuse-and-nested-clips-resolve-to-one-vector-silhouette
  (let [source (fs/readFileSync "test/fixtures/transfer/reused-clip.svg" "utf8")
        flattened (str/replace source #"<defs[\s\S]*?</defs>"
                               (str "<defs><clipPath id='combined'><path clip-rule='evenodd'"
                                    " d='M20 20H62V31H114V54H62V58H20Z"
                                    " M28 24H54V37H28Z M28 45H54V50H28Z'/></clipPath></defs>"))
        warnings (atom [])
        render (fn [source]
                 (let [artwork (get-in (svg/read source) [:objects 1])
                       warn! #(swap! warnings conj %)
                       scene (emf-svg/scene (svg-artwork/render artwork "test-") warn! (constantly {}))]
                   (emf-clip/prepare scene warn! (constantly {}))))
        clip (fn [output] (get-in output [0 :items 1]))
        swatch #(get-in (clip %) [:items 0 :segments])
        contour-points #(->> % (partition-by (comp #{:close} first)) (take-nth 2) (map (comp set (partial map second))) set)
        actual (render source)
        expected (render flattened)
        native-clip (get-in (clip actual) [:paths 0 :segments])]
    (is (empty? @warnings))
    (is (= 3 (count (filter #(= :close (first %)) native-clip))))
    (is (= (contour-points native-clip) (contour-points (swatch actual)) (contour-points (swatch expected))))))

(deftest circular-clip-definitions-report-an-omission-without-losing-neighbours
  (let [document (svg/read (str "<svg xmlns='http://www.w3.org/2000/svg' width='60' height='28'>"
                                "<defs><clipPath id='a' clip-path='url(#b)'><rect width='20' height='20'/></clipPath>"
                                "<clipPath id='b' clip-path='url(#a)'><circle cx='10' cy='10' r='8'/></clipPath></defs>"
                                "<rect width='20' height='20' fill='#407D88' clip-path='url(#a)'/>"
                                "<rect x='40' width='12' height='12' fill='#AD7C24'/></svg>"))
        {:keys [bytes warnings]} (emf/export document)
        colours (for [[tag view] (records bytes) :when (= tag (emf/record-types :brush))]
                  (.getUint32 view 16 true))]
    (is (some #(str/includes? % "circular SVG clip references") warnings))
    (is (= [(emf/color-ref "#AD7C24")] colours))))

(deftest unsupported-glyph-clips-retain-only-the-supported-siblings
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='75' height='45'>"
                    "<defs><clipPath id='crop'>"
                    "<text x='4' y='28' font-family='Georgia' font-size='17'>A</text>"
                    "<rect x='35' y='4' width='32' height='18'/>"
                    "<circle cx='42' cy='30' r='4'/></clipPath></defs>"
                    "<rect width='75' height='40' fill='#407d88' clip-path='url(#crop)'/>"
                    "<text x='36' y='38'>Label</text></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))
        safe (emf/export (svg/read (str/replace source #"<text x='4'[^>]*>A</text>" "")))]
    (is (some #(str/includes? % "SVG text clipping geometry in fonts or scripts without vector outlines") warnings))
    (is (empty? (:warnings safe)))
    (is (= (vec (:bytes safe)) (vec bytes)))))

(deftest unsupported-text-in-a-mask-cannot-reveal-extra-paint
  (let [glyph "<text x='8' y='32' font-family='Georgia'>O</text>"
        brush-colours (fn [file]
                        (for [[tag view] (records file) :when (= tag (emf/record-types :brush))]
                          (.getUint32 view 16 true)))]
    (doseq [knockout [glyph "<rect width='50' height='40' fill='black' clip-path='url(#hole)'/>"]
            :let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='80' height='50'>"
                              "<defs><clipPath id='hole'>" glyph "</clipPath>"
                              "<mask id='mask'><rect width='50' height='40' fill='white'/>" knockout "</mask></defs>"
                              "<rect width='50' height='40' fill='#407d88' mask='url(#mask)'/>"
                              "<rect x='60' width='12' height='12' fill='#ad7c24'/></svg>")
                  {:keys [bytes warnings]} (emf/export (svg/read source))
                  supported (emf/export (svg/read (str/replace source " font-family='Georgia'" "")))]]
      (is (some #(str/includes? % "SVG text clipping geometry in fonts or scripts without vector outlines") warnings))
      (is (= [(emf/color-ref "#ad7c24")] (brush-colours bytes)))
      (is (empty? (:warnings supported)))
      (is (= (map emf/color-ref ["#407d88" "#ad7c24"]) (brush-colours (:bytes supported)))))))

(deftest an-unsupported-svg-paint-does-not-discard-supported-strokes
  (let [document (svg/read (str "<svg width='50' height='40' xmlns='http://www.w3.org/2000/svg'>"
                                "<defs><radialGradient id='shade'><stop stop-color='notacolour'/></radialGradient></defs>"
                                "<path d='M5 5 H45 V35 H5 Z' fill='url(#shade)' stroke='#21773F'/>"
                                "</svg>"))
        {:keys [bytes warnings]} (emf/export document)
        types (map first (records bytes))]
    (is (some #(str/includes? % "unsupported SVG gradient stop colours") warnings))
    (is (some #{(emf/record-types :stroke-path)} types))
    (is (not-any? #{(emf/record-types :fill-path)} types))))

(deftest alpha-gradient-fills-keep-holes-and-sample-unassociated-colour
  (let [source [:g
                [:defs [:linearGradient {:id "fade"}
                        [:stop {:offset 0 :stop-color "red"}]
                        [:stop {:offset 0.75 :stop-color "blue" :stop-opacity 0}]
                        [:stop {:offset 1 :stop-color "blue" :stop-opacity 0}]]]
                [:path {:d "M0 0H40V20H0Z M12 4H20V16H12Z" :fill-rule "evenodd" :fill "url(#fade)"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! emf-svg/measure-text)
        [ink] (emf-clip/prepare scene warn! emf-svg/measure-text)
        {:keys [pixels width height]} (emf-bitmap/prepare-paint ink warn!)
        at (fn [[x y]]
             (let [packed (aget pixels (+ (* (js/Math.floor (* 4 y)) width) (js/Math.floor (* 4 x))))]
               (mapv #(bit-and 255 (unsigned-bit-shift-right packed %)) [16 8 0 24])))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))]
    (is (= [160 80] [width height]))
    (is (= [:sampled-paint :gradient] ((juxt :kind :effect) ink)))
    (is (= [63 0 64 126] (at [15 2])) "At mid-ramp both channels fade at the same rate as alpha")
    (doseq [position [[15 10] [34 10]]]
      (is (= [0 0 0 0] (at position)) (str position))
      (is (not (v/inside-polygon? edges position)) (str position)))
    (is (v/inside-polygon? edges [27 10]))))

(deftest solid-paint-opacity-keeps-clipping-holes-and-dashes
  (let [source [:g
                [:defs [:clipPath {:id "card"} [:rect {:x 2 :y 2 :width 24 :height 16}]]]
                [:g {:clip-path "url(#card)" :fill-opacity "50%"}
                 [:path {:d "M0 0H35V20H0Z M8 5H12V11H8Z" :fill-rule "evenodd"
                         :fill "rgba(148, 36, 81, .6)"}]]
                [:path {:d "M0 10H32" :transform "translate(0 18) scale(1 2)" :fill "none"
                        :stroke "#407d8880" :stroke-opacity "75%" :stroke-width 2 :stroke-dasharray "4 3"}]
                [:rect {:x 40 :y 0 :width 6 :height 7 :fill "rgba(0, 0, 0, .4)" :fill-opacity "200%"}]
                [:rect {:x 50 :y 0 :width 6 :height 7 :fill "black" :fill-opacity "0"}]
                [:rect {:x 60 :y 0 :width 6 :height 7 :fill "#12345600"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! emf-svg/measure-text)
        [clipped stroke clamped :as ink] (emf-clip/prepare scene warn! emf-svg/measure-text)
        fill (first (:items clipped))
        at (fn [item [x y]]
             (let [{[left top right bottom] :bounds :keys [width height pixels]} (emf-bitmap/prepare-paint item warn!)
                   column (js/Math.floor (* width (/ (- x left) (- right left))))
                   row (js/Math.floor (* height (/ (- y top) (- bottom top))))
                   packed (aget pixels (+ (* row width) column))]
               (mapv #(bit-and 255 (unsigned-bit-shift-right packed %)) [16 8 0 24])))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))]
    (is (= [:clip :sampled-paint :sampled-paint] (mapv :kind ink)))
    (is (= [2 2 26 18] (get-in fill [:region :bounds])))
    (is (= [44 11 24 77] (at fill [4 4])))
    (is (= [0 0 0 0] (at fill [9 8])))
    (is (= [24 47 51 96] (at stroke [2 38])))
    (is (= [0 0 0 0] (at stroke [5 38])))
    (is (= [0 0 0 102] (at clamped [42 3])))
    (doseq [point [[4 4] [2 38] [42 3]]]
      (is (v/inside-polygon? edges point) (str point)))
    (doseq [point [[1 1] [9 8] [5 38] [52 3] [62 3]]]
      (is (not (v/inside-polygon? edges point)) (str point)))))

(deftest a-transformed-focal-gradient-keeps-linear-light-and-reflected-alpha
  (let [sample (emf-svg/gradient-sample
                {:circles [[[1 0] 1] [[3 0] 5]] :matrix [2 0 0 1 5 0]
                 :alpha-stops [[0 [255 0 0] 1] [1 [0 0 255] 0]]
                 :interpolation "linearRGB" :spread "reflect"})
        [[r g b] alpha] (sample 15 0)
        [[red _ blue] reflected] (sample 24 0)]
    (is (= (sample 15 0) (sample 3 0)) "Both sides of the expanding circle have the same paint")
    (is (= [188 0 188] (mapv js/Math.round [r g b])))
    (is (= 0.5 alpha))
    (is (= 0.25 reflected))
    (is (= [137 225] (mapv js/Math.round [red blue])))))

(deftest gradient-padding-respects-coincident-stops-at-the-start
  (doseq [[geometry before boundary]
          [[{:axis [[0 0] [10 0]]} [-2 1] [0 1]]
           [{:circles [[[0 0] 2] [[0 0] 10]]} [1 0] [2 0]]]
          :let [sample (emf-svg/gradient-sample
                        (assoc geometry :matrix emf-svg/identity-matrix :spread "pad" :interpolation "sRGB"
                               :alpha-stops [[0 [255 0 0] 0.2] [0 [0 0 255] 0.75] [1 [0 255 0] 0.6]]))]]
    (is (= [[255 0 0] 0.2] (apply sample before)))
    (is (= [[0 0 255] 0.75] (apply sample boundary)))
    (is (= [[0 255 0] 0.6] (sample 12 0)))))

(defn- shade-at [shapes point]
  (some (fn [{:keys [segments style matrix]}]
          (let [contours (remove #(= :close (ffirst %)) (partition-by (comp #{:close} first) segments))
                edges (mapcat (fn [contour]
                                (let [points (map #(emf-svg/project matrix (second %)) contour)]
                                  (map vector points (concat (rest points) [(first points)])))) contours)]
            (when (v/inside-polygon? edges point)
              (let [hex (:fill style)]
                (mapv #(js/parseInt (subs hex % (+ % 2)) 16) [1 3 5])))))
        (rseq shapes)))

(deftest glyph-clips-use-silhouettes-with-holes-and-union-with-paths
  (let [source [:g
                [:defs
                 [:clipPath {:id "trim"} [:rect {:x 4 :y 25 :width 70 :height 30}]]
                 [:clipPath {:id "letters" :clip-path "url(#trim)"}
                  [:text {:x 10 :y 50 :font-family "Arial" :font-size 48 :font-weight "bold"
                          :fill "none" :stroke "red" :stroke-width 15}
                   "O"
                   [:tspan {:x 49 :visibility "hidden" :font-family "Georgia"} "O"]]
                  [:rect {:x 66 :y 38 :width 12 :height 8}]]]
                [:rect {:width 80 :height 60 :fill "#407d88" :clip-path "url(#letters)"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! emf-svg/measure-text)
        fonts (js/JSON.parse (fs/readFileSync "resources/public/third-party/emf-outlines.json" "utf8"))
        [clip] (emf-clip/prepare scene warn! emf-svg/measure-text {:outline-fonts fonts})
        paint (partial shade-at (:items clip))]
    (is (= :clip (:kind clip)))
    (is (= [64 125 136] (paint [15 33])))
    (is (= [64 125 136] (paint [71 42])))
    (doseq [point [[7 33] [29 33] [10 22] [51 33] [76 42]]]
      (is (nil? (paint point)) (str point)))))

(deftest non-scaling-strokes-retain-width-and-dashes-in-page-coordinates
  (let [source [:g {:transform "translate(5 12) scale(5 3)"}
                [:path {:d "M0 0H18" :fill "none" :stroke "#21773f" :stroke-width 2
                        :stroke-dasharray "6 2" :vector-effect "non-scaling-stroke"}]
                [:path {:d "M10 3V10" :fill "none" :stroke "#b13535" :stroke-width 2
                        :vector-effect "non-scaling-stroke"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! emf-svg/measure-text)
        paint (partial shade-at (emf-clip/prepare scene warn! emf-svg/measure-text))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))]
    (doseq [[position colour] [[[8 12.74] [33 119 63]]
                               [[8 12.76] nil]
                               [[10 12] nil]
                               [[12 12] [33 119 63]]
                               [[55.74 27] [177 53 53]]
                               [[55.76 27] nil]]]
      (is (= colour (paint position)) (str position))
      (is (= (some? colour) (v/inside-polygon? edges position)) (str position)))))

(deftest binary-svg-masks-agree-in-vector-transfer-and-picking
  (let [source [:g {:transform "translate(10 20)"}
                [:defs
                 [:clipPath {:id "crop"} [:rect {:width 50 :height 32}]]
                 [:mask {:id "ordered" :maskUnits "userSpaceOnUse" :x 0 :y 0 :width 52 :height 40}
                  [:rect {:width 70 :height 40 :fill "white"}]
                  [:path {:d "M22 0V40" :fill "none" :stroke "black" :stroke-width 8}]
                  [:rect {:x 21 :y 17 :width 4 :height 6 :fill "white"}]]
                 [:mask {:id "relative" :mask-type "alpha" :maskContentUnits "objectBoundingBox"
                         :x "10%" :y "10%" :width "60%" :height "80%"}
                  [:path {:d "M0 0H1V1H0Z M.30 .30H.50V.70H.30Z" :fill-rule "evenodd" :fill "#223e30"}]]]
                [:g {:mask "url(#ordered)" :clip-path "url(#crop)"}
                 [:rect {:width 60 :height 40 :fill "#407d88"}]]
                [:rect {:x 60 :y 5 :width 40 :height 30 :mask "url(#relative)" :fill "#ad7c24"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! (constantly {}))
        transferred (emf-clip/prepare scene warn! (constantly {}))
        shapes (filterv #(= :path (:kind %)) (tree-seq :items :items {:items transferred}))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))]
    (is (= [:clip :clip] (mapv :kind transferred)))
    (doseq [[position colour] [[[20 30] [64 125 136]]
                               [[32 30] nil]
                               [[32 40] [64 125 136]]
                               [[20 54] nil]
                               [[73 39] nil]
                               [[75 39] [173 124 36]]
                               [[86 40] nil]
                               [[95 47] [173 124 36]]
                               [[100 47] nil]]]
      (is (= colour (shade-at shapes position)) (str position))
      (is (= (some? colour) (v/inside-polygon? edges position)) (str position)))))

(deftest a-mask-on-a-nested-svg-uses-the-nested-viewbox
  (let [source [:svg {:width 160 :height 80}
                [:defs
                 [:mask {:id "pane" :maskUnits "userSpaceOnUse" :x 0 :y 0 :width 50 :height 20}
                  [:rect {:x 10 :width 20 :height 20 :fill "white"}]]]
                [:svg {:x 40 :y 20 :width 100 :height 40 :viewBox "0 0 50 20" :mask "url(#pane)"}
                 [:rect {:width 50 :height 20 :fill "#407d88"}]]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! (constantly {}))
        points (mapcat identity (emf-clip/painted-polygons scene))]
    (is (= [60 20 100 60] (v/points-box points)))))

(deftest vector-mask-paint-honours-knockouts-transparent-tiles-and-fill-order
  (let [source [:g
                [:defs
                 [:linearGradient {:id "bands"}
                  [:stop {:offset 0 :stop-color "white"}]
                  [:stop {:offset 0.25 :stop-color "white"}]
                  [:stop {:offset 0.25 :stop-color "black"}]
                  [:stop {:offset 0.75 :stop-color "black"}]
                  [:stop {:offset 0.75 :stop-color "white"}]
                  [:stop {:offset 1 :stop-color "white"}]]
                 [:pattern {:id "tile" :patternUnits "userSpaceOnUse" :width 16 :height 20}
                  [:rect {:width 8 :height 20 :fill "black"}]
                  [:rect {:x 2 :y 4 :width 4 :height 4 :fill "white"}]]
                 [:mask {:id "ordered" :maskUnits "userSpaceOnUse" :x 0 :y 0 :width 64 :height 40}
                  [:rect {:width 64 :height 40 :fill "white"}]
                  [:rect {:width 48 :height 16 :fill "url(#bands)"}]
                  [:rect {:y 20 :width 64 :height 20 :fill "url(#tile)"}]
                  [:rect {:x 22 :y 8 :width 10 :height 10 :fill "white" :stroke "black"
                          :stroke-width 4 :paint-order "stroke fill"}]]]
                [:rect {:width 64 :height 40 :mask "url(#ordered)" :fill "#407d88"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! emf-svg/measure-text)
        [prepared] (emf-clip/prepare scene warn! emf-svg/measure-text)
        paint (partial shade-at (:items prepared))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))
        teal [64 125 136]]
    (is (= :clip (:kind prepared)))
    (doseq [[position colour] [[[8 10] teal] [[16 10] nil] [[40 10] teal]
                               [[34.6 17] teal] [[33.2 16.6] nil] [[31 17] teal]
                               [[3 25] teal] [[7 25] nil] [[12 25] teal] [[19 25] teal]
                               [[3 32] nil] [[10 32] teal]]]
      (is (= colour (paint position)) (str position))
      (is (= (some? colour) (v/inside-polygon? edges position)) (str position)))))

(deftest luminance-masks-apply-gradual-grayscale-while-alpha-ignores-hue
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='80' height='40'><defs>"
                    "<linearGradient id='gray'><stop stop-color='black'/><stop offset='1' stop-color='white'/></linearGradient>"
                    "<mask id='luma'><rect width='30' height='25' fill='url(#gray)'/></mask>"
                    "<mask id='alpha' mask-type='alpha'><rect x='36' width='30' height='25' fill='url(#gray)'/></mask>"
                    "</defs><rect width='30' height='25' fill='#407d88' mask='url(#luma)'/>"
                    "<rect x='36' width='30' height='25' fill='#ad7c24' mask='url(#alpha)'/></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))
        packets (records bytes)
        brushes (for [[tag view] packets :when (= tag (emf/record-types :brush))]
                  (.getUint32 view 16 true))]
    (is (= [(emf/color-ref "#ad7c24")] brushes))
    (is (= 1 (count (filter #(= (emf/record-types :alpha-blend) (first %)) packets))))
    (is (= ["EMF composited soft SVG masks into transparent images. Save SVG to retain their vector artwork."] warnings))))

(deftest soft-mask-paint-survives-while-a-circular-reference-reports-an-omission
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='100' height='40'><defs>"
                    "<mask id='gray'><rect width='50' height='40' fill='#808080'/></mask>"
                    "<mask id='fade' mask-type='alpha'><rect width='50' height='40' opacity='.5'/></mask>"
                    "<mask id='translucent' mask-type='alpha'><rect width='50' height='40' fill-opacity='.5'/></mask>"
                    "<mask id='cycle'><rect width='50' height='40' fill='white' mask='url(#cycle)'/></mask>"
                    "</defs><rect width='44' height='40' fill='#407d88' mask='url(#gray)'/>"
                    "<rect width='41' height='38' fill='#407d88' mask='url(#fade)'/>"
                    "<rect width='43' height='38' fill='#407d88' mask='url(#translucent)'/>"
                    "<rect width='39' height='34' fill='#407d88' mask='url(#cycle)'/>"
                    "<rect x='70' width='30' height='40' fill='#ad7c24'/></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))
        types (map first (records bytes))]
    (is (= 2 (count warnings)))
    (is (some #(str/includes? % "circular SVG mask references") warnings))
    (is (= 3 (count (filter #{(emf/record-types :alpha-blend)} types))))
    (is (= 1 (count (filter #{(emf/record-types :fill-path)} types))))))

(deftest soft-masks-apply-after-the-matte-and-contents-have-composited
  (let [source [:svg {:width 96 :height 20 :overflow "visible"}
                [:defs
                 [:mask {:id "alpha" :mask-type "alpha" :maskUnits "userSpaceOnUse"
                         :x 0 :y 0 :width 20 :height 20}
                  [:g {:opacity ".5"}
                   [:rect {:x 2 :width 16 :height 20 :fill "black"}]
                   [:rect {:x 5 :width 15 :height 20 :fill "white"}]]]
                 [:mask {:id "luma" :maskUnits "userSpaceOnUse" :x 24 :y 0 :width 20 :height 20}
                  [:rect {:x 24 :width 20 :height 20 :fill "#808080"}]
                  [:rect {:x 27 :width 4 :height 20 :fill "black" :fill-opacity ".5"}]
                  [:rect {:x 33 :width 4 :height 20 :fill "black"}]]
                 [:mask {:id "linear" :color-interpolation "linearRGB"
                         :maskUnits "userSpaceOnUse" :x 48 :y 0 :width 20 :height 20}
                  [:rect {:x 48 :width 20 :height 20 :fill "#808080"}]]
                 [:mask {:id "raster" :mask-type "alpha" :maskUnits "userSpaceOnUse" :x 72 :y 0 :width 20 :height 20}
                  [:image {:href "mask-image" :x 72 :width 20 :height 20 :preserveAspectRatio "none"}]]]
                [:g {:mask "url(#alpha)"}
                 [:rect {:width 24 :height 20 :fill "#ff0000"}]
                 [:rect {:x 6 :width 20 :height 20 :fill "#0000ff"}]]
                [:rect {:x 24 :width 20 :height 20 :fill "#00ff00" :mask "url(#luma)"}]
                [:rect {:x 48 :width 20 :height 20 :fill "#00ff00" :mask "url(#linear)"}]
                [:rect {:x 72 :width 20 :height 20 :fill "#ff0000" :mask "url(#raster)"}]]
        reject! #(throw (js/Error. %))
        scene (emf-svg/scene source reject! emf-svg/measure-text)
        groups (emf-clip/prepare scene reject! emf-svg/measure-text)
        image {:width 2 :height 1 :rgba (js/Uint8ClampedArray. #js [255 255 255 0 0 0 0 128])}
        [alpha luma linear raster] (map #(emf-bitmap/prepare-group % {"mask-image" image} reject!) groups)]
    (is (= (repeat 4 :soft-mask) (map :kind groups)))
    (is (= [2 0 20 20] (:bounds alpha)))
    (is (= [0 0 0 0] (pixel-at alpha [1 10]) (pixel-at alpha [20 10])))
    (is (= [128 0 0 128] (pixel-at alpha [4 10])))
    (is (= [0 0 128 128] (pixel-at alpha [8 10])))
    (is (= [0 0 128 128] (pixel-at alpha [19 10])))
    (is (= [0 128 0 128] (pixel-at luma [25 10])))
    (is (= [0 64 0 64] (pixel-at luma [29 10])))
    (is (= [0 0 0 0] (pixel-at luma [35 10])))
    (is (= [0 55 0 55] (pixel-at linear [55 10])))
    (is (= [0 0 0 0] (pixel-at raster [74 10])))
    (is (= [128 0 0 128] (pixel-at raster [90 10])))))

(deftest svg-patterns-repeat-in-their-own-space-and-retain-transparent-gaps
  (let [source [:svg {:width 270 :height 100 :viewBox "0 0 270 100" :overflow "visible"}
                [:defs
                 [:pattern {:id "blocks" :patternUnits "userSpaceOnUse" :x 5 :y 7 :width 20 :height 15 :fill "#407d88"}
                  [:rect {:x 2 :y 3 :width 3 :height 4}]]
                 [:pattern {:id "shift" :href "#blocks" :patternTransform "translate(1,2)" :opacity 0}]
                 [:pattern {:id "mapped" :x 0.1 :y 0.1 :width 0.2 :height 0.25 :viewBox "0 0 20 20"}
                  [:rect {:width 5 :height 5 :fill "#69517e"}]]
                 [:pattern {:id "nested" :patternUnits "userSpaceOnUse" :width 40 :height 15}
                  [:rect {:width 40 :height 15 :fill "url(#shift)"}]]]
                [:path {:d "M20 20H120V80H20Z M45 24H58V33H45Z" :fill-rule "evenodd" :fill "url(#shift)"}]
                [:rect {:x 150 :y 20 :width 100 :height 60 :fill "url(#mapped)"}]
                [:path {:d "M17 83H110V96H17Z" :fill "url(#nested)"}]]
        warn! (fn [message] (throw (js/Error. message)))
        scene (emf-svg/scene source warn! (constantly {}))
        paint (partial shade-at (emf-clip/prepare scene warn! (constantly {})))
        edges (mapcat v/polygon-edges (emf-clip/painted-polygons scene))]
    (is (= [64 125 136] (paint [29 28]) (paint [69 43]) (paint [29 89])))
    (is (nil? (paint [49 28])) "The compound aperture clips the hatch")
    (is (nil? (paint [26 28])) "Ink covers only the marks within each tile")
    (is (= [105 81 126] (paint [164 28])) "ViewBox centres within the physical tile aspect ratio")
    (is (nil? (paint [161 28])))
    (is (v/inside-polygon? edges [29 28]))
    (is (not (v/inside-polygon? edges [26 28])))
    (is (not (v/inside-polygon? edges [49 28])))))

(deftest translucent-pattern-composites-overlapping-marks-before-applying-paint-opacity
  (let [source [:svg {:width 40 :height 36 :overflow "visible"}
                [:defs
                 [:pattern {:id "tile" :patternUnits "userSpaceOnUse" :width 20 :height 20}
                  [:rect {:y 2 :width 16 :height 8 :fill "#ff0000"}]
                  [:rect {:x 6 :width 6 :height 16 :fill "#0000ff"}]]]
                [:rect {:width 40 :height 20 :fill "url(#tile)" :fill-opacity "50%"}]
                [:path {:d "M0 29H40" :fill "none" :stroke "url(#tile)" :stroke-width 10 :stroke-opacity ".25"}]]
        reject! (fn [message] (throw (js/Error. message)))
        scene (emf-svg/scene source reject! (constantly {}))
        [fill stroke :as ink] (emf-clip/prepare scene reject! (constantly {}))
        sample (fn [item] (partial pixel-at (emf-bitmap/prepare-group item {} reject!)))
        fill-pixel (sample fill)
        stroke-pixel (sample stroke)]
    (is (= [:opacity-group :opacity-group] (mapv :kind ink)))
    (is (= [128 0 0 128] (fill-pixel [3 6]) (fill-pixel [23 6])))
    (is (= [0 0 128 128] (fill-pixel [8 6]) (fill-pixel [28 6])))
    (is (= [0 0 0 0] (fill-pixel [18 6]) (fill-pixel [3 16])))
    (is (= [64 0 0 64] (stroke-pixel [3 26])))
    (is (= [0 0 64 64] (stroke-pixel [8 26])))))

(deftest unsupported-patterns-report-omitted-paint-and-keep-the-stroke
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='60' height='60'>"
                    "<defs><pattern id='dense' patternUnits='userSpaceOnUse' width='.01' height='.01'><rect width='1' height='1'/></pattern>"
                    "<pattern id='cycle' href='#cycle'/></defs>"
                    "<rect x='5' y='5' width='30' height='30' fill='url(#dense)' stroke='#407d88'/>"
                    "<rect x='10' y='40' width='12' height='12' fill='url(#cycle)' stroke='#69517e'/></svg>")
        {:keys [bytes warnings]} (emf/export (svg/read source))
        strokes (filter #(= (emf/record-types :stroke-path) (first %)) (records bytes))]
    (is (some #(str/includes? % "exceeding the vector tile limit") warnings))
    (is (some #(str/includes? % "circular SVG pattern references") warnings))
    (is (= 2 (count strokes)))))

(deftest abutting-pattern-tiles-have-one-continuous-fill-per-colour-layer
  (let [source [:svg {:width 50 :height 40 :overflow "visible"}
                [:defs
                 [:pattern {:id "horizontal" :patternUnits "userSpaceOnUse" :width 10 :height 10}
                  [:rect {:width 10 :height 10 :fill "#e9f3ef"}]
                  [:path {:d "M-1 5H11" :stroke "#407d88" :stroke-width 2}]]]
                [:rect {:width 50 :height 40 :fill "url(#horizontal)"}]]
        warn! (fn [warning] (throw (js/Error. warning)))
        paths (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))]
    (is (= ["#e9f3ef" "#407d88"] (mapv #(get-in % [:style :fill]) paths)))
    (is (= [1 4] (mapv #(count (filter (comp #{:close} first) (:segments %))) paths)))
    (doseq [x [9.999 10 10.001 29.999 30 30.001]]
      (is (= [64 125 136] (shade-at paths [x 5])))
      (is (= [233 243 239] (shade-at paths [x 10]))))))

(deftest fitted-svg-dashes-respect-phase-and-closed-seams
  (let [line {:points [[0 0] [40 0]]}
        style {:stroke-dasharray [8 4] :stroke-dashoffset 3}
        pieces #(mapv :points (stroke/dashed-contours [%1] %2))]
    (is (= [[[0 0] [5 0]] [[9 0] [17 0]] [[21 0] [29 0]] [[33 0] [40 0]]]
           (pieces line style)))
    (is (= [[[10 0] [26 0]]]
           (pieces line (assoc style :stroke-dasharray [8 12] :stroke-dashoffset -5 :stroke-path-length 20))))
    (is (= [[[3 0]] [[10 0]] [[17 0]] [[24 0]] [[31 0]] [[38 0]]]
           (pieces line {:stroke-dasharray [0 7] :stroke-dashoffset 4})))
    (is (= [[[0 0] [8 0]] [[20 0] [28 0]]]
           (pieces line {:stroke-dasharray [8 12] :stroke-dashoffset 0})))
    (is (= [[[0 0]] [[10 0]] [[20 0]] [[30 0]]]
           (pieces line {:stroke-dasharray [0 10] :stroke-dashoffset 0})))
    (is (= [[[0 0]]] (pieces {:points [[0 0] [0 0]]} style)))
    (let [box {:points [[0 0] [10 0] [10 10] [0 10]] :closed? true}]
      (is (= [[[10 6] [10 10] [4 10]] [[0 6] [0 0] [8 0]]]
             (pieces box {:stroke-dasharray [10 8] :stroke-dashoffset 2}))))))

(deftest clipped-gradient-dashes-are-painted-vector-outlines
  (let [warnings (atom [])
        warn! (fn [error] (swap! warnings conj error) nil)
        source [:svg {:width 100 :height 60 :viewBox "0 0 100 60" :overflow "visible"}
                [:defs
                 [:clipPath {:id "window"} [:rect {:x 15 :y 8 :width 66 :height 45}]]
                 [:linearGradient {:id "ink" :gradientUnits "userSpaceOnUse" :x1 0 :x2 100}
                  [:stop {:offset 0 :stop-color "#ff0000"}]
                  [:stop {:offset 1 :stop-color "#0000ff"}]]]
                [:path {:d "M0 25H100" :fill "none" :stroke "url(#ink)" :stroke-width 6
                        :clip-path "url(#window)" :stroke-dasharray "12 8" :stroke-dashoffset 5}]
                [:path {:d "M23 39L63 39" :fill "none" :stroke "#296659" :stroke-width 4
                        :stroke-linecap "round" :stroke-dasharray "0 10" :stroke-dashoffset 3}]]
        shapes (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))
        [clipped dots] shapes
        gradient-at (partial shade-at (:items clipped))]
    (is (empty? @warnings))
    (is (= :clip (:kind clipped)))
    (is (nil? (gradient-at [14 25])))
    (is (nil? (gradient-at [29 25])))
    (is (nil? (gradient-at [50 21])))
    (is (nil? (gradient-at [81.5 25])))
    (is (every? #(< (abs %) 4) (map - [204 0 51] (gradient-at [20 25]))))
    (is (every? #(< (abs %) 4) (map - [102 0 153] (gradient-at [60 25]))))
    (is (= [41 102 89] (shade-at [dots] [30 39])))
    (is (nil? (shade-at [dots] [33 39])))))

(deftest square-dash-caps-follow-the-path-and-stroke-can-paint-under-fill
  (let [source [:svg {:width 100 :height 60 :viewBox "0 0 100 60" :overflow "visible"}
                [:defs
                 [:linearGradient {:id "ink"} [:stop {:stop-color "#236E77"}]]]
                [:path {:d "M10 10L30 30" :fill "none" :stroke "#296659" :stroke-width 6
                        :stroke-linecap "square" :stroke-dasharray "0 40"}]
                [:path {:d "M45 15H75V45H45Z" :fill "#E6EEE7" :stroke "url(#ink)"
                        :stroke-width 6 :paint-order "stroke fill"}]]
        warn! (fn [warning] (throw (js/Error. warning)))
        [dot stroke fill] (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))]
    (is (= [41 102 89] (shade-at [dot] [14 10])))
    (is (nil? (shade-at [dot] [13 13])))
    (is (= [35 110 119] (shade-at [stroke fill] [44 30])))
    (is (= [230 238 231] (shade-at [stroke fill] [46 30])))))

(deftest vector-shades-follow-the-gradient-axis-and-respect-a-hole
  (let [warnings (atom [])
        warn! #(swap! warnings conj %)
        source [:svg {:width 100 :height 60 :viewBox "0 0 100 60" :overflow "visible"}
                [:defs
                 [:linearGradient {:id "base"}
                  [:stop {:offset 0 :stop-color "#ff0000"}]
                  [:stop {:offset 1 :stop-color "#0000ff"}]]
                 [:linearGradient {:id "reverse" :href "#base" :gradientTransform "translate(1 0) scale(-1 1)"}]]
                [:path {:d "M0 0H100V60H0Z M40 20H60V40H40Z" :fill "url(#reverse)" :fill-rule "evenodd"}]]
        shapes (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))
        colour-at (partial shade-at shapes)]
    (is (empty? @warnings))
    (is (< 45 (count shapes) 75))
    (is (nil? (colour-at [50 30])) "The hole remains transparent")
    (is (every? #(< (abs %) 4) (map - [64 0 191] (colour-at [25 30]))))
    (is (every? #(< (abs %) 4) (map - [191 0 64] (colour-at [75 30]))))))

(deftest gradient-colours-use-the-referenced-gradients-interpolation-space
  (let [source [:svg {:width 200 :height 40 :viewBox "0 0 200 40" :overflow "visible"}
                [:defs
                 [:linearGradient {:id "light" :gradientUnits "userSpaceOnUse" :x2 100
                                   :color-interpolation "linearRGB" :spreadMethod "reflect"}
                  [:stop {:offset 0 :stop-color "#000000"}]
                  [:stop {:offset 1 :stop-color "#ffffff"}]]
                 [:linearGradient {:id "srgb" :href "#light"}]]
                [:rect {:width 199 :height 18 :fill "url(#light)"}]
                [:rect {:y 20 :width 199 :height 18 :fill "url(#srgb)"}]]
        warn! (fn [warning] (throw (js/Error. warning)))
        shapes (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))]
    (doseq [[point expected] [[[1 8] 25] [[18 8] 118] [[50 8] 188]
                              [[90 8] 243] [[182 8] 118]
                              [[18 28] 46] [[50 28] 128] [[182 28] 46]]
            :let [actual (shade-at shapes point)]]
      (is (and actual (every? #(<= (abs (- % expected)) 3) actual))
          (str point " has RGB " actual " near " expected)))))

(deftest radial-shades-follow-the-focal-circle-and-keep-hard-stops
  (let [warnings (atom [])
        warn! #(swap! warnings conj %)
        source [:svg {:width 100 :height 60 :viewBox "0 0 100 60" :overflow "visible"}
                [:defs
                 [:radialGradient {:id "base" :gradientUnits "userSpaceOnUse"
                                   :cx 50 :cy 30 :r 35 :fx 35 :fr 6}
                  [:stop {:offset 0 :stop-color "#ffffff"}]
                  [:stop {:offset 0.5 :stop-color "#ff0000"}]
                  [:stop {:offset 0.5 :stop-color "#0000ff"}]
                  [:stop {:offset 1 :stop-color "#8000ff"}]]
                 [:radialGradient {:id "shift" :href "#base" :gradientTransform "translate(5,0)"}]]
                [:path {:d "M0 0H100V60H0Z M54 24H64V36H54Z" :fill "url(#shift)" :fill-rule "evenodd"}]]
        shapes (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))
        colour-at (partial shade-at shapes)]
    (is (empty? @warnings))
    (is (= [255 255 255] (colour-at [40 30])) "The focal circle keeps its exact colour")
    (is (= [128 0 255] (colour-at [10 30])) "The last stop fills beyond the outer circle")
    (is (nil? (colour-at [58 30])) "Every layer retains the hole")
    (is (every? #(< (abs %) 4) (map - [255 128 128] (colour-at [30.5 30]))))
    (is (every? #(< (abs %) 4) (map - [64 0 255] (colour-at [23.5 30]))))
    (is (> (first (colour-at [27.15 30])) 245) "The approach to the half-way stop is still red")
    (is (= 255 (peek (colour-at [26.85 30]))) "The next band starts at the same half-way stop")))

(deftest transparent-hard-stops-cut-vector-openings-in-linear-and-radial-gradients
  (let [source [:svg {:width 180 :height 90 :viewBox "0 0 180 90" :overflow "visible"}
                [:defs
                 [:linearGradient {:id "stripes" :gradientUnits "userSpaceOnUse" :x1 0 :x2 40 :spreadMethod "reflect"}
                  [:stop {:offset 0 :stop-color "#407d88"}]
                  [:stop {:offset 0.25 :stop-color "#407d88"}]
                  [:stop {:offset 0.25 :stop-color "transparent"}]
                  [:stop {:offset 0.75 :stop-opacity 0}]
                  [:stop {:offset 0.75 :stop-color "#ad7c24"}]
                  [:stop {:offset 1 :stop-color "#ad7c24"}]]
                 [:radialGradient {:id "rings" :gradientUnits "userSpaceOnUse" :cx 125 :cy 45 :fr 8 :r 40}
                  [:stop {:offset 0 :stop-opacity 0}]
                  [:stop {:offset 0.2 :stop-opacity 0}]
                  [:stop {:offset 0.2 :stop-color "#407d88"}]
                  [:stop {:offset 0.5 :stop-color "#407d88"}]
                  [:stop {:offset 0.5 :stop-opacity 0}]
                  [:stop {:offset 0.75 :stop-opacity 0}]
                  [:stop {:offset 0.75 :stop-color "#ad7c24"}]
                  [:stop {:offset 1 :stop-color "#ad7c24"}]]]
                [:rect {:width 80 :height 45 :fill "url(#stripes)"}]
                [:path {:d "M0 65H80" :stroke "url(#stripes)" :stroke-width 7}]
                [:rect {:x 85 :width 92 :height 90 :fill "url(#rings)"}]]
        warn! #(throw (js/Error. %))
        scene (emf-svg/scene source warn! (constantly {}))
        shapes (emf-clip/prepare scene warn! (constantly {}))
        shade (partial shade-at shapes)
        teal [64 125 136]
        ochre [173 124 36]]
    (doseq [y [20 65]
            [x expected] [[4 teal] [20 nil] [35 ochre] [45 ochre] [60 nil] [76 teal]]]
      (is (= expected (shade [x y])) (str [x y])))
    (doseq [[x expected] [[125 nil] [140 teal] [150 nil] [160 ochre] [172 ochre]]]
      (is (= expected (shade [x 45])) (str [x 45])))))

(deftest periodic-svg-gradients-extend-on-both-sides-of-the-original-band
  (let [source [:svg {:width 114 :height 100 :viewBox "0 0 114 100" :overflow "visible"}
                [:defs
                 [:linearGradient {:id "repeat" :gradientUnits "userSpaceOnUse" :x1 30 :x2 50 :spreadMethod "repeat"}
                  [:stop {:offset 0.2 :stop-color "#ff0000"}]
                  [:stop {:offset 0.8 :stop-color "#0000ff"}]]
                 [:linearGradient {:id "reflect" :href "#repeat" :spreadMethod "reflect"}]
                 [:radialGradient {:id "radial" :gradientUnits "userSpaceOnUse" :cx 55 :cy 72 :r 20
                                   :fx 53 :fr 8 :spreadMethod "repeat"}
                  [:stop {:stop-color "#ff0000"}]
                  [:stop {:offset 1 :stop-color "#0000ff"}]]]
                [:rect {:width 114 :height 18 :fill "url(#repeat)"}]
                [:rect {:y 20 :width 114 :height 18 :fill "url(#reflect)"}]
                [:path {:d "M0 44H114V100H0Z M24 63H36V79H24Z" :fill-rule "evenodd" :fill "url(#radial)"}]]
        warn! (fn [warning] (throw (js/Error. warning)))
        shapes (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))
        colour-at (partial shade-at shapes)
        close? (fn [rgb point]
                 (when-let [actual (colour-at point)]
                   (every? #(< (abs %) 4) (map - rgb actual))))]
    (doseq [x [12 32 52 72 92 112]]
      (is (= [255 0 0] (colour-at [x 10]))))
    (is (= [0 0 255] (colour-at [29.9 10])))
    (is (= [255 0 0] (colour-at [30.1 10])))
    (doseq [x [12 52 92]] (is (= [0 0 255] (colour-at [x 29]))))
    (doseq [x [32 72 112]] (is (= [255 0 0] (colour-at [x 29]))))
    (is (close? [135 0 120] [53.5 72.5]))
    (is (close? [173 0 82] [79.5 72.5]))
    (is (close? [137 0 118] [95.5 72.5]))
    (is (nil? (colour-at [30 71])))))

(deftest an-excessively-dense-periodic-gradient-reports-an-omission
  (let [document (svg/read (str "<svg width='50' height='40' xmlns='http://www.w3.org/2000/svg'>"
                                "<defs><linearGradient id='shade' gradientUnits='userSpaceOnUse' x2='0.001' spreadMethod='repeat'>"
                                "<stop stop-color='red'/><stop offset='1' stop-color='blue'/></linearGradient></defs>"
                                "<path d='M5 5 H45 V35 H5 Z' fill='url(#shade)' stroke='#21773F'/></svg>"))
        {:keys [bytes warnings]} (emf/export document)
        types (map first (records bytes))]
    (is (some #(str/includes? % "repeating gradients with too many vector bands") warnings))
    (is (some #{(emf/record-types :stroke-path)} types))
    (is (not-any? #{(emf/record-types :fill-path)} types))))

(deftest radial-svg-degeneracy-and-unsupported-focus-preserve-other-artwork
  (let [source [:svg {:width 60 :height 30 :overflow "visible"}
                [:defs
                 [:radialGradient {:id "zero" :r 0}
                  [:stop {:offset 0 :stop-color "#ffffff"}]
                  [:stop {:offset 1 :stop-color "#225577"}]]
                 [:radialGradient {:id "equal" :r "50%" :fr "50%" :href "#zero"}]
                 [:radialGradient {:id "outside" :fx "120%" :href "#equal"}]]
                [:rect {:width 15 :height 15 :fill "url(#zero)"}]
                [:rect {:x 20 :width 15 :height 15 :fill "url(#equal)"}]
                [:rect {:x 40 :width 15 :height 15 :fill "url(#outside)" :stroke-width 1 :stroke "#21773f"}]]
        warnings (atom [])
        warn! (fn [warning] (swap! warnings conj warning) nil)
        shapes (emf-clip/prepare (emf-svg/scene source warn! (constantly {})) warn! (constantly {}))]
    (is (= ["SVG radial gradients with focal circles outside the outer circle"] @warnings))
    (is (= ["#225577" nil] (mapv #(get-in % [:style :fill]) shapes)))
    (is (= "#21773f" (get-in shapes [1 :style :stroke])))))

(deftest headless-raster-export-keeps-pixels-and-vector-chemistry
  (async done
    (let [files ["transparent-artwork.png" "offset-animation.gif" "transparent-artwork.webp" "placed-artwork.jpg"]
          objects (into {} (map-indexed (fn [index file]
                                          [(+ 6 index) (raster/from-bytes (fs/readFileSync (str "test/fixtures/transfer/" file)))]))
                        files)]
      (-> (emf/export-drawing (assoc ethanol :objects objects))
          (.then (fn [{:keys [bytes warnings]}]
                   (let [packets (records bytes)
                         alpha (keep (fn [[tag view]] (when (= tag 114) view)) packets)
                         rgb (keep (fn [[tag view]] (when (= tag 81) view)) packets)
                         png (first alpha)
                         gif (second alpha)
                         bitmap-offset (.getUint32 png 92 true)
                         ;; Known partial-coverage pixel in the PNG triangle.
                         pixel (+ bitmap-offset (* 4 (+ 6 (* 64 (- 40 7)))))]
                     (is (empty? warnings))
                     (is (= 3 (count alpha)))
                     (is (= 1 (count rgb)))
                     (is (= [49 50 20 103] (mapv #(.getUint8 png %) (range pixel (+ pixel 4)))))
                     (is (= [64 41] [(.getUint32 png 100 true) (.getUint32 png 104 true)]))
                     (is (= [20 18] [(.getUint32 gif 100 true) (.getUint32 gif 104 true)]))
                     (let [frame-pixel (+ (.getUint32 gif 92 true) (* 4 (+ 6 (* 20 (- 17 7)))))]
                       (is (= [0 0 255 255] (mapv #(.getUint8 gif %) (range frame-pixel (+ frame-pixel 4))))))
                     (is (some #{64} (map first packets))))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest export-images-inside-svg-viewports-with-opacity-and-clipping
  (async done
    (let [source (fs/readFileSync "test/fixtures/transfer/clipped-raster-artwork.svg" "utf8")]
      (-> (emf/export-drawing (svg/read source))
          (.then (fn [{:keys [bytes warnings]}]
                   (let [packets (records bytes)
                         [clipped turned :as images] (keep (fn [[tag view]] (when (= tag 114) view)) packets)
                         alphas (fn [view]
                                  (let [offset (.getUint32 view 92 true)
                                        length (.getUint32 view 96 true)]
                                    (map #(.getUint8 view %) (range (+ offset 3) (+ offset length) 4))))]
                     (is (empty? warnings))
                     (is (= 2 (count images)))
                     (is (= [0 179] [(apply min (alphas clipped)) (apply max (alphas clipped))]))
                     (is (= [0 255] [(apply min (alphas turned)) (apply max (alphas turned))]))
                     (is (> (.getUint32 turned 100 true) 64))
                     (is (some #{62 64} (map first packets))))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest failed-image-decode-keeps-the-vector-drawing
  (async done
    (let [png (fs/readFileSync "test/fixtures/transfer/transparent-artwork.png")
          damaged (raster/from-bytes (.subarray png 0 32))]
      (-> (emf/export-drawing (assoc-in ethanol [:objects 6] damaged))
          (.then (fn [{:keys [bytes warnings]}]
                   (let [types (map first (records bytes))]
                     (is (some #(str/includes? % "images that could not be decoded") warnings))
                     (is (some #{64} types))
                     (is (not-any? #{81 114} types)))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest palette-colours-survive-vector-and-chemdraw-exports
  (let [colours (into {} m/drawing-colours)
        gold (colours "Gold")
        teal (colours "Teal")
        vermilion (colours "Vermilion")
        leaf (colours "Leaf")
        document (-> (assoc ethanol :objects {6 {:kind :text :pos [36 25] :runs [{:text "EtOH" :face 1 :color "#000000"}]
                                                 :text "EtOH"}
                                             7 {:kind :arrow :from [32 0] :to [80 0]}})
                     (m/style-items #{[:nodes 3]} {:color vermilion})
                     (m/style-items #{[:bonds 5]} {:color gold})
                     (m/style-items #{[:objects 6]} {:color leaf})
                     (m/style-items #{[:objects 7]} {:color teal}))
        source (svg/write document)
        packets (records (emf/write document))
        paint (into #{} (keep (fn [[tag view]]
                                (case tag
                                  24 (.getUint32 view 8 true)
                                  39 (.getUint32 view 16 true)
                                  95 (.getUint32 view 40 true)
                                  nil))) packets)]
    (is (= ["#E54438" "#21773F" "#3B7E88" "#A86B00"] [vermilion leaf teal gold]))
    (is (nil? (get-in document [:bonds 4 :style])))
    (is (= document (svg/read source)))
    (doseq [colour [gold teal vermilion leaf]]
      (is (contains? paint (emf/color-ref colour))))
    (doseq [actual [(chemdraw/read (cdx/read (cdx/write (chemdraw/write document))))
                    (cdxml/read (cdxml/write document))]]
      (is (= (mapv str/lower-case [vermilion gold leaf teal])
             (mapv str/lower-case
                   [(get-in actual [:nodes 3 :style :color])
                    (get-in actual [:bonds 5 :style :color])
                    (get-in actual [:objects 6 :runs 0 :color])
                    (get-in actual [:objects 7 :style :color])]))))))
