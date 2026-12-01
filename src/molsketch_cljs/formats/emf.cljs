(ns molsketch-cljs.formats.emf
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.emf-bitmap :as bitmap]
            [molsketch-cljs.formats.emf-clip :as clipping]
            [molsketch-cljs.formats.emf-svg :as embedded-svg]
            [molsketch-cljs.raster-artwork :as raster]
            [molsketch-cljs.util :as v]))

(goog-define BROWSER_ONLY false)

(defonce ^:private outline-url (atom "third-party/emf-outlines.json"))
(defonce ^:private outline-request (atom nil))

(defn configure-outlines! [url]
  (reset! outline-url url)
  (reset! outline-request nil))

(defn- local-outlines []
  (when-not BROWSER_ONLY (js/require "../resources/public/third-party/emf-outlines.json")))

(defn- load-outlines []
  (or @outline-request
      (reset! outline-request
              (-> (if (or BROWSER_ONLY (exists? js/document))
                    (-> (js/fetch @outline-url)
                        (.then (fn [^js response]
                                 (if (.-ok response) (.json response)
                                   (throw (js/Error. "EMF font outlines are unavailable"))))))
                    (js/Promise.resolve (local-outlines)))
                  (.catch (fn [error] (reset! outline-request nil) (throw error)))))))

;; The reference device is 10 inches square at 3600 dpi. Logical positions
;; therefore have a resolution of 1/50 pt, independent of the output device.
(defn units [points] (js/Math.round (* 50 points)))

(def record-types
  {:header 1 :bezier-to 5 :eof 14 :background-mode 18 :fill-mode 19
   :text-align 22 :text-color 24 :move-to 27 :save-dc 33 :restore-dc 34 :world-transform 35
   :select-object 37 :brush 39 :delete-object 40 :ellipse 42
   :line-to 54 :miter-limit 58 :begin-path 59 :end-path 60 :close-figure 61 :fill-path 62
   :stroke-and-fill-path 63 :stroke-path 64 :select-clip-path 67 :stretch-dib 81
   :font 82 :text 84 :pen 95 :alpha-blend 114})

(defn packet [kind size]
  (let [bytes (js/Uint8Array. size)
        view (js/DataView. (.-buffer bytes))]
    (.setUint32 view 0 (record-types kind) true)
    (.setUint32 view 4 size true)
    [bytes view]))

(defn dwords! [view offset values]
  (doseq [[i value] (map-indexed vector values)]
    (.setUint32 view (+ offset (* i 4)) value true)))

(defn record [kind values]
  (let [[bytes view] (packet kind (+ 8 (* 4 (count values))))]
    (dwords! view 8 values)
    bytes))

(defn utf16! [view offset text]
  (dotimes [i (count text)]
    (.setUint16 view (+ offset (* i 2)) (.charCodeAt text i) true)))

(defn color-ref [color]
  (let [hex (case color "black" "#000000" "white" "#ffffff" color)
        hex (if (re-matches #"#[0-9a-fA-F]{3}" hex)
              (str "#" (apply str (mapcat #(repeat 2 %) (subs hex 1)))) hex)]
    (when-not (re-matches #"#[0-9a-fA-F]{6}" hex)
      (throw (ex-info "EMF requires a solid RGB color" {:color color})))
    (let [red (js/parseInt (subs hex 1 3) 16)
          green (js/parseInt (subs hex 3 5) 16)
          blue (js/parseInt (subs hex 5 7) 16)]
      (+ red (* 256 green) (* 65536 blue)))))

(defn paint? [color] (and color (not= color "none")))

(def null-brush 0x80000005)
(def null-pen 0x80000008)
(def system-font 0x8000000d)

(defn select-object [handle] (record :select-object [handle]))

(defn pen-record [{:keys [stroke stroke-width stroke-dasharray stroke-linecap stroke-linejoin]}]
  (let [dash-lengths (if (string? stroke-dasharray) (map js/parseFloat (str/split stroke-dasharray #"\s+")) stroke-dasharray)
        dashes (mapv #(max 1 (units %)) dash-lengths)
        cap (case stroke-linecap "round" 0 "square" 0x100 0x200)
        join (case stroke-linejoin "round" 0 "bevel" 0x1000 0x2000)
        style (bit-or 0x10000 cap join (if (seq dashes) 7 0))]
    (record :pen (into [1 0 0 0 0 style (max 1 (units stroke-width)) 0 (color-ref stroke) 0 (count dashes)] dashes))))

(defn- painted [{:keys [fill stroke] :as paint} records]
  (let [fill? (paint? fill)
        stroke? (paint? stroke)]
    (concat (when stroke? [(pen-record paint)])
            (when fill? [(record :brush [2 0 (color-ref fill) 0])])
            [(select-object (if stroke? 1 null-pen)) (select-object (if fill? 2 null-brush))]
            records
            (when stroke? [(select-object null-pen) (record :delete-object [1])])
            (when fill? [(select-object null-brush) (record :delete-object [2])]))))

(defn artwork-path [{:keys [bounds]} {:keys [fill stroke] :as paint} segments]
  (painted paint (concat [(record :begin-path [])] segments
                         [(record :end-path [])
                          (record (cond (and (paint? fill) (paint? stroke)) :stroke-and-fill-path
                                        (paint? fill) :fill-path :else :stroke-path) bounds)])))

(defn polyline-records [project points closed?]
  (concat [(record :move-to (project (first points)))]
          (map #(record :line-to (project %)) (rest points))
          (when closed? [(record :close-figure [])])))

(defn font-record [size family bold? italic?]
  (let [[bytes view] (packet :font 104)]
    (dwords! view 8 [3 (- (units size)) 0 0 0 (if bold? 700 400)])
    (.setUint8 view 32 (if italic? 1 0))
    (.setUint8 view 35 1) ; DEFAULT_CHARSET
    (utf16! view 40 (subs family 0 (min 31 (count family))))
    bytes))

(defn- text-advances [{:keys [width glyphs]}]
  (mapcat (fn [[a b]]
            (let [advance (- (units (:x b)) (units (:x a)))]
              (if (> (:character a) 0xffff) [0 advance] [advance])))
          (partition 2 1 (conj glyphs {:x width}))))

(defn text-records [{:keys [project bounds transformed?] :as frame}
                   {:keys [x y fill font-size] :as style} text]
  (let [{:keys [family bold? italic?]} (embedded-svg/font-settings style)
        {:keys [underline-box] :as measurement} (embedded-svg/measure-text style text)
        length (count text)
        dx-offset (+ 76 (* 4 (quot (inc length) 2)))
        [bytes view] (packet :text (+ dx-offset (* length 4)))]
    ;; Unit exScale/eyScale and explicit UTF-16 spacing array.
    (dwords! view 8 (concat bounds [(if transformed? 2 1) 0x3f800000 0x3f800000] (project [x y])
                            [length 76 0 0 0 -1 -1 dx-offset]))
    (utf16! view 76 text)
    (dwords! view dx-offset (text-advances measurement))
    (concat [(font-record font-size family bold? italic?)
             (select-object 3) (record :text-color [(color-ref fill)]) bytes
             (select-object system-font) (record :delete-object [3])]
            ;; Some readers implement live text without its font decoration flag.
            (when underline-box
              (let [corners (v/box-corners (into (first underline-box) (second underline-box)))]
                (artwork-path frame {:fill fill}
                              (polyline-records project (map #(v/translate [x y] %) corners) true)))))))

(defn- transform-record [{:keys [origin]} matrix]
  (let [[bytes view] (packet :world-transform 32)
        [a b c d x y] (embedded-svg/multiply origin matrix)]
    (doseq [[index value] (map-indexed vector [a b c d (* x 50) (* y 50)])]
      (.setFloat32 view (+ 8 (* 4 index)) value true))
    bytes))

(defn- segment-records [{:keys [project bounds]} segments]
  (map (fn [[command data]]
         (case command
           :move (record :move-to (project data))
           :line (record :line-to (project data))
           :cubic (record :bezier-to (concat bounds [3] (mapcat project data)))
           :close (record :close-figure [])))
       segments))

(defn- bitmap-record [project {:keys [bounds width height ^js pixels]}]
  (let [[left top right bottom] bounds
        [x y] (project [left top])
        [right bottom] (project [right bottom])
        draw-width (max 1 (- right x)) draw-height (max 1 (- bottom y))
        bounds [x y (+ x draw-width) (+ y draw-height)]
        alpha? (.some pixels #(not= 255 (unsigned-bit-shift-right % 24)))
        channels (if alpha? 4 3)
        stride (* 4 (js/Math.ceil (/ (* width channels) 4)))
        raster-length (* height stride)
        info-offset (if alpha? 108 80)
        bits-offset (+ info-offset 40)
        [bytes view] (packet (if alpha? :alpha-blend :stretch-dib) (+ bits-offset raster-length))]
    (dwords! view 8
             (concat bounds
                     (if alpha?
                       ;; AC_SRC_OVER, source constant alpha of 255, AC_SRC_ALPHA.
                       [x y draw-width draw-height 0x01ff0000 0 0
                        0x3f800000 0 0 0x3f800000 0 0 0 0
                        info-offset 40 bits-offset raster-length width height]
                       [x y 0 0 width height info-offset 40 bits-offset raster-length
                        0 0x00cc0020 draw-width draw-height])))
    ;; BITMAPINFOHEADER, planes=1, BI_RGB. Rows run bottom to top.
    (dwords! view info-offset [40 width height (bit-or 1 (bit-shift-left (* 8 channels) 16)) 0 0 0 0 0 0])
    (dotimes [row height]
      (let [source-row (* (- height row 1) width)
            first-byte (+ bits-offset (* row stride))]
        (dotimes [column width]
          (let [pixel (aget pixels (+ source-row column))
                offset (+ first-byte (* column channels))]
            (if alpha?
              (.setUint32 view offset pixel true)
              (do (aset bytes offset (bit-and pixel 255))
                  (aset bytes (+ 1 offset) (bit-and (unsigned-bit-shift-right pixel 8) 255))
                  (aset bytes (+ 2 offset) (bit-and (unsigned-bit-shift-right pixel 16) 255))))))))
    bytes))

(defn- bitmap-records [{:keys [page-project] :as frame} bitmap]
  (let [identity embedded-svg/identity-matrix]
    [(transform-record (assoc frame :origin identity) identity)
     (bitmap-record page-project bitmap)]))

(defn- embedded-records [{:keys [page-project images sampled-paint! warn!] :as frame}
                         {:keys [kind matrix style segments text paths items] :as item}]
  (case kind
    :path (let [evenodd? (= "evenodd" (:fill-rule style))]
            (concat [(transform-record frame matrix)]
                    (when evenodd? [(record :fill-mode [1])])
                    (artwork-path frame style (segment-records frame segments))
                    (when evenodd? [(record :fill-mode [2])])))
    :text (cons (transform-record frame matrix) (text-records frame style text))
    :image (when-let [placed (bitmap/prepare-image item images warn!)]
             (bitmap-records frame placed))
    :sampled-paint (do (sampled-paint! (:effect item))
                       (bitmap-records frame (bitmap/prepare-paint item warn!)))
    (:svg-shadow :svg-blur) (when-let [placed (bitmap/prepare-convolution item images warn!)]
                             (sampled-paint! (if (= kind :svg-shadow) :shadow :blur))
                             (bitmap-records frame placed))
    :svg-color-filter (when-let [placed (bitmap/prepare-color-filter item images warn!)]
                        (sampled-paint! :color-filter)
                        (bitmap-records frame placed))
    (:opacity-group :soft-mask) (when-let [placed (bitmap/prepare-group item images warn!)]
                     (sampled-paint! (if (= kind :soft-mask) :mask (get item :effect :group)))
                     (bitmap-records frame placed))
    :clip (let [identity embedded-svg/identity-matrix
                untransformed (transform-record (assoc frame :origin identity) identity)
                contours (mapcat (fn [{:keys [matrix segments]}]
                                   (segment-records (assoc frame :project #(page-project (embedded-svg/project matrix %)))
                                                    segments))
                                 paths)]
            (concat [(record :save-dc []) untransformed (record :fill-mode [(if (= "evenodd" (:rule (first paths))) 1 2)])
                     (record :begin-path [])]
                    contours [(record :end-path []) (record :select-clip-path [1]) (record :fill-mode [2])]
                    (mapcat #(embedded-records frame %) items)
                    [(record :restore-dc [-1])]))))

(defn- svg-records [{:keys [warn!] :as frame} node]
  (let [items (clipping/prepare (embedded-svg/scene node warn! embedded-svg/measure-text {:stroke-box clipping/stroke-box})
                                warn! embedded-svg/measure-text
                                (select-keys frame [:outline-fonts :need-outlines!]))
        local-frame (assoc frame :page-project (:project frame) :project #(mapv units %) :transformed? true)]
    (when (seq items)
      (concat [(record :save-dc [])]
              (mapcat #(embedded-records local-frame %) items)
              [(record :restore-dc [-1])]))))

(defn artwork-records [frame [tag & content :as node]]
  (if (keyword? tag)
    (let [[attrs children] (if (map? (first content)) [(first content) (rest content)] [{} content])]
      (case tag
        :g (if (some attrs [:data-svg-artwork :data-math-formula :data-curve-hatch :data-curve-shade])
             (svg-records frame node)
             (mapcat #(artwork-records frame %) children))
        :text (if (:transform attrs)
                (svg-records frame (into [tag attrs] (mapcat #(if (seq? %) % [%])) children))
                (mapcat #(artwork-records frame %) children))
        :image (svg-records frame node)
        :tspan (text-records frame attrs (first children))
        :line (let [{:keys [x1 y1 x2 y2]} attrs]
                (artwork-path frame attrs (polyline-records (:project frame) [[x1 y1] [x2 y2]] false)))
        :circle (let [{:keys [cx cy r]} attrs project (:project frame)]
                  (painted attrs [(record :ellipse (concat (project [(- cx r) (- cy r)])
                                                           (project [(+ cx r) (+ cy r)])))]))
        (:polygon :polyline)
        (let [points (partition 2 (map js/parseFloat (str/split (:points attrs) #"[,\s]+")))]
          (artwork-path frame attrs (polyline-records (:project frame) points (= tag :polygon))))
        :path (artwork-path frame attrs (segment-records frame (embedded-svg/path-segments (:d attrs))))
        (throw (ex-info "Unsupported artwork in the EMF export" {:element tag}))))
    (mapcat #(artwork-records frame %) node)))

(defn- encode [document structure images outlines]
  (let [{:keys [left top width height]} (drawing/export-frame document)
        bounds [0 0 (units width) (units height)]
        omitted (volatile! #{})
        sampled-paints (volatile! #{})
        needs-outlines (volatile! false)
        frame {:bounds bounds :origin (embedded-svg/translation (- left) (- top)) :images images
               :outline-fonts outlines :need-outlines! #(vreset! needs-outlines true)
               :sampled-paint! #(vswap! sampled-paints conj %)
               :project (fn [[x y]] [(units (- x left)) (units (- y top))])
               :warn! (fn [description] (vswap! omitted conj description) nil)}
        physical (fn [pt] (js/Math.round (* pt (/ 2540 72))))
        records (into [(record :background-mode [1]) (record :fill-mode [2])
                       (record :text-align [24]) (record :miter-limit [4])]
                      (concat (artwork-records frame structure) [(record :eof [0 16 20])]))
        size (+ 108 (reduce + (map #(.-length %) records)))
        header (record :header (concat bounds [0 0 (physical width) (physical height)
                                               0x464d4520 0x10000 size (inc (count records))
                                               4 0 0 0 36000 36000 254 254 0 0 0 254000 254000]))
        file (js/Uint8Array. size)]
    (reduce (fn [offset bytes] (.set file bytes offset) (+ offset (.-length bytes))) 0 (cons header records))
    (cond-> {:bytes file
             :warnings (cond-> []
                         (@sampled-paints :gradient) (conj "EMF sampled partly transparent SVG gradients into transparent images. Save SVG to retain the vector gradients.")
                         (@sampled-paints :solid) (conj "EMF sampled partly transparent SVG solid paint into transparent images. Save SVG to retain the vector artwork.")
                         (@sampled-paints :pattern) (conj "EMF composited translucent SVG patterns into transparent images. Save SVG to retain the vector patterns.")
                         (@sampled-paints :group) (conj "EMF composited SVG opacity groups into transparent images. Save SVG to retain their vector artwork.")
                         (@sampled-paints :mask) (conj "EMF composited soft SVG masks into transparent images. Save SVG to retain their vector artwork.")
                         (@sampled-paints :shadow) (conj "EMF sampled SVG drop shadows into transparent images. The source artwork stays vector where supported.")
                         (@sampled-paints :blur) (conj "EMF sampled SVG blurs into transparent images. Save SVG to retain the vector artwork.")
                         (@sampled-paints :color-filter) (conj "EMF sampled SVG colour filters into transparent images. Save SVG to retain the vector artwork.")
                         (seq @omitted) (conj (str "EMF could not fully preserve " (str/join ", " (sort @omitted))
                                                   ". Save SVG for the complete artwork.")))}
      @needs-outlines (assoc :needs-outlines? true))))

(defn export
  "Encode vector artwork synchronously. Use export-drawing to also decode embedded bitmaps."
  [document]
  (encode document (drawing/structure document) {} (or (local-outlines) #js {})))

(defn export-drawing [document]
  (let [structure (drawing/structure document)
        sources (raster/image-urls structure)]
    (-> (js/Promise.all (into-array (map (fn [source] (.then (bitmap/load-image source) #(vector source %))) sources)))
        (.then (fn [images]
                 (let [images (into {} (array-seq images))
                       result (encode document structure images nil)]
                   (if (:needs-outlines? result)
                     (.then (load-outlines) #(encode document structure images %)
                            (fn [_] (encode document structure images #js {})))
                     result)))))))

(defn write [document] (:bytes (export document)))
