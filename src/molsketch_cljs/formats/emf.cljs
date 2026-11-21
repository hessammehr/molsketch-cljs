(ns molsketch-cljs.formats.emf
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.typography :as typography]))

;; The reference device is 10 inches square at 3600 dpi. Logical positions
;; therefore have a resolution of 1/50 pt, independent of the output device.
(defn units [points] (js/Math.round (* 50 points)))

(def record-types
  {:header 1 :bezier-to 5 :eof 14 :background-mode 18 :fill-mode 19
   :text-align 22 :text-color 24 :move-to 27 :select-object 37 :brush 39 :delete-object 40 :ellipse 42
   :line-to 54 :miter-limit 58 :begin-path 59 :end-path 60 :close-figure 61 :fill-path 62
   :stroke-and-fill-path 63 :stroke-path 64 :font 82 :text 84 :pen 95})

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

(defn pen-record [{:keys [stroke stroke-width stroke-dasharray]}]
  (let [dashes (when stroke-dasharray (mapv #(max 1 (units (js/parseFloat %))) (str/split stroke-dasharray #"\s+")))
        ;; PS_GEOMETRIC | PS_ENDCAP_FLAT | PS_JOIN_MITER.
        style (bit-or 0x00012200 (if (seq dashes) 7 0))]
    (record :pen (into [1 0 0 0 0 style (max 1 (units stroke-width)) 0 (color-ref stroke) 0 (count dashes)] dashes))))

(defn artwork-path [{:keys [bounds]} {:keys [fill stroke] :as paint} segments]
  (let [fill? (paint? fill)
        stroke? (paint? stroke)]
    (concat (when stroke? [(pen-record paint)])
            (when fill? [(record :brush [2 0 (color-ref fill) 0])])
            [(select-object (if stroke? 1 null-pen)) (select-object (if fill? 2 null-brush))
             (record :begin-path [])]
            segments
            [(record :end-path [])
             (record (cond (and fill? stroke?) :stroke-and-fill-path fill? :fill-path :else :stroke-path) bounds)]
            (when stroke? [(select-object null-pen) (record :delete-object [1])])
            (when fill? [(select-object null-brush) (record :delete-object [2])]))))

(defn polyline-records [project points closed?]
  (concat [(record :move-to (project (first points)))]
          (map #(record :line-to (project %)) (rest points))
          (when closed? [(record :close-figure [])])))

(defn cubic-records [{:keys [project bounds]} path]
  ;; Arrow artwork uses one move, followed by absolute cubic segments.
  (let [[_ x y & segments] (str/split path #"\s+")
        point (fn [[x y]] (project [(js/parseFloat x) (js/parseFloat y)]))]
    (cons (record :move-to (point [x y]))
          (for [[command & coords] (partition-all 7 segments)]
            (case command
              "Z" (record :close-figure [])
              "C" (record :bezier-to (concat bounds [3] (mapcat point (partition 2 coords))))
              (throw (ex-info "Unsupported path command in EMF export" {:command command})))))))

(defn font-record [size family bold? italic? underline?]
  (let [[bytes view] (packet :font 104)]
    (dwords! view 8 [3 (- (units size)) 0 0 0 (if bold? 700 400)])
    (.setUint8 view 32 (if italic? 1 0))
    (.setUint8 view 33 (if underline? 1 0))
    (.setUint8 view 35 1) ; DEFAULT_CHARSET
    (utf16! view 40 (subs family 0 (min 31 (count family))))
    bytes))

(defn text-advances [style text]
  (let [{:keys [width glyphs]} (typography/measure-run style {:text text})]
    (mapcat (fn [[a b]]
              (let [advance (- (units (:x b)) (units (:x a)))]
                (if (> (:character a) 0xffff) [0 advance] [advance])))
            (partition 2 1 (conj glyphs {:x width})))))

(defn text-records [{:keys [project bounds]}
                   {:keys [x y fill font-size font-family font-weight font-style text-decoration]} text]
  (let [family (first (str/split font-family #",\s*"))
        bold? (= font-weight "bold")
        italic? (= font-style "italic")
        style {:font (str family (when bold? " Bold") (when italic? " Italic")) :font-size font-size}
        length (count text)
        dx-offset (+ 76 (* 4 (quot (inc length) 2)))
        [bytes view] (packet :text (+ dx-offset (* length 4)))]
    ;; GM_COMPATIBLE, unit exScale/eyScale, explicit UTF-16 spacing array.
    (dwords! view 8 (concat bounds [1 0x3f800000 0x3f800000] (project [x y])
                            [length 76 0 0 0 -1 -1 dx-offset]))
    (utf16! view 76 text)
    (dwords! view dx-offset (text-advances style text))
    [(font-record font-size family bold? italic? (= text-decoration "underline"))
     (select-object 3) (record :text-color [(color-ref fill)]) bytes
     (select-object system-font) (record :delete-object [3])]))

(defn artwork-records [frame [tag & content :as node]]
  (if (keyword? tag)
    (let [[attrs children] (if (map? (first content)) [(first content) (rest content)] [{} content])]
      (case tag
        (:g :text) (mapcat #(artwork-records frame %) children)
        :tspan (text-records frame attrs (first children))
        :line (let [{:keys [x1 y1 x2 y2]} attrs]
                (artwork-path frame attrs (polyline-records (:project frame) [[x1 y1] [x2 y2]] false)))
        :circle (let [{:keys [cx cy r]} attrs project (:project frame)]
                  [(pen-record attrs) (select-object 1) (select-object null-brush)
                   (record :ellipse (concat (project [(- cx r) (- cy r)]) (project [(+ cx r) (+ cy r)])))
                   (select-object null-pen) (record :delete-object [1])])
        (:polygon :polyline)
        (let [points (partition 2 (map js/parseFloat (str/split (:points attrs) #"[,\s]+")))]
          (artwork-path frame attrs (polyline-records (:project frame) points (= tag :polygon))))
        :path (artwork-path frame attrs (cubic-records frame (:d attrs)))
        (throw (ex-info "Unsupported artwork in the EMF export" {:element tag}))))
    (mapcat #(artwork-records frame %) node)))

(defn write [document]
  (let [document (drawing/without-embedded-artwork document)
        {:keys [left top width height]} (drawing/export-frame document)
        bounds [0 0 (units width) (units height)]
        frame {:bounds bounds :project (fn [[x y]] [(units (- x left)) (units (- y top))])}
        physical (fn [pt] (js/Math.round (* pt (/ 2540 72))))
        records (into [(record :background-mode [1]) (record :fill-mode [2])
                       (record :text-align [24]) (record :miter-limit [4])]
                      (concat (artwork-records frame (drawing/structure document)) [(record :eof [0 16 20])]))
        size (+ 108 (reduce + (map #(.-length %) records)))
        header (record :header (concat bounds [0 0 (physical width) (physical height)
                                               0x464d4520 0x10000 size (inc (count records))
                                               4 0 0 0 36000 36000 254 254 0 0 0 254000 254000]))
        file (js/Uint8Array. size)]
    (reduce (fn [offset bytes] (.set file bytes offset) (+ offset (.-length bytes))) 0 (cons header records))
    file))
