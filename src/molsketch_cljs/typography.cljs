(ns molsketch-cljs.typography
  (:require [clojure.string :as str]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.font-data :as data]
            [molsketch-cljs.util :as v]))

(defn font [style run]
  (let [name (or (:font run) (:font style) "Helvetica")
        lower (str/lower-case name)
        family (cond (str/includes? lower "arial") "Arial"
                     (re-find #"^times[ -]?new[ -]?roman" lower) "Times New Roman"
                     (re-find #"^courier[ -]?new" lower) "Courier New"
                     :else "Helvetica")
        bold? (or (pos? (bit-and (:face run 0) 1)) (str/includes? lower "bold"))
        italic? (or (pos? (bit-and (:face run 0) 2)) (re-find #"italic|oblique" lower))
        face (cond (and bold? italic?) :bold-italic bold? :bold italic? :italic :else :regular)]
    {:metrics (get-in data/families [family face])
     :family (if (re-find #"(?i)^(helvetica|arial|times[ -]?new[ -]?roman|courier[ -]?new)(?:[ -].*)?$" name) family name)
     :bold? bold? :italic? italic?}))

(defn css-family [family]
  (str family (case family
                "Times New Roman" ", Times, serif"
                "Courier New" ", Courier, monospace"
                ", Arial, sans-serif")))

(defn run-size [style run]
  (* (or (:size run) (:font-size style))
     (if (#{32 64} (bit-and 96 (:face run 0))) 0.75 1)))

(defn union-box [a b]
  (cond (nil? a) b (nil? b) a
        :else (let [[[ax ay] [ar ab]] a [[bx by] [br bb]] b]
                [[(min ax bx) (min ay by)] [(max ar br) (max ab bb)]])))

(defn translate-box [box [x y]]
  (when box (mapv (fn [[a b]] [(+ x a) (+ y b)]) box)))

(def ^:private wide-glyph
  (js/RegExp. "[\\p{Ideographic}\\p{Script=Hiragana}\\p{Script=Katakana}\\p{Script=Hangul}\\p{Script=Bopomofo}\\u3001-\\u303f\\uff01-\\uff60\\uffe0-\\uffe6]" "u"))

(defn- glyph-metrics [metrics character]
  (or (get-in metrics [:glyphs character])
      (let [em (:units metrics)]
        (cond
          (= character 0x3000) [em 0 0 0 0]
          ;; Use the full em for unmeasured East Asian glyphs in both the canvas and headless exports.
          (and (not (<= 0xff61 character 0xffdc))
               (.test wide-glyph (js/String.fromCodePoint character)))
          [em 0 (* -0.14 em) em (* 0.9 em)]
          :else (get-in metrics [:glyphs 63])))))

(defn underlined? [run] (pos? (bit-and (:face run 0) 4)))

(defn measure-run [style run]
  (let [{:keys [metrics]} (font style run)
        size (run-size style run) scale (/ size (:units metrics))
        [underline-top underline-thickness] (:underline metrics)
        characters (map #(.codePointAt % 0) (array-seq (js/Array.from (:text run))))]
    (loop [characters characters previous nil x 0 box nil glyphs []]
      (if-let [character (first characters)]
        (let [[advance left bottom right top] (glyph-metrics metrics character)
              x (+ x (get-in metrics [:kern [previous character]] 0))
              ink (when-not (= left bottom right top 0)
                    [[(* scale (+ x left)) (* scale (- top))]
                     [(* scale (+ x right)) (* scale (- bottom))]])]
          (recur (rest characters) character (+ x advance) (union-box box ink)
                 (conj glyphs {:character character :x (* scale x)})))
        (let [width (* scale x)
              underline (when (and (underlined? run) (pos? width))
                          [[0 (* (- underline-top) scale)] [width (* (- underline-thickness underline-top) scale)]])]
          (cond-> {:width width :box box :glyphs glyphs}
            underline (assoc :underline-box underline :box (union-box box underline))))))))

(defn cap-height [style run]
  (- (get-in (measure-run style (assoc run :text "H" :face (bit-and (:face run 0) 31))) [:box 0 1])))

(defn line-spacing [{:keys [font-size line-height line-spacing] :or {line-height 1.2}}]
  (if (number? line-spacing) line-spacing (* font-size line-height)))

(defn- script-offset [style run]
  (case (bit-and 96 (:face run 0))
    32 (* (case (:family (font style run))
            "Arial" 0.2119140625
            "Times New Roman" 0.21630859375
            0.23)
          (or (:size run) (:font-size style)))
    64 (/ (cap-height style run) -2)
    0))

(defn split-lines [runs]
  (mapcat (fn [run] (map #(assoc run :text %) (re-seq #"[^\r\n]+|\r\n|[\r\n]" (:text run)))) runs))

(defn line-break? [run]
  (boolean (re-matches #"\r\n|[\r\n]" (:text run))))

(defn- computed-wrap-breaks [style runs width]
  (let [tokens (re-seq #"\r\n|[\r\n]|[^ \t\r\n]+[ \t]*|[ \t]+" (captions/text runs))
        advance (fn [runs] (reduce + (map #(:width (measure-run style %)) runs)))]
    (loop [remaining runs tokens tokens offset 0 x 0 breaks []]
      (if-let [token (first tokens)]
        (let [length (count token) end (+ offset length)
              [parts rest-runs] (captions/split-runs remaining length)]
          (if (line-break? {:text token})
            (recur rest-runs (next tokens) end 0 breaks)
            (let [trimmed (str/replace token #"[ \t]+$" "")
                  ink (advance (first (captions/split-runs parts (count trimmed))))
                  wrap? (and (pos? x) (seq trimmed) (> (+ x ink) width))]
              (recur rest-runs (next tokens) end (+ (if wrap? 0 x) (advance parts))
                     (cond-> breaks wrap? (conj offset))))))
        breaks))))

(defn- line-parts [style runs {:keys [wrap-width wrap-breaks]}]
  (let [runs (if (or wrap-width wrap-breaks) (captions/editing-runs {:runs runs}) runs)
        runs (map captions/chemical-charge-glyph (captions/expand-script-characters runs))
        breaks (or wrap-breaks (when (captions/wrap-width? wrap-width) (computed-wrap-breaks style runs wrap-width)))]
    (if (empty? breaks)
      (split-lines runs)
      (loop [runs runs previous 0 breaks (seq breaks) parts []]
        (if-let [offset (first breaks)]
          (let [[line remaining] (captions/split-runs runs (- offset previous))]
            (recur remaining offset (next breaks) (conj (into parts (split-lines line)) {:text "" :soft-break? true})))
          (into parts (split-lines runs)))))))

(defn- soft-line-width [style measured line]
  (if-let [{:keys [run x]} (first (filter #(re-find #"[^ \t]" (get-in % [:run :text]))
                                          (take-while #(= line (:line %)) (rseq measured))))]
    (+ x (:width (measure-run style (update run :text str/replace #"[ \t]+$" ""))))
    0))

(defn- measure-lines [style runs caption]
  (loop [parts (line-parts style runs caption) offset 0 x 0 line 0 result []
         widths {} aligned-widths {} starts [0]]
    (if-let [run (first parts)]
      (let [next-offset (+ offset (count (:text run)))]
        (if (or (:soft-break? run) (line-break? run))
          (recur (next parts) next-offset 0 (inc line) result (assoc widths line x)
                 (cond-> aligned-widths (:soft-break? run) (assoc line (soft-line-width style result line)))
                 (conj starts next-offset))
          (let [measured (measure-run style run)
                x (+ x (:space-before run 0))]
            (recur (next parts) next-offset (+ x (:width measured) (:space-after run 0)) line
                   (conj result (assoc (dissoc measured :width) :run run :x x
                                       :y (- (script-offset style run) (:rise run 0))
                                       :line line :size (run-size style run)))
                   widths aligned-widths starts))))
      {:runs result :line-widths (assoc widths line x) :aligned-widths aligned-widths :line-starts starts})))

(defn- automatic-font-height [style run]
  (let [{:keys [family metrics]} (font style run)
        {:keys [ascent descent line-gap units]} metrics
        size (or (:size run) (:font-size style))]
    (* size (case (bit-and (:face run 0) 96)
              ;; ChemDraw uses a separate minimum for the two script styles.
              32 (case family "Arial" 1.309 "Times New Roman" 1.3121 1.175)
              64 (case family "Arial" 1.369 "Times New Roman" 1.3396 1.256)
              (/ (+ (- ascent descent) line-gap) units)))))

(defn- ink-heights [{:keys [run y box]}]
  (if-let [[[_ top] [_ bottom]] box]
    [(case (bit-and (:face run 0) 96)
       ;; ChemDraw reserves more room above a superscript than its painted rise.
       64 (* (- top) (/ 8 5 0.75))
       (* (/ 7 6) (max 0 (- (+ top y)))))
     (max 0 (+ bottom y))]
    [0 0]))

(defn- max-heights [runs]
  (reduce (fn [[ascent descent] run]
            (let [[above below] (ink-heights run)]
              [(max ascent above) (max descent below)]))
          [0 0] runs))

(defn- automatic-line-height [style runs]
  (let [ordinary (filter #(zero? (bit-and 96 (get-in % [:run :face] 0))) runs)
        tallest (reduce max 0 (map #(automatic-font-height style (:run %)) runs))
        ink (reduce + (max-heights ordinary))]
    (if (seq runs) (max tallest ink) (automatic-font-height style {}))))

(defn- variable-baselines [runs line-count]
  (let [by-line (group-by :line runs)
        heights (map #(max-heights (get by-line %)) (range line-count))]
    (vec (reductions + 0 (map (fn [[[_ descent] [ascent]]] (+ descent ascent))
                              (partition 2 1 heights))))))

(defn layout [style runs & [caption]]
  (let [{measured :runs widths :line-widths starts :line-starts :keys [aligned-widths]} (measure-lines style runs caption)
        line-count (count widths)
        spacing (:line-spacing style)
        line-height (if (and (= spacing :auto) (> line-count 1))
                      (automatic-line-height style measured)
                      (line-spacing style))
        baselines (if (= spacing :variable)
                    (variable-baselines measured line-count)
                    (mapv #(* % line-height) (range line-count)))
        origins (mapv #(get (:line-origins style) % [0 (baselines %)]) (range line-count))
        placed (mapv (fn [{:keys [line x y box] :as run}]
                       (let [[line-x line-y] (origins line)
                             x (+ x line-x) y (+ y line-y)]
                         (assoc run :x x :y y :box (translate-box box [x y])))) measured)]
    {:runs placed :box (reduce union-box nil (map :box placed)) :line-widths widths
     :aligned-widths aligned-widths :line-starts starts
     :baselines (mapv second origins) :line-height line-height :width (reduce max 0 (vals widths))}))

(defn attachment [style layout element right? & [measure-ink?]]
  (let [matches (keep (fn [{:keys [run x y line]}]
                        (when (zero? (bit-and 96 (:face run 0)))
                          (let [index ((if right? str/last-index-of str/index-of) (:text run) element)]
                            (when index
                              (let [attachment-index (+ index (if right? (dec (count element)) 0))
                                    character (subs (:text run) attachment-index (inc attachment-index))
                                    element-metrics (measure-run style (assoc run :text (subs element 0 1)))
                                    {character-width :width [[left _] [right _]] :box}
                                    (measure-run style (assoc run :text character))
                                    prefix (subs (:text run) 0 (inc attachment-index))
                                    width (:width (measure-run style (assoc run :text prefix)))
                                    start (+ x width (- character-width))
                                    ink-centre (when measure-ink?
                                                 (let [{initial-width :width [[l t] [r b]] :box} element-metrics
                                                       initial-end (if (= index attachment-index) width
                                                                     (:width (measure-run style (assoc run :text (subs (:text run) 0 (inc index))))))]
                                                   (when l [(+ x (- initial-end initial-width) (/ (+ l r) 2))
                                                            (+ y (/ (+ t b) 2))])))]
                                {:x (+ x width (/ character-width -2)) :y y
                                 :glyph-start start
                                 :line line
                                 :ink-centre ink-centre
                                 :side-bearing (when left (/ (- character-width (- right left)) 2))
                                 :run run
                                 :ascent (- (get-in element-metrics [:box 0 1] 0))}))))) (:runs layout))]
    (or ((if right? last first) matches)
        {:x (/ (:width layout) 2) :y 0 :ascent (* 0.72 (:font-size style))})))

(defn anchor-offset [layout anchor line]
  (let [width (or (get-in layout [:aligned-widths line]) (get-in layout [:line-widths line]))]
    (case anchor "end" (- width) "middle" (/ width -2) 0)))

(defn caret-at [style anchor runs [x y] [px py] & [caption]]
  (let [layout (layout style runs caption)
        mids (map (fn [[a b]] (/ (+ a b) 2)) (partition 2 1 (:baselines layout)))
        row (count (take-while #(>= (+ (- py y) (* 0.3 (:font-size style))) %) mids))
        start (get (:line-starts layout) row)
        left-margin (+ x (anchor-offset layout anchor row))
        target (- px left-margin)
        width (get-in layout [:line-widths row])
        positions (for [{:keys [line glyphs] run-x :x} (:runs layout) :when (= line row)
                        {glyph-x :x code :character} glyphs]
                    [(+ run-x glyph-x) code])]
    (loop [offset start, [[left code] & more] positions]
      (if (and code (>= target (/ (+ left (or (ffirst more) width)) 2)))
        (recur (+ offset (if (> code 0xffff) 2 1)) more)
        {:offset offset :baseline [(+ left-margin (or left width)) (+ y (get (:baselines layout) row))]}))))

(defn caret-offset [style anchor runs pos point & [caption]]
  (:offset (caret-at style anchor runs pos point caption)))

(defn glyph-ink
  ([style entity runs pos] (glyph-ink style entity runs pos nil))
  ([style entity runs [x y] include?]
   (let [layout (layout style runs entity)]
     (into []
           (mapcat (fn [{:keys [run line size glyphs underline-box] dx :x dy :y}]
                     (let [metrics (:metrics (font style run))
                           offset (anchor-offset layout (:text-anchor entity "start") line)
                           baseline (+ y dy)
                           scale (/ size (:units metrics))]
                       (cond-> (into [] (for [{cp :character gx :x} glyphs
                                              :when (or (nil? include?) (include? cp))
                                              :let [[_ left bottom right top] (glyph-metrics metrics cp)]
                                              :when (not= left bottom right top 0)]
                                          (cond-> {:pos [(+ x dx gx offset) baseline] :scale scale
                                                   :box [[left (- top)] [right (- bottom)]]
                                                   :supports (get-in metrics [:supports cp])}
                                            include? (assoc :run run))))
                         ;; The measured underline box is already in drawing units.
                         (and underline-box (nil? include?))
                         (conj {:pos [(+ x dx offset) baseline] :scale 1 :box underline-box})))))
           (:runs layout)))))

(defn ink-support [{:keys [pos scale box supports]} angle]
  (let [x (js/Math.cos angle) y (js/Math.sin angle)
        units (if supports
                (let [step (/ (* 2 js/Math.PI) (count supports))
                      turns (/ angle step) i (js/Math.floor turns) t (- turns i)
                      a (get supports (mod i (count supports)))
                      b (get supports (mod (inc i) (count supports)))]
                  ;; Intersect the adjacent measured support planes. This keeps
                  ;; the estimate outside the ink between measurement angles.
                  (/ (+ (* a (js/Math.sin (* (- 1 t) step)))
                        (* b (js/Math.sin (* t step)))) (js/Math.sin step)))
                (apply max (for [a (map first box) b (map second box)] (+ (* a x) (* b y)))))]
    (+ (* (first pos) x) (* (second pos) y) (* scale units))))

(def ink-plane-angles (mapv #(* % (/ js/Math.PI 18)) (range 36)))

(defn ink-span [planes axis fixed]
  (let [[from to]
        (reduce (fn [[from to :as span] [along across bound]]
                  (let [[slope offset] (if (= axis :along) [along across] [across along])
                        remaining (- bound (* offset fixed))]
                    (cond
                      (> slope 1e-9) [from (min to (/ remaining slope))]
                      (< slope -1e-9) [(max from (/ remaining slope)) to]
                      (< remaining -1e-9) (reduced [js/Infinity js/-Infinity])
                      :else span)))
                [js/-Infinity js/Infinity] planes)]
    (when (<= from to) [from to])))

(defn- projected-ink [glyph [px py] angle]
  (let [ux (js/Math.cos angle) uy (js/Math.sin angle)]
    {:planes (mapv (fn [a]
                     (let [nx (js/Math.cos a) ny (js/Math.sin a)]
                       [(+ (* nx ux) (* ny uy)) (- (* ny ux) (* nx uy))
                        (- (ink-support glyph a) (* nx px) (* ny py))]))
                   ink-plane-angles)
     :forward (- (ink-support glyph angle) (* px ux) (* py uy))}))

(defn- strip-exit [planes forward half-strip]
  ;; The tiny inward shift accommodates the rounding of sampled font bounds.
  (let [[low high] (ink-span planes :across (- forward 1e-5))]
    (if (and low high (<= low half-strip) (>= high (- half-strip)))
      forward
      ;; Otherwise the forwardmost ink inside the strip is on one of its edges.
      (reduce max js/-Infinity
              (keep #(second (ink-span planes :along %)) [half-strip (- half-strip)])))))

(defn ink-clearance [glyph origin angle margin width]
  (let [{:keys [planes forward]} (projected-ink glyph origin angle)]
    (if (some? width)
      (+ (strip-exit planes forward (+ margin (/ width 2))) margin)
      ;; Tapers, waves, and several parallel strokes use the common bond axis.
      (when-let [[_ exit] (ink-span (mapv #(update % 2 + margin) planes) :along 0)]
        (+ (min forward exit) margin)))))

(defn label-clearance [style entity runs pos origin angle margin width]
  (reduce max 0 (keep #(ink-clearance % origin angle margin width) (glyph-ink style entity runs pos))))

(defn stroke-ink-clearance [glyph origin angle margin width]
  ;; Offset the ink's support planes before intersecting the painted stroke.
  ;; A script just beside the stroke also needs clearance.
  (let [{:keys [planes forward]} (projected-ink glyph origin angle)]
    (strip-exit (mapv #(update % 2 + margin) planes) (+ forward margin) (/ width 2))))

(defn stroke-label-clearance [style entity runs pos origin angle margin width]
  (reduce max 0 (map #(stroke-ink-clearance % origin angle margin width) (glyph-ink style entity runs pos))))

(defn- placed-run-box [layout anchor [x y] {:keys [box line]}]
  (translate-box box [(+ x (anchor-offset layout anchor line)) y]))

(defn placed-bounds [layout anchor pos]
  (reduce union-box nil (map (partial placed-run-box layout anchor pos) (:runs layout))))

(defn bounds [style entity runs pos]
  (placed-bounds (layout style runs entity) (:text-anchor entity "start") pos))

(defn caption-point [pos rotation point]
  ;; ChemDraw and SVG measure text rotation clockwise from the baseline origin.
  (if (zero? rotation) point
      (v/transform-with-origin #(v/rotate-degrees % (- rotation)) point pos)))

(defn caption-corners [style entity runs pos]
  (when-let [[a b] (bounds style entity runs pos)]
    (mapv (partial caption-point pos (:rotation entity 0)) (v/box-corners (into a b)))))

(defn caption-line-corners [style entity runs pos]
  (let [layout (layout style runs entity)
        box (partial placed-run-box layout (:text-anchor entity "start") pos)
        rotate (partial caption-point pos (:rotation entity 0))]
    (into [] (keep (fn [runs]
                    (when-let [[a b] (reduce union-box nil (map box runs))]
                      (mapv rotate (v/box-corners (into a b))))))
          (partition-by :line (:runs layout)))))

(defn caption-transform [[x y] rotation]
  (when-not (zero? rotation) (str "rotate(" rotation " " x " " y ")")))

(defn text [style entity runs [x y]]
  (let [layout (layout style runs entity)
        anchor (:text-anchor entity "start")
        base-font (font style {})]
    [:text (cond-> {:x x :y y :fill (:color style) :font-family (css-family (:family base-font))
                    :font-size (:font-size style) :style {:font-kerning "normal"} :xml-space "preserve"}
             (not (zero? (:rotation entity 0))) (assoc :transform (caption-transform [x y] (:rotation entity))))
     (map-indexed
      (fn [i {:keys [run line size] dx :x dy :y}]
        (let [f (font style run)
              offset (anchor-offset layout anchor line)]
          ^{:key i}
          [:tspan {:x (+ x offset dx) :y (+ y dy) :font-family (css-family (:family f))
                   :font-size size :font-weight (if (:bold? f) "bold" "normal")
                   :font-style (if (:italic? f) "italic" "normal")
                   :text-decoration (when (underlined? run) "underline")
                   :fill (or (:color run) (:color style))}
           (:text run)])) (:runs layout))]))
