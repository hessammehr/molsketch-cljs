(ns molsketch-cljs.typography
  (:require [clojure.string :as str]
            [molsketch-cljs.font-data :as data]))

(defn font [style run]
  (let [name (or (:font run) (:font style) "Helvetica")
        lower (str/lower-case name)
        family (if (str/includes? lower "arial") "Arial" "Helvetica")
        bold? (or (pos? (bit-and (:face run 0) 1)) (str/includes? lower "bold"))
        italic? (or (pos? (bit-and (:face run 0) 2)) (re-find #"italic|oblique" lower))
        face (cond (and bold? italic?) :bold-italic bold? :bold italic? :italic :else :regular)]
    {:metrics (get-in data/families [family face])
     :family (if (re-find #"(?i)^(helvetica|arial)(?:[ -].*)?$" name) family name)
     :bold? bold? :italic? italic?}))

(defn run-size [style run]
  (* (or (:size run) (:font-size style))
     (if (#{32 64} (bit-and 96 (:face run 0))) 0.75 1)))

(defn union-box [a b]
  (cond (nil? a) b (nil? b) a
        :else (let [[[ax ay] [ar ab]] a [[bx by] [br bb]] b]
                [[(min ax bx) (min ay by)] [(max ar br) (max ab bb)]])))

(defn translate-box [box [x y]]
  (when box (mapv (fn [[a b]] [(+ x a) (+ y b)]) box)))

(defn measure-run [style run]
  (let [{:keys [metrics]} (font style run)
        size (run-size style run) scale (/ size (:units metrics))
        characters (map #(.codePointAt % 0) (array-seq (js/Array.from (:text run))))]
    (loop [characters characters previous nil x 0 box nil glyphs []]
      (if-let [character (first characters)]
        (let [[advance left bottom right top] (or (get-in metrics [:glyphs character]) (get-in metrics [:glyphs 63]))
              x (+ x (get-in metrics [:kern [previous character]] 0))
              ink (when-not (= left bottom right top 0)
                    [[(* scale (+ x left)) (* scale (- top))]
                     [(* scale (+ x right)) (* scale (- bottom))]])]
          (recur (rest characters) character (+ x advance) (union-box box ink)
                 (conj glyphs {:character character :x (* scale x)})))
        {:width (* scale x) :box box :glyphs glyphs}))))

(defn layout [style runs]
  (let [parts (mapcat (fn [run] (map #(assoc run :text %) (re-seq #"[^\r\n]+|\r\n|[\r\n]" (:text run)))) runs)
        line-height (* (:font-size style) (:line-height style 1.2))]
    (loop [parts parts x 0 line 0 result [] box nil widths {}]
      (if-let [run (first parts)]
        (if (re-matches #"\r\n|[\r\n]" (:text run))
          (recur (rest parts) 0 (inc line) result box (assoc widths line x))
          (let [script (bit-and 96 (:face run 0))
                y (+ (* line line-height)
                     (case script 32 (* (if (= "Arial" (:family (font style run))) 0.2119140625 0.23)
                                        (or (:size run) (:font-size style)))
                                  64 (/ (get-in (measure-run style (assoc run :text "H" :face (bit-and (:face run 0) 31))) [:box 0 1]) 2) 0))
                measured (measure-run style run)
                ink (translate-box (:box measured) [x y])]
            (recur (rest parts) (+ x (:width measured)) line
                   (conj result {:run run :x x :y y :line line :size (run-size style run)
                                 :glyphs (:glyphs measured) :box ink})
                   (union-box box ink) widths)))
        (let [widths (assoc widths line x)]
          {:runs result :box box :line-widths widths :width (reduce max 0 (vals widths))})))))

(defn attachment [style layout element right?]
  (let [matches (keep (fn [{:keys [run x y]}]
                        (when (zero? (bit-and 96 (:face run 0)))
                          (let [index ((if right? str/last-index-of str/index-of) (:text run) element)]
                            (when index
                              (let [attachment-index (+ index (if right? (dec (count element)) 0))
                                    character (subs (:text run) attachment-index (inc attachment-index))
                                    element-metrics (measure-run style (assoc run :text (subs element 0 1)))
                                    character-width (:width (measure-run style (assoc run :text character)))
                                    prefix (subs (:text run) 0 (inc attachment-index))
                                    width (:width (measure-run style (assoc run :text prefix)))]
                                {:x (+ x width (/ character-width -2)) :y y
                                 :ascent (- (get-in element-metrics [:box 0 1] 0))}))))) (:runs layout))]
    (or ((if right? last first) matches)
        {:x (/ (:width layout) 2) :y 0 :ascent (* 0.72 (:font-size style))})))

(defn anchor-offset [layout anchor line]
  (case anchor "end" (- (get-in layout [:line-widths line]))
               "middle" (/ (get-in layout [:line-widths line]) -2) 0))

(defn glyph-ink [style entity runs [x y]]
  (let [layout (layout style runs)]
    (vec (for [{:keys [run line size glyphs] dx :x dy :y} (:runs layout)
               :let [metrics (:metrics (font style run))]
               {cp :character gx :x} glyphs
               :let [[_ left bottom right top] (get-in metrics [:glyphs cp] (get-in metrics [:glyphs 63]))]
               :when (not= left bottom right top 0)]
           {:pos [(+ x dx gx (anchor-offset layout (:text-anchor entity "start") line)) (+ y dy)]
            :scale (/ size (:units metrics)) :box [[left (- top)] [right (- bottom)]]
            :supports (get-in metrics [:supports cp])}))))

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

(defn ink-clearance [glyph [px py] angle margin]
  (let [ux (js/Math.cos angle) uy (js/Math.sin angle)
        planes (for [i (range 36)
                     :let [a (* i (/ js/Math.PI 18)) nx (js/Math.cos a) ny (js/Math.sin a)
                           slope (+ (* nx ux) (* ny uy))
                           distance (+ (- (ink-support glyph a) (* nx px) (* ny py)) margin)]]
                 [slope distance])
        entering (reduce max 0 (for [[s d] planes :when (< s -1e-9)] (/ d s)))
        leaving (reduce min js/Infinity (for [[s d] planes :when (> s 1e-9)] (/ d s)))
        parallel? (some (fn [[s d]] (and (< (abs s) 1e-9) (neg? d))) planes)]
    (when (and (not parallel?) (<= entering leaving))
      ;; The projected ink usually gives the desired square-ended gap. At a
      ;; grazing angle, keep the distant corner within one margin of the ray.
      (min (+ (- (ink-support glyph angle) (* px ux) (* py uy)) margin)
           (+ leaving margin)))))

(defn label-clearance [style entity runs pos origin angle margin]
  (reduce max 0 (keep #(ink-clearance % origin angle margin) (glyph-ink style entity runs pos))))

(defn bounds [style entity runs [x y]]
  (let [layout (layout style runs)]
    (reduce union-box nil
            (for [{:keys [box line]} (:runs layout)]
              (translate-box box [(+ x (anchor-offset layout (:text-anchor entity "start") line)) y])))))

(defn text [style entity runs [x y]]
  (let [layout (layout style runs)
        anchor (:text-anchor entity "start")
        base-font (font style {})]
    [:text {:x x :y y :fill (:color style) :font-family (str (:family base-font) ", Arial, sans-serif")
            :font-size (:font-size style) :style {:font-kerning "normal"} :xml-space "preserve"}
     (map-indexed
      (fn [i {:keys [run line size] dx :x dy :y}]
        (let [f (font style run)
              offset (anchor-offset layout anchor line)]
          ^{:key i}
          [:tspan {:x (+ x offset dx) :y (+ y dy) :font-family (str (:family f) ", Arial, sans-serif")
                   :font-size size :font-weight (if (:bold? f) "bold" "normal")
                   :font-style (if (:italic? f) "italic" "normal")
                   :text-decoration (when (pos? (bit-and (:face run 0) 4)) "underline")
                   :fill (or (:color run) (:color style))}
           (:text run)])) (:runs layout))]))
