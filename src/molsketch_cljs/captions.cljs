(ns molsketch-cljs.captions
  "Edit styled captions and their runs."
  (:require [clojure.string :as str]))

(defn chemical-charge-glyph [run]
  (cond-> run
    (and (:auto-script? run) (= 64 (bit-and (:face run 0) 96)))
    (update :text str/replace "-" "−")))

(defn runs [caption]
  (or (:runs caption) [{:text (:text caption "")}]))

(defn text [runs]
  (apply str (map :text runs)))

(def ^:private script-characters
  (into {} (concat (map #(vector %1 [32 %2]) "₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎" "0123456789+−=()")
                   (map #(vector %1 [64 %2]) "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻⁼⁽⁾" "0123456789+−=()"))))

(defn- literal-script-run? [run]
  (and (zero? (bit-and (:face run 0) 96)) (some script-characters (:text run))))

(defn literal-scripts? [runs]
  (some literal-script-run? runs))

(defn expand-script-characters [runs]
  (into []
        (mapcat (fn [{:keys [text] :as run}]
                  (if (literal-script-run? run)
                    (for [part (partition-by first (map #(script-characters % [0 %]) text))
                          :let [face (ffirst part)]]
                      (cond-> (assoc run :text (apply str (map second part)))
                        (pos? face) (assoc :face (bit-or (:face run 0) face))))
                    [run])))
        runs))

(defn temperature-ranges [value]
  (let [number "[+−–-]?\\d+(?:[.,]\\d+)?"
        pattern (js/RegExp. (str number "(?:[ \\t]*[–-][ \\t]*" number ")?"
                                  "[ \\t]+(?:°[ \\t]*[CF]|K)\\b") "g")]
    (mapv (fn [match] [(.-index match) (+ (.-index match) (count (aget match 0)))])
          (js/Array.from (.matchAll value pattern)))))

(def min-fixed-spacing 0.1)
(def max-fixed-spacing 1638.35)
(def max-wrap-width 32767)

(defn wrap-width? [width]
  (and (integer? width) (<= 1 width max-wrap-width)))

(defn scaled-wrap-width [width factor]
  (min max-wrap-width (max 1 (js/Math.round (* width factor)))))

(defn with-wrap-width [caption width]
  (let [caption (dissoc caption :wrap-breaks :auto-wrap?)]
    (if width (assoc caption :wrap-width width) (dissoc caption :wrap-width))))

(defn wrap-width-change? [caption width]
  (or (:auto-wrap? caption) (not= width (:wrap-width caption))
      (and (nil? width) (seq (:wrap-breaks caption)))))

(defn release-auto-wrap [caption]
  (if (:auto-wrap? caption) (with-wrap-width caption nil) caption))

(defn line-spacing? [spacing]
  (or (contains? #{nil :auto :variable} spacing)
      (and (number? spacing) (<= min-fixed-spacing spacing max-fixed-spacing))))

(defn with-line-spacing [caption spacing]
  (if (nil? spacing)
    (cond-> caption (:style caption) (update :style dissoc :line-spacing))
    (assoc-in caption [:style :line-spacing] spacing)))

(defn scale-type [caption point-size factor]
  (cond-> (assoc-in caption [:style :font-size] (* point-size factor))
    (number? (get-in caption [:style :line-spacing])) (update-in [:style :line-spacing] * factor)
    (some :size (:runs caption))
    (update :runs #(mapv (fn [run] (cond-> run (:size run) (update :size * factor))) %))))

(defn body-size [style runs]
  (let [printed (remove #(str/blank? (:text %)) runs)
        regular (remove #(#{32 64} (bit-and 96 (:face % 0))) printed)]
    (when-let [run (or (first regular) (first printed))]
      (let [size (or (:size run) (:font-size style))]
        (when (and (js/Number.isFinite size) (pos? size)) size)))))

(defn match-size [caption style size]
  (let [before (body-size style (runs caption))]
    (if (and before (> (abs (- size before)) 1e-8))
      (let [scaled (scale-type caption (:font-size style) (/ size before))]
        (cond-> (dissoc scaled :wrap-breaks)
          (number? (get-in scaled [:style :line-spacing]))
          (update-in [:style :line-spacing] #(min max-fixed-spacing (max min-fixed-spacing %)))))
      caption)))

(defn compact [runs]
  (reduce (fn [result run]
            (cond
              (empty? (:text run)) result
              (= (dissoc run :text) (some-> (peek result) (dissoc :text)))
              (update result (dec (count result)) update :text str (:text run))
              :else (conj result run)))
          [] runs))

(defn editing-runs [caption]
  (loop [remaining (seq (runs caption)) previous-cr? false result []]
    (if-let [{:keys [text] :as run} (first remaining)]
      (let [value (if (and previous-cr? (str/starts-with? text "\n")) (subs text 1) text)]
        (recur (next remaining) (str/ends-with? text "\r")
               (conj result (assoc run :text (str/replace value #"\r\n?" "\n")))))
      (compact result))))

(defn split-runs [runs offset]
  (loop [remaining (seq runs) offset offset before []]
    (if (and remaining (pos? offset))
      (let [{:keys [text] :as run} (first remaining)
            length (count text)]
        (if (< offset length)
          [(conj before (assoc run :text (subs text 0 offset)))
           (cons (assoc run :text (subs text offset)) (next remaining))]
          (recur (next remaining) (- offset length) (conj before run))))
      [before remaining])))

(defn- range-runs [runs [anchor focus]]
  (let [start (min anchor focus)
        [before remaining] (split-runs runs start)
        [selected after] (split-runs remaining (- (max anchor focus) start))]
    [before selected after]))

(defn selected-runs [runs range]
  (second (range-runs runs range)))

(defn runs-at [runs [anchor focus :as range]]
  (if (= anchor focus)
    (let [start (max 0 (dec anchor))]
      (selected-runs runs [start (inc start)]))
    (selected-runs runs range)))

(defn replace-range [runs range replacement]
  (let [[before _ after] (range-runs runs range)]
    (compact (concat before replacement after))))

(defn common-chars [a b]
  (map first (take-while (fn [[x y]] (= x y)) (map vector a b))))

(defn- change-at-selection [old value {:keys [before after]}]
  (when (and before after)
    (let [start (min (apply min before) (apply min after))
          end (apply max after)
          previous-end (+ end (- (count old) (count value)))]
      (when (and (<= 0 start end (count value)) (<= start previous-end (count old))
                 (>= previous-end (apply max before))
                 (= (subs old 0 start) (subs value 0 start))
                 (= (subs old previous-end) (subs value end)))
        [start previous-end end]))))

(defn- change-by-content [old value]
  (let [old-chars (array-seq (js/Array.from old))
        new-chars (array-seq (js/Array.from value))
        prefix (common-chars old-chars new-chars)
        suffix (common-chars (reverse (drop (count prefix) old-chars))
                             (reverse (drop (count prefix) new-chars)))
        start (reduce + (map count prefix))
        tail (reduce + (map count suffix))]
    [start (- (count old) tail) (- (count value) tail)]))

(defn- style-run [run properties]
  (reduce-kv (fn [run property value]
               (if (some? value) (assoc run property value) (dissoc run property)))
             run properties))

(defn style-range [runs range properties]
  (let [[before selected after] (range-runs runs range)]
    (compact (concat before (map #(style-run % properties) selected) after))))

(defn change-text [runs value & [typing-style edit]]
  (let [old (text runs)]
    (if (= old value) runs
      (let [[start previous-end end] (or (change-at-selection old value edit) (change-by-content old value))
            [before replaced after] (range-runs runs [start previous-end])
            inherited (or (first replaced) (peek before) (first after))
            inherited (cond-> inherited
                        (:auto-script? inherited) (-> (dissoc :auto-script?) (update :face bit-and 31))
                        typing-style (style-run typing-style))
            inserted (assoc inherited :text (subs value start end))]
        (compact (concat before [inserted] after))))))

(defn face-mask [face] (if (#{32 64} face) 96 face))

(defn face-at [runs start end]
  (let [selected (runs-at runs [start end])]
    (if (seq selected) (reduce bit-and (map #(:face % 0) selected)) 0)))

(defn toggled-face [bits face]
  (let [mask (face-mask face)]
    (bit-or (bit-and bits (bit-not mask))
            (if (= face (bit-and mask bits)) 0 face))))

(defn toggle-face [runs start end face & [lock-script?]]
  (if (>= start end) runs
    (let [[before selected after] (range-runs runs [start end])
          mask (face-mask face)
          applied (if (every? #(= face (bit-and mask (:face % 0))) selected) 0 face)
          styled (map (fn [run]
                        (let [bits (bit-or (bit-and (:face run 0) (bit-not mask)) applied)]
                          (cond-> (if (zero? bits) (dissoc run :face) (assoc run :face bits))
                            (and lock-script? (= mask 96))
                            (-> (dissoc :auto-script?) (assoc :manual-script? true))))) selected)]
      (compact (concat before styled after)))))

(defn with-runs [caption edited]
  (let [value (text edited)
        changed? (and (or (:analysis-basis caption) (:analysis-refresh caption))
                      (not= value (str/replace (:text caption "") #"\r\n?" "\n")))]
    (cond-> (assoc caption :text value)
      (not= edited (runs caption)) (dissoc :wrap-breaks)
      changed? (dissoc :analysis-refresh)
      (and changed? (:analysis-basis caption))
      (update :analysis-basis #(assoc (dissoc % :rows) :manual? true))
      (or (:runs caption) (some #(seq (dissoc % :text)) edited)) (assoc :runs (vec edited)))))

(def emphasis {:bold 1 :italic 2 :underline 4})
(def max-point-size 3276.75)

(defn point-size? [size]
  (and (js/Number.isFinite size) (<= 1 size max-point-size)))

(defn format-appearance [caption style {:keys [font size text-anchor] :as changes}]
  (let [font? (contains? changes :font)
        face-changes (select-keys changes (keys emphasis))
        update-emphasis (fn [bits key enabled?]
                          (let [mask (emphasis key)]
                            (if enabled? (bit-or bits mask) (bit-and bits (bit-not mask)))))
        originals (runs caption)
        styled (if (or font? (seq face-changes))
                 (mapv (fn [run]
                         (let [bits (reduce-kv update-emphasis (:face run 0) face-changes)
                               run (if font? (dissoc run :font) run)]
                           (if (zero? bits) (dissoc run :face) (assoc run :face bits))))
                       originals)
                 originals)
        caption (cond-> caption
                  (not= originals styled) (with-runs styled)
                  (and font? (some? font)) (assoc-in [:style :font] font)
                  (and font? (nil? font) (:style caption)) (update :style dissoc :font)
                  text-anchor (assoc :text-anchor text-anchor))
        result (if size (match-size caption style size) caption)]
    (cond-> result
      (and font? (not= font (:font style))) (dissoc :wrap-breaks))))
