(ns molsketch-cljs.captions
  "Edit the styled ranges in caption text using textarea offsets."
  (:require [clojure.string :as str]))

(defn runs [caption]
  (or (:runs caption) [{:text (:text caption "")}]))

(defn text [runs]
  (apply str (map :text runs)))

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

(defn common-chars [a b]
  (map first (take-while (fn [[x y]] (= x y)) (map vector a b))))

(defn change-text [runs value]
  (let [old (text runs)]
    (if (= old value) runs
      (let [old-chars (array-seq (js/Array.from old))
            new-chars (array-seq (js/Array.from value))
            prefix (common-chars old-chars new-chars)
            suffix (common-chars (reverse (drop (count prefix) old-chars))
                                 (reverse (drop (count prefix) new-chars)))
            start (reduce + (map count prefix))
            tail (reduce + (map count suffix))
            [before rest] (split-runs runs start)
            [replaced after] (split-runs rest (- (count old) start tail))
            inherited (or (first replaced) (peek before) (first after))
            inserted (assoc inherited :text (subs value start (- (count value) tail)))]
        (compact (concat before [inserted] after))))))

(defn toggle-face [runs start end face]
  (if (>= start end) runs
    (let [[before rest] (split-runs runs start)
          [selected after] (split-runs rest (- end start))
          mask (if (#{32 64} face) 96 face)
          enabled? (not-every? #(= face (bit-and mask (:face % 0))) selected)
          styled (map (fn [run]
                        (let [bits (bit-or (bit-and (:face run 0) (bit-not mask)) (if enabled? face 0))]
                          (if (zero? bits) (dissoc run :face) (assoc run :face bits)))) selected)]
      (compact (concat before styled after)))))

(defn with-runs [caption runs]
  (cond-> (assoc caption :text (text runs))
    (or (:runs caption) (some #(seq (dissoc % :text)) runs)) (assoc :runs (vec runs))))
