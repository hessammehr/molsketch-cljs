(ns molsketch-cljs.svg-styles
  "Resolve portable static SVG rules before the artwork enters the drawing."
  (:require [clojure.string :as str]))

(def ^:private delimiters {"(" ")" "[" "]" "{" "}"})

(def marker-properties ["marker-start" "marker-mid" "marker-end"])

(defn- tokens [source]
  ;; Keep quoted strings and escapes whole so their punctuation cannot split a rule.
  (remove #(str/starts-with? % "/*")
          (re-seq #"/\*[\s\S]*?(?:\*/|$)|\"(?:\\[\s\S]|[^\"\\])*\"|'(?:\\[\s\S]|[^'\\])*'|\\[\s\S]|[^{}()\[\];,\"'/\\]+|[\s\S]" source)))

(defn- through [input stops]
  (loop [remaining input parts [] closing []]
    (if-let [token (first remaining)]
      (if (and (empty? closing) (stops token))
        [(str/trim (apply str parts)) token (next remaining)]
        (recur (next remaining) (conj parts token)
               (cond
                 (= token (peek closing)) (pop closing)
                 (delimiters token) (conj closing (delimiters token))
                 :else closing)))
      [(str/trim (apply str parts)) nil nil])))

(defn- split-at-delimiter [input delimiter]
  (loop [input input parts []]
    (let [[text _ rest] (through input #{delimiter})
          parts (conj parts text)]
      (if (seq rest) (recur rest parts) parts))))

(def ^:private font-shorthand
  #"(?i)^((?:(?:[a-z-]+|[1-9][0-9]{0,2}|1000)\s+)*)(0|(?:\d*\.\d+|\d+)(?:px|pt|pc|in|cm|mm|q|em|rem|ex|ch|%)|(?:x{1,2}-)?small|(?:x{1,3}-)?large|medium|smaller|larger)\s+(.+)$")

(def ^:private font-defaults
  {"font-style" "normal" "font-variant" "normal" "font-weight" "normal"
   "font-stretch" "normal" "font-kerning" "auto"})

(defn- font-modifier [word]
  (case word
    ("italic" "oblique") "font-style"
    "small-caps" "font-variant"
    ("bold" "bolder" "lighter") "font-weight"
    ("ultra-condensed" "extra-condensed" "condensed" "semi-condensed"
     "semi-expanded" "expanded" "extra-expanded" "ultra-expanded") "font-stretch"
    (when (re-matches #"(?:[1-9][0-9]{0,2}|1000)" word) "font-weight")))

(defn- expand-font [value]
  (when-let [[_ prefix size family] (re-matches font-shorthand value)]
    (let [words (re-seq #"\S+" (str/lower-case prefix))
          modifiers (mapv (juxt font-modifier identity) (remove #{"normal"} words))
          overrides (into {} modifiers)]
      (when (and (<= (count words) 4)
                 (= (count modifiers) (count overrides))
                 (not (contains? overrides nil)))
        (merge font-defaults overrides {"font-size" size "font-family" family})))))

(defn declarations [source allowed? omitted!]
  (into []
        (mapcat (fn [text]
                  (when (seq text)
                    (let [[_ property raw] (re-matches #"([A-Za-z-]+)\s*:\s*([\s\S]+)" text)
                          property (some-> property str/lower-case)
                          important (when raw (re-find #"(?i)\s*!\s*important\s*$" raw))
                          value (when raw (str/trim (if important (subs raw 0 (- (count raw) (count important))) raw)))
                          properties (case property
                                       "font" (expand-font value)
                                       "marker" (map #(vector % value) marker-properties)
                                       [[property value]])]
                      (if (and property (seq value) (seq properties) (every? #(apply allowed? %) properties))
                        (map (fn [[key setting]] [key setting (if important 1 0)]) properties)
                        (do (omitted!) nil))))))
        (split-at-delimiter (tokens (or source "")) ";")))

(defn- compound [selector]
  (when (re-matches #"(?:[A-Za-z_][A-Za-z0-9_-]*|\*)?(?:[.#][A-Za-z_-][A-Za-z0-9_-]*)*" selector)
    (let [terms (re-seq #"([.#]?)([A-Za-z_-][A-Za-z0-9_-]*|\*)" selector)]
      (when (seq terms)
        (let [by-kind (group-by second terms)
              tag (some-> (get by-kind "") first last)
              ids (mapv last (get by-kind "#"))
              classes (mapv last (get by-kind "."))
              element (when-not (= tag "*") tag)]
          {:tag element :ids ids :classes classes
           :specificity [(count ids) (count classes) (if element 1 0)]})))))

(defn- selector [source]
  (let [parts (vec (re-seq #">|\s+|[^>\s]+" (str/replace source #"\s*>\s*" ">")))
        compounds (mapv compound (take-nth 2 parts))
        combinators (vec (take-nth 2 (rest parts)))]
    (when (and (odd? (count parts)) (every? some? compounds))
      {:compounds compounds :combinators combinators
       :specificity (reduce #(mapv + %1 %2) [0 0 0] (map :specificity compounds))})))

(defn stylesheet [source allowed? omitted!]
  (loop [input (tokens source) result []]
    (let [[header separator rest] (through input #{"{" ";" "}"})]
      (cond
        (and (empty? header) (nil? separator)) result
        (= "{" separator)
        (let [[body end remaining] (through rest #{"}"})]
          (if (and end (not (str/starts-with? header "@")))
            (let [declarations (declarations body allowed? omitted!)
                  selectors (keep (fn [text] (or (selector text) (do (omitted!) nil)))
                                  (split-at-delimiter (tokens header) ","))]
              (recur remaining (into result (map #(assoc % :declarations declarations)) selectors)))
            (do (omitted!) (recur remaining result))))
        :else (do (omitted!) (recur rest result))))))

(defn subject [{:keys [name attrs]}]
  {:tag name :id (attrs "id") :classes (set (str/split (or (attrs "class") "") #"\s+"))})

(defn- match-compound? [{:keys [tag ids classes]} element]
  (and element (or (nil? tag) (= tag (:tag element)))
       (every? #(= % (:id element)) ids)
       (every? (:classes element) classes)))

(defn- matches? [{:keys [compounds combinators]} element ancestors]
  (letfn [(step [index element ancestors]
            (and (match-compound? (compounds index) element)
                 (or (zero? index)
                     (if (= ">" (combinators (dec index)))
                       (step (dec index) (first ancestors) (rest ancestors))
                       (loop [ancestors ancestors]
                         (when-let [parent (first ancestors)]
                           (or (step (dec index) parent (rest ancestors))
                               (recur (rest ancestors)))))))))]
    (step (dec (count compounds)) element ancestors)))

(defn attributes [rules element ancestors inline]
  (let [add (fn [entries specificity declarations]
              (reduce (fn [entries [property value important]]
                        (let [priority (into [important] specificity)
                              [previous] (get entries property)]
                          (if (and previous (pos? (compare previous priority))) entries
                            ;; Equal specificity uses the later declaration.
                            (assoc entries property [priority value]))))
                      entries declarations))
        entries (reduce (fn [entries {:keys [specificity declarations] :as rule}]
                          (if (matches? rule element ancestors)
                            (add entries (into [0] specificity) declarations)
                            entries))
                        {} rules)
        entries (add entries [1 0 0 0] inline)]
    (into {} (map (fn [[property [_ value]]] [property value])) entries)))
