(ns molsketch-cljs.svg-styles
  "Resolve portable static SVG rules before the artwork enters the drawing."
  (:require [clojure.string :as str]))

(def ^:private delimiters {"(" ")" "[" "]" "{" "}"})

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

(defn declarations [source allowed? omitted!]
  (into []
        (keep (fn [text]
                (when (seq text)
                  (let [[_ property raw] (re-matches #"([A-Za-z-]+)\s*:\s*([\s\S]+)" text)
                        property (some-> property str/lower-case)
                        important (when raw (re-find #"(?i)\s*!\s*important\s*$" raw))
                        value (when raw (str/trim (if important (subs raw 0 (- (count raw) (count important))) raw)))]
                    (if (and property (seq value) (allowed? property value))
                      [property value (if important 1 0)]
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
