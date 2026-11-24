(ns molsketch-cljs.formula-text
  (:require [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.captions :as captions]))

(def ^:private formula-parts #"[A-Z][a-z]?|[0-9]+|[()\[\]·]")
(def ^:private organic-symbols #{:H :B :C :N :O :F :Si :P :S :Cl :Se :Br :Te :I :As})
(def ^:private group-symbols #{:Me :Et :Pr :Bu :Ph :Bn :Ac :Cy :Ts :Tf :R})

(defn- charge-parts [token]
  (let [[_ body sign after] (re-matches #"(.+?)([+−-])([0-9]*)" token)
        [_ element magnitude] (when (and sign (empty? after)) (re-matches #"([A-Z][a-z]?|.*\])([0-9]+)" body))
        explicit-magnitude? (and element (or (str/ends-with? element "]")
                                             (and (atoms/element-set (keyword element))
                                                  (not (organic-symbols (keyword element))))))]
    (cond explicit-magnitude? [element (str magnitude sign)]
          sign [body (str sign after)]
          :else [token nil])))

(defn- balanced? [parts]
  (empty?
   (reduce (fn [stack part]
             (case part
               ("(" "[") (conj stack part)
               ")" (if (= "(" (peek stack)) (pop stack) (reduced [part]))
               "]" (if (= "[" (peek stack)) (pop stack) (reduced [part]))
               stack))
           [] parts)))

(defn- scripts [token start]
  (let [[body charge] (charge-parts token)
        parts (re-seq formula-parts body)
        elements (filter #(re-matches #"[A-Z][a-z]?" %) parts)]
    (when (and (= body (apply str parts)) (seq elements) (balanced? parts)
               (every? #(or (atoms/element-set (keyword %)) (group-symbols (keyword %))) elements))
      (loop [[part & more] parts, at start, previous nil, scripts []]
        (if part
          (let [end (+ at (count part))
                after-group? (or (#{")" "]"} previous) (re-matches #"[A-Za-z]+" (or previous "")))
                isotope? (and (= previous "[") (some? (first more)))]
            (recur more end part
                   (cond-> scripts
                     (and (or after-group? isotope?) (re-matches #"[0-9]+" part))
                     (conj [at end (if isotope? 64 32)]))))
          (cond-> scripts charge (conj [at (+ at (count charge)) 64])))))))

(defn clear-automatic [runs]
  (captions/compact
   (map (fn [run]
          (if (:auto-script? run)
            (let [face (bit-and (:face run) 31)]
              (cond-> (dissoc run :auto-script? :face) (pos? face) (assoc :face face)))
            run)) runs)))

(defn format-runs [runs]
  (let [runs (clear-automatic runs)
        tokens (.matchAll (captions/text runs) (js/RegExp. "[A-Za-z0-9()\\[\\]·+−-]+" "g"))
        ranges (mapcat #(scripts (aget % 0) (.-index %)) (js/Array.from tokens))]
    (loop [[range & more] ranges, remaining runs, offset 0, result []]
      (if-let [[start end face] range]
        (let [[prefix rest] (captions/split-runs remaining (- start offset))
              [selected tail] (captions/split-runs rest (- end start))
              styled (map (fn [run]
                            (if (or (:manual-script? run) (pos? (bit-and (:face run 0) 96))) run
                              (captions/chemical-charge-glyph
                               (assoc run :face (bit-or (:face run 0) face) :auto-script? true)))) selected)]
          (recur more tail end (into (into result prefix) styled)))
        (captions/compact (into result remaining))))))

(defn format-by-default? [caption]
  (if (contains? caption :formula-format?)
    (:formula-format? caption)
    (let [runs (captions/editing-runs caption)]
      (= runs (format-runs runs)))))

(defn interpreted-label [value]
  (let [value (str/trim (str/replace value #"[−⁻]" "-"))]
    (try
      (let [{:keys [label element-list generic-nickname] :as properties} (atoms/parse-label value)]
        (when (and (not element-list) (not generic-nickname)
                   (or (nil? label) (abbreviations/known-label? label)))
          (atoms/update-node {} properties)))
      (catch :default _ nil))))
