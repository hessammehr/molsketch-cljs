(ns molsketch-cljs.caption-clipboard
  (:require ["colord" :as colour]
            [clojure.string :as str]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.typography :as typography]))

(defn plain-text [text]
  (str/replace text #"\r\n?" "\n"))

(defn- format-node [document style {:keys [text size color face] :or {face 0} :as run}]
  (let [{:keys [family bold? italic?]} (typography/font style run)
        span (.createElement document "span")
        css (.-style span)
        script ({32 "sub" 64 "sup"} (bit-and face 96))
        content (if script (.createElement document script) span)]
    (set! (.-whiteSpace css) "pre-wrap")
    (set! (.-fontFamily css) family)
    (set! (.-fontSize css) (str (or size (:font-size style)) "pt"))
    (set! (.-color css) (or color (:color style)))
    (set! (.-fontWeight css) (if bold? "bold" "normal"))
    (set! (.-fontStyle css) (if italic? "italic" "normal"))
    (when (pos? (bit-and face 4)) (set! (.-textDecoration css) "underline"))
    (set! (.-textContent content) text)
    (when script (.appendChild span content))
    span))

(defn write! [document clipboard style runs]
  (let [visible (mapv captions/chemical-charge-glyph runs)
        fragment (.createElement document "div")]
    (doseq [run visible] (.appendChild fragment (format-node document style run)))
    (.setData clipboard "text/plain" (captions/text visible))
    (.setData clipboard "text/html" (.-innerHTML fragment))))

(defn- point-size [value]
  (when-let [[_ number unit] (re-matches #"([0-9]+(?:\.[0-9]*)?|\.[0-9]+)(pt|px)" value)]
    (let [size (* (js/parseFloat number) (if (= unit "px") 0.75 1))]
      (when (and (js/Number.isFinite size) (pos? size)) size))))

(defn- colour-value [value]
  (let [paint (colour/colord value)]
    (when (and (.isValid paint) (= 1 (.alpha paint))) (str/upper-case (.toHex paint)))))

(defn- styled-run [element inherited]
  (let [name (.-localName element)
        css (.-style element)
        weight (.-fontWeight css)
        font-style (.-fontStyle css)
        vertical (.-verticalAlign css)
        inherited-face (:face inherited 0)
        bold? (cond (not-empty weight) (or (contains? #{"bold" "bolder"} weight) (>= (js/Number weight) 600))
                    (#{"b" "strong"} name) true :else (pos? (bit-and 1 inherited-face)))
        italic? (cond (not-empty font-style) (boolean (re-find #"^(italic|oblique)" font-style))
                      (#{"i" "em"} name) true :else (pos? (bit-and 2 inherited-face)))
        underline? (or (#{"u" "ins"} name) (pos? (bit-and 4 inherited-face))
                       (str/includes? (.-textDecoration css) "underline"))
        script (case vertical "sub" 32 "super" 64 "baseline" 0
                     (case name "sub" 32 "sup" 64 (bit-and 96 inherited-face)))
        bits (+ (if bold? 1 0) (if italic? 2 0) (if underline? 4 0) script)
        font (-> (.-fontFamily css) (str/split #"," 2) first str/trim (str/replace #"^[\"']|[\"']$" ""))
        size (point-size (.-fontSize css))
        color (colour-value (.-color css))]
    (cond-> (dissoc inherited :face)
      (pos? bits) (assoc :face bits)
      (and (not (str/blank? font)) (not (re-find #"[<>;{}\r\n]" font))
           (not (#{"initial" "inherit" "unset" "revert" "revert-layer"} font))) (assoc :font font)
      size (assoc :size size)
      color (assoc :color color))))

(defn- read-node [node run]
  (case (.-nodeType node)
    3 [(assoc run :text (plain-text (.-nodeValue node)))]
    1 (case (.-localName node)
        ("script" "style" "template" "iframe" "object" "svg" "math") nil
        "br" [{:text "\n"}]
        (when (and (.-style node) (not (.-hidden node)) (not= "none" (.. node -style -display)))
          (let [runs (into [] (mapcat #(read-node % (styled-run node run))) (array-seq (.-childNodes node)))]
            (cond-> runs
              (#{"div" "p" "li" "pre"} (.-localName node)) (conj {:text "\n"})))))
    nil))

(defn read-runs [document html plain]
  (when-not (str/blank? html)
    ;; A template keeps clipboard HTML detached. Read only text and supported inline styling.
    (let [template (.createElement document "template")
          _ (set! (.-innerHTML template) html)
          runs (captions/compact (mapcat #(read-node % {}) (array-seq (.. template -content -childNodes))))
          text (captions/text runs)
          runs (cond (nil? plain) runs
                     (= plain text) runs
                     (= (str plain "\n") text) (first (captions/split-runs runs (count plain))))]
      (when (and (seq runs) (or (nil? plain) (some #(> (count %) 1) runs))) runs))))
