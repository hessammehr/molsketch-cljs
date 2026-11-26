(ns molsketch-cljs.formats.svg-gradients
  (:require [clojure.string :as str]
            ["colord" :as colour]
            [molsketch-cljs.formats.emf-svg :as svg]))

(defn- element? [node]
  (and (vector? node) (keyword? (first node)) (map? (second node))))

(defn- paint-id [value]
  (when (string? value) (second (re-matches #"url\(#([^)]+)\)" value))))

(defn- read-stop [[_ attrs]]
  (let [paint (colour/colord (:stop-color attrs "#000000"))]
    (when (.isValid paint)
      (let [rgb (.toRgb paint)
            clamp #(max 0 (min 1 %))]
        {:offset (clamp (svg/length-in (:offset attrs) 1))
         :rgb [(aget rgb "r") (aget rgb "g") (aget rgb "b")]
         :opacity (* (.alpha paint) (clamp (svg/length-in (:stop-opacity attrs 1) 1)))}))))

(defn- stop-element [{:keys [offset rgb opacity]}]
  (let [hex (fn [channel] (.padStart (.toString (js/Math.round channel) 16) 2 "0"))]
    [:stop {:offset offset :stop-color (str "#" (apply str (map hex rgb))) :stop-opacity opacity}]))

(defn- monotonic-stops [nodes]
  (try
    (let [stops (mapv read-stop nodes)]
      (when (and (seq stops) (every? some? stops))
        (reduce (fn [result stop]
                  (conj result (update stop :offset max (or (:offset (peek result)) 0))))
                [] stops)))
    (catch cljs.core.ExceptionInfo _ nil)))

(defn- add-between [{a :offset rgb-a :rgb alpha-a :opacity}
                    {b :offset rgb-b :rgb alpha-b :opacity} linear?]
  (when (< a b)
    (let [difference (apply max (map #(abs (- %1 %2)) rgb-a rgb-b))
          ;; A premultiplied reader interpolates the product of colour and opacity.
          ;; In sRGB, split intervals to bound the error to a quarter of a channel level before rounding.
          steps (js/Math.ceil (js/Math.sqrt (* difference (abs (- alpha-b alpha-a)))))
          rgb-a (if linear? (mapv svg/srgb->linear rgb-a) rgb-a)
          rgb-b (if linear? (mapv svg/srgb->linear rgb-b) rgb-b)]
      (for [index (range 1 steps)
            :let [fraction (/ index steps)
                  lerp (fn [from to] (+ from (* fraction (- to from))))
                  rgb (mapv lerp rgb-a rgb-b)]]
        {:offset (lerp a b) :rgb (if linear? (mapv svg/linear->srgb rgb) rgb)
         :opacity (lerp alpha-a alpha-b)}))))

(defn- refined-stops [values interpolation]
  (when (seq values)
    (let [linear? (= interpolation "linearRGB")]
      (into [(first values)]
            (mapcat (fn [[from to]] (concat (add-between from to linear?) [to])))
            (partition 2 1 values)))))

(defn- percentage? [value] (and (string? value) (str/ends-with? value "%")))
(def ^:private geometry-lengths [:x :y :width :height :cx :cy :rx :ry :r :x1 :y1 :x2 :y2])
(def ^:private axis-keys [:x1 :y1 :x2 :y2])
(def ^:private dynamic-viewports #{:mask :pattern :marker :symbol :clipPath})

(defn- child-viewport [tag attrs viewport]
  (cond
    (or (= tag :svg) (dynamic-viewports tag))
    (or (some-> (svg/view-box attrs) (subvec 2))
        (when (= tag :svg)
          (let [[w h] viewport
                w-value (:width attrs) h-value (:height attrs)]
            (when (and (or w (and w-value (not (percentage? w-value))))
                       (or h (and h-value (not (percentage? h-value)))))
              [(svg/length-in (or w-value w) w) (svg/length-in (or h-value h) h)]))))
    :else viewport))

(defn- local-axis [{:keys [tag attrs] :as definition} shape shape-attrs viewport]
  (let [transform (:gradientTransform attrs)]
    (when (and (= tag :linearGradient) (some? transform) (not= "none" transform)
               (or viewport (not-any? percentage? (map shape-attrs geometry-lengths)))
               (or (not= "userSpaceOnUse" (:gradientUnits attrs)) viewport
                   (every? #(and (some? %) (not (percentage? %))) (map attrs axis-keys))))
      (try
        (when-let [bounds (svg/graphic-bounds shape shape-attrs (or viewport [0 0]))]
          (let [axis (svg/linear-axis-in-user-space definition viewport bounds)]
            (when (and (seq axis) (every? js/Number.isFinite (mapcat identity axis))) axis)))
        (catch cljs.core.ExceptionInfo _ nil)))))

(defn portable
  "Use explicit axes for transformed linear gradients and compatible colour and opacity ramps."
  [tree]
  (let [index (svg/reference-index tree)
        ;; Resolve inherited stops before refining any definition. A derived gradient can
        ;; interpolate the same authored stops in a different colour space.
        definition (memoize (fn [id]
                              (try
                                (let [gradient (svg/gradient-definition index id #{})]
                                  (assoc gradient :portable-stops
                                         (refined-stops (monotonic-stops (map first (:stops gradient)))
                                                        (:interpolation gradient))))
                                (catch cljs.core.ExceptionInfo _ nil))))
        reused (into #{} (keep (fn [node]
                                 (when (and (element? node) (= :use (first node)))
                                   (some-> (or (get-in node [1 :href]) (get-in node [1 :xlink-href])) (subs 1)))))
                     (tree-seq sequential? seq tree))
        defs (volatile! [])
        aliases (volatile! {})]
    (letfn [(move-paint [shape shape-attrs style viewport property]
              (let [id (paint-id (get style property))
                    {:keys [attrs interpolation portable-stops] :as gradient} (when id (definition id))]
                (when (seq portable-stops)
                  (when-let [axis (local-axis gradient shape shape-attrs viewport)]
                    (let [key [id axis]]
                      (or (@aliases key)
                          (let [alias (str "molsketch-gradient-" (count @defs))
                                coordinates (zipmap axis-keys (mapcat identity axis))
                                {:keys [spreadMethod]} attrs
                                gradient (merge coordinates {:id alias :gradientUnits "userSpaceOnUse"
                                                             :spreadMethod spreadMethod :color-interpolation interpolation})]
                            (vswap! aliases assoc key alias)
                            (vswap! defs conj (into [:linearGradient gradient] (map stop-element portable-stops)))
                            alias)))))))
            (visit [node viewport paint instantiated?]
              (if (element? node)
                (let [[tag attrs & children] node]
                  (if (#{:linearGradient :radialGradient} tag)
                    (let [{:keys [stops portable-stops]} (some-> (:id attrs) definition)]
                      (if (> (count portable-stops) (count stops))
                        (into [tag attrs] (map stop-element portable-stops))
                        node))
                    (let [reused? (contains? reused (:id attrs))
                          instantiated? (or instantiated? reused?)
                          viewport (try
                                     (child-viewport tag attrs (when-not reused? viewport))
                                     (catch cljs.core.ExceptionInfo _ nil))
                          own-paint (select-keys attrs [:fill :stroke])
                          paint (merge paint (into {} (remove (comp #{"inherit"} val)) own-paint))
                          display-paint (if instantiated? own-paint paint)
                          attrs (reduce (fn [attrs property]
                                          (if-let [alias (move-paint tag attrs display-paint viewport property)]
                                            (assoc attrs property (str "url(#" alias ")"))
                                            attrs))
                                        attrs [:fill :stroke])]
                      (into [tag attrs] (map #(visit % viewport paint instantiated?)) children))))
                (if (sequential? node) (mapv #(visit % viewport paint instantiated?) node) node)))]
      (let [tree (visit tree nil {} false)]
        [(when (seq @defs) (into [:defs] @defs)) tree]))))
