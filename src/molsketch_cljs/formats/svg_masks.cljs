(ns molsketch-cljs.formats.svg-masks
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            ["colord" :as colour]
            [molsketch-cljs.formats.emf-svg :as svg]))

(def ^:private inherited-style
  (into svg/inherited-style [:stop-color :stop-opacity :color-interpolation
                             :word-spacing :letter-spacing :font-stretch :font-variant]))

(defn- element? [node]
  (and (vector? node) (keyword? (first node)) (map? (second node))))

(defn- references [tree]
  (let [index (volatile! {})]
    (letfn [(visit [node style]
              (if (element? node)
                (let [[_ attrs & children] node
                      style (merge style (into {} (remove (comp #{"inherit"} val))
                                               (select-keys attrs inherited-style)))]
                  (when-let [id (:id attrs)]
                    (vswap! index assoc id {:node node :style style}))
                  (run! #(visit % style) children))
                (when (sequential? node)
                  (run! #(visit % style) node))))]
      (visit tree {})
      @index)))

(defn- local-id [value]
  (when (string? value)
    (second (re-matches #"url\(#([^)]+)\)" value))))

(defn- white-paint [value]
  (if (string? value)
    (let [paint (colour/colord value)]
      (if (.isValid paint)
        (let [alpha (.alpha paint)]
          (if (= 1 alpha) "#ffffff" (str "rgba(255,255,255," alpha ")")))
        value))
    value))

(def ^:private paint-references [:fill :stroke :marker-start :marker-mid :marker-end])
(def ^:private href-references #{:use :linearGradient :radialGradient :pattern})
(def ^:private paint-servers #{:linearGradient :radialGradient :pattern :marker})
(def ^:private white-defaults {:fill "#ffffff" :stop-color "#ffffff" :color "#ffffff"})
(def ^:private image-filter "molsketch-mask-image-white")

(defn- white-image-filter []
  [:filter {:id image-filter :x 0 :y 0 :width 1 :height 1 :color-interpolation-filters "sRGB"}
   [:feColorMatrix {:type "matrix" :values "0 0 0 0 1 0 0 0 0 1 0 0 0 0 1 0 0 0 1 0"}]])

(defn- remap-links [attrs keys target]
  (reduce (fn [attrs key]
            (if-some [replacement (some-> (local-id (attrs key)) target)]
              (assoc attrs key (str "url(#" replacement ")"))
              attrs))
          attrs keys))

(defn- whiten-paints [attrs]
  (reduce (fn [attrs key]
            (if (contains? attrs key) (update attrs key white-paint) attrs))
          attrs [:fill :stroke :color :stop-color]))

(defn- alpha-mask? [[tag attrs]]
  (and (= :mask tag) (= "alpha" (some-> (or (get-in attrs [:style :mask-type]) (:mask-type attrs)) str/lower-case))))

(defn- mask-box [attrs]
  (merge {:x "-10%" :y "-10%" :width "120%" :height "120%"} (select-keys attrs [:x :y :width :height])))

(defn- relative-length [value]
  (if (and (string? value) (str/ends-with? value "%"))
    (/ (js/parseFloat value) 100)
    value))

(defn- clip-rectangle [id units box]
  [:clipPath {:id id :clipPathUnits units} [:rect box]])

(defn- wrap-clip [clip content]
  (into [:g {:clip-path (str "url(#" clip ")")}] content))

(defn- clip-target [tag attrs children clip]
  (if (:clip-path attrs)
    ;; Both clips refer to the same user space and original bounding box.
    (let [wrapper (select-keys attrs [:id :transform])]
      [:g (assoc wrapper :clip-path (str "url(#" clip ")"))
       (into [tag (apply dissoc attrs (keys wrapper))] children)])
    (into [tag (assoc attrs :clip-path (str "url(#" clip ")"))] children)))

(defn portable
  "Give alpha masks white paint and explicit extents for SVG 1.1 readers."
  [tree]
  (let [index (references tree)
        defs (volatile! [])
        aliases (volatile! {})
        masks (volatile! {})
        image? (volatile! false)
        fresh-id (fn [kind] (str "molsketch-mask-" kind "-" (+ (count @aliases) (count @masks))))]
    (letfn [(paint-reference [id]
              (when-let [{:keys [node style]} (index id)]
                (or (@aliases id)
                    (let [alias (fresh-id "paint")
                          node (if (paint-servers (first node))
                                 (update node 1 #(merge white-defaults style %))
                                 node)]
                      (vswap! aliases assoc id alias)
                      (let [definition (assoc-in (white-tree node) [1 :id] alias)]
                        (vswap! defs conj definition))
                      alias))))
            (white-tree [node]
              (if (element? node)
                (let [[tag attrs & children] node
                      attrs (remap-links (whiten-paints (dissoc attrs :id)) paint-references paint-reference)
                      ;; stop-color defaults to black and is not inherited.
                      attrs (if (and (= :stop tag) (nil? (:stop-color attrs)))
                              (assoc attrs :stop-color "#ffffff")
                              attrs)
                      attrs (if (href-references tag)
                              (reduce (fn [attrs key]
                                        (if-let [alias (some-> (attrs key) (subs 1) paint-reference)]
                                          (assoc attrs key (str "#" alias)) attrs))
                                      attrs [:href :xlink-href])
                              attrs)
                      attrs (if (= tag :image)
                              (do (vreset! image? true)
                                  (assoc attrs :filter (str "url(#" image-filter ")")))
                              attrs)]
                  (paint-mask (into [tag attrs] (map white-tree) children)))
                node))
            (portable-mask [id]
              (or (@masks id)
                  (when-let [{:keys [node style]} (index id)]
                    (when (alpha-mask? node)
                      (let [[_ attrs & children] node
                            alias (fresh-id "alpha")
                            clip (str alias "-extent")
                            units (or (:maskUnits attrs) "objectBoundingBox")
                            same-space? (= units (or (:maskContentUnits attrs) "userSpaceOnUse"))
                            box (mask-box attrs)
                            box (if (= units "objectBoundingBox")
                                  (update-vals box relative-length) box)
                            record {:id alias :target-clip (when-not same-space? clip)}]
                        (vswap! masks assoc id record)
                        (let [[tag style & children]
                              (white-tree (into [:mask (merge white-defaults style attrs)] children))]
                          (vswap! defs conj (clip-rectangle clip (if same-space? "userSpaceOnUse" units) box)
                                  (into [tag (assoc style :id alias)]
                                        (if same-space? [(wrap-clip clip children)] children))))
                        record)))))
            (paint-mask [node]
              (if (element? node)
                (let [[tag attrs & children] node]
                  (if-let [{:keys [id target-clip]} (some-> (:mask attrs) local-id portable-mask)]
                    (let [attrs (assoc attrs :mask (str "url(#" id ")"))]
                      (if target-clip
                        (clip-target tag attrs children target-clip)
                        (into [tag attrs] children)))
                    node))
                node))]
      (let [tree (walk/postwalk paint-mask tree)]
        [(when (seq @defs) (into (cond-> [:defs] @image? (conj (white-image-filter))) @defs)) tree]))))
