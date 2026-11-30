(ns molsketch-cljs.formats.svg
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            ["colord" :as colour]
            [goog.crypt :as crypt]
            [goog.crypt.base64 :as base64]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.embedded-artwork :as embedded]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg-gradients :as gradients]
            [molsketch-cljs.formats.svg-masks :as masks]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-artwork :as raster]
            [molsketch-cljs.raster-pixels :as pixels]
            [molsketch-cljs.svg-artwork :as svg-artwork]))

(defn- editable-frame [element document]
  (let [parts (str/split (str/trim (or (.getAttribute element "viewBox") "")) #"[\s,]+")
        values (mapv js/Number parts)]
    (if (and (= 4 (count values)) (every? js/Number.isFinite values) (every? pos? (drop 2 values)))
      (zipmap [:left :top :width :height] values)
      (drawing/export-frame document))))

(defn- read-image [text]
  (let [document (xml/parse text)
        element (.-documentElement document)
        entries (.-childNodes element)
        metadata (first (for [i (range (.-length entries)) :let [node (.item entries i)]
                              :when (and (= "metadata" (.-nodeName node))
                                         (= "molsketch" (.getAttribute node "id")))] node))]
    (if metadata
      (let [document (native/read (.-textContent metadata))
            {:keys [left top width height]} (editable-frame element document)]
        {:document document :editable? true :size [width height]
         :centre [(+ left (/ width 2)) (+ top (/ height 2))]})
      (let [[object omitted?] (svg-artwork/from-source text)]
        {:centre (:center object) :size (embedded/dimensions object)
         :document (cond-> (assoc m/blank :objects {1 object})
                     omitted?
                     (assoc :warnings [{:kind :svg-import :items #{[:objects 1]}
                                        :message "SVG imported as artwork. Unsupported SVG content was omitted."}]))}))))

(defn read [text] (:document (read-image text)))

(def data-url-prefix "data:image/svg+xml;base64,")
(def ^:private data-url-header #"(?i)^data:image/svg\+xml(?:;[^,]*)?,")

(defn data-url [source]
  (str data-url-prefix (base64/encodeByteArray (crypt/stringToUtf8ByteArray source))))

(defn data-url? [source]
  (boolean (re-find data-url-header source)))

(defn data-url-source [source]
  (if-let [header (re-find data-url-header source)]
    (let [payload (js/decodeURIComponent (subs source (count header)))]
      (if (re-find #"(?i);base64,$" header)
        (crypt/utf8ByteArrayToString (base64/decodeStringToByteArray payload))
        payload))
    (throw (ex-info "Expected an SVG data URL" {}))))

(defn read-data-url [source] (read (data-url-source source)))

(defn read-image-url [source] (read-image (data-url-source source)))

(defn- portable-image-clips [tree]
  (walk/postwalk
   (fn [node]
     (let [attrs (when (and (vector? node) (= :image (first node))) (second node))]
       (if (some-> (:clip-path attrs) (str/starts-with? "url(#"))
         ;; Word offsets a clip attached directly to an image. Keep the clip,
         ;; its transform and any <use> target in the same coordinate system.
         (let [wrapper (select-keys attrs [:id :transform :clip-path])]
           [:g wrapper (assoc node 1 (apply dissoc attrs (keys wrapper)))])
         node)))
   tree))

(defn- translucent-colour [value]
  (when (string? value)
    (let [value (str/lower-case value)]
      (if (= "transparent" value)
        ["#000000" 0]
        (when (re-find #"^(?:#[0-9a-f]{4}$|#[0-9a-f]{8}$|(?:rgb|hsl)a?\()" value)
          (let [paint (colour/colord value)
                alpha (.alpha paint)]
            (when (and (.isValid paint) (< alpha 1))
              [(subs (.toHex paint) 0 7) alpha])))))))

(defn- opacity-number [value]
  (if (nil? value)
    1
    (when-let [[_ amount percent] (re-matches #"([+-]?(?:\d*\.\d+|\d+\.?)(?:[eE][+-]?\d+)?)(%?)" (str/trim (str value)))]
      (max 0 (min 1 (/ (js/Number amount) (if (= "%" percent) 100 1)))))))

(defn- portable-opacity [attrs]
  ;; Some SVG readers expect the SVG 1.1 numeric form of opacity.
  (reduce (fn [attrs key]
            (let [value (attrs key)]
              (if (and (string? value) (str/ends-with? (str/trim value) "%"))
                (if-some [opacity (opacity-number value)] (assoc attrs key opacity) attrs)
                attrs)))
          attrs [:opacity :fill-opacity :stroke-opacity :stop-opacity]))

(defn- solid-gradient [[[rgb alpha] id]]
  (let [stop {:stop-color rgb :stop-opacity alpha}]
    [:linearGradient {:id id :gradientUnits "userSpaceOnUse" :x1 0 :y1 0 :x2 1 :y2 0}
     [:stop (assoc stop :offset 0)] [:stop (assoc stop :offset 1)]]))

(defn- portable-stop [attrs]
  (or (when-let [[rgb alpha] (translucent-colour (:stop-color attrs))]
        (when-let [opacity (opacity-number (:stop-opacity attrs))]
          (assoc attrs :stop-color rgb :stop-opacity (* alpha opacity))))
      attrs))

(defn- svg-element? [node]
  (and (vector? node) (keyword? (first node)) (map? (second node))))

(def ^:private painted-elements
  #{:path :rect :circle :ellipse :line :polygon :polyline :text :tspan})

(def ^:private paint-properties [:fill :stroke])

(defn- paint-style [inherited attrs]
  (reduce (fn [style property]
            (let [value (get attrs property)
                  keyword-value (some-> value str str/lower-case)]
              (if (or (nil? value)
                      (#{"inherit" "unset"} keyword-value)
                      (and (= :color property) (= "currentcolor" keyword-value)))
                style
                (assoc style property value))))
          inherited [:color :fill :stroke]))

(defn- resolve-current-colour [attrs style properties]
  (reduce (fn [attrs property]
            (if (= "currentcolor" (some-> (get style property) str str/lower-case))
              (let [colour (:color style)]
                (assoc attrs property (or (when (translucent-colour colour) colour)
                                          "currentColor")))
              attrs))
          attrs properties))

(defn- inherited-paints [tree]
  (let [reused (into #{} (keep (fn [node]
                                (when (and (svg-element? node) (= :use (first node)))
                                  (let [attrs (second node)]
                                    (some-> (or (:href attrs) (:xlink-href attrs)) (subs 1))))))
                     (tree-seq sequential? seq tree))]
    (letfn [(visit [node inherited]
              (if (svg-element? node)
                (let [[tag attrs & children] node
                      ;; A <use> target inherits from its caller. Only resolve
                      ;; the colours declared within the reused subtree.
                      style (paint-style (if (reused (:id attrs)) {} inherited) attrs)
                      attrs (cond
                              (painted-elements tag) (resolve-current-colour attrs style paint-properties)
                              (= tag :stop) (resolve-current-colour attrs (assoc style :stop-color (:stop-color attrs))
                                                                    [:stop-color])
                              :else attrs)]
                  ;; Pass authored styles to children, including tspans whose
                  ;; own colour can override a transparent parent text run.
                  (into [tag attrs] (map #(visit % style)) children))
                (if (sequential? node) (mapv #(visit % inherited) node) node)))]
      (visit tree {}))))

(defn- portable-paints [tree]
  (let [paints (volatile! {})
        paint-url (fn [colour]
                    ;; Embedded IDs are scoped to an artwork object. Use a
                    ;; separate prefix for shared paint servers in this export.
                    (let [id (or (get @paints colour)
                                 (str "molsketch-solid-paint-" (count @paints)))]
                      (vswap! paints assoc colour id)
                      (str "url(#" id ")")))
        tree (walk/postwalk
              (fn [node]
                (if (and (vector? node) (map? (second node)))
                  (let [[tag attrs] node
                        attrs (portable-opacity attrs)]
                    (assoc node 1
                           (if (= tag :stop)
                             (portable-stop attrs)
                             (reduce (fn [attrs key]
                                       (if-let [[_ alpha :as colour] (translucent-colour (attrs key))]
                                         ;; Keep alpha with its paint so an opaque
                                         ;; child can override the inherited fill.
                                         (assoc attrs key (if (zero? alpha) "none" (paint-url colour)))
                                         attrs))
                                     attrs paint-properties))))
                  node))
              (inherited-paints tree))]
    [(when (seq @paints) (into [:defs] (map solid-gradient) (sort-by val @paints))) tree]))

(defn artwork [document {:keys [left top width height]}]
  (let [embedded? (seq (drawing/embedded-artwork-items document))
        structure (drawing/structure document)
        [defs structure] (if embedded?
                           (let [[masks structure] (masks/portable (portable-image-clips structure))
                                 [paints tree] (portable-paints [masks structure])
                                 [gradients [masks structure]] (gradients/portable tree)]
                             [(when (or masks paints gradients)
                                (into [:defs] (mapcat #(drop 1 %) [masks paints gradients])))
                              structure])
                           [nil structure])]
    (cond-> [:svg (cond-> {:xmlns svg-artwork/svg-uri :version "1.1"
                           :width (str width "pt") :height (str height "pt")
                           :viewBox (str left " " top " " width " " height)}
                    embedded? (assoc :xmlns:xlink "http://www.w3.org/1999/xlink"))]
      defs (conj defs)
      true (conj structure))))

(defn- serialize [document [tag attributes & drawing]]
  (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
       (xml/hiccup [tag attributes [:metadata {:id "molsketch"} (native/write document)] drawing])))

(defn write [document]
  (serialize document (artwork document (drawing/export-frame document))))

(defn- portable-images [tree replacements]
  (walk/postwalk
   (fn [node]
     (if-let [png (some-> (raster/image-url node) replacements)]
       (update node 1 #(assoc (dissoc % :href) :xlink-href png))
       node))
   tree))

(defn prepare-drawing
  "Return the SVG export immediately, or a promise when WebP images need conversion."
  [document frame]
  (let [tree (artwork document frame)
        webp (filter #(str/starts-with? % "data:image/webp;base64,") (raster/image-urls tree))]
    (if (seq webp)
      (-> (js/Promise.all
           (into-array (map (fn [source]
                              (.then (pixels/png-data-url source) #(vector source %) (constantly nil)))
                            webp)))
          (.then (fn [results]
                   (let [replacements (into {} (keep identity) (array-seq results))]
                     {:source (serialize document (portable-images tree replacements))
                      :warnings (when (< (count replacements) (count webp))
                                  ["Some WebP images could not be converted to PNG and may be missing in other SVG applications."])}))))
      {:source (serialize document tree)})))

(defn export-drawing [document]
  (js/Promise.resolve (prepare-drawing document (drawing/export-frame document))))
