(ns molsketch-cljs.raster-ink
  "Sample artwork alpha for selection and artwork clearance."
  (:require ["clipper-lib" :as clipper]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.raster-artwork :as raster]
            [molsketch-cljs.raster-pixels :as pixels]
            [molsketch-cljs.svg-artwork :as svg]
            [molsketch-cljs.util :as v]))

(defonce ^:private pending (js/WeakMap.))
(defonce ^:private masks (js/WeakMap.))
(defonce ^:private outlines (js/WeakMap.))
(defonce ^:private ink-revision (volatile! 0))

(defn revision [] @ink-revision)

(defn- png-alpha? [^js view]
  (when (>= (.-byteLength view) 26)
    ;; acTL and tRNS precede the first IDAT. The IHDR colour type can also carry alpha.
    (loop [offset 8, alpha? (#{4 6} (.getUint8 view 25))]
      (when (<= (+ offset 8) (.-byteLength view))
        (let [type (.getUint32 view (+ offset 4))]
          (case type
            0x6163544c false
            0x49444154 alpha?
            (recur (+ offset 12 (.getUint32 view offset)) (or alpha? (= type 0x74524e53)))))))))

(defn- sample-alpha? [{:keys [mime ^js bytes]}]
  (let [view (js/DataView. (.-buffer bytes) (.-byteOffset bytes) (.-byteLength bytes))]
    (case mime
      "image/png" (png-alpha? view)
      "image/webp" (when (>= (.-byteLength view) 21)
                     (case (.getUint32 view 12)
                       0x56503858 (let [flags (.getUint8 view 20)]
                                    ;; VP8X exposes both the alpha and animation flags.
                                    (= 0x10 (bit-and flags 0x12)))
                       0x5650384c true
                       false))
      false)))

(defn- sample-size [[w h]]
  (let [scale (min 1 (/ 192 (max w h)))]
    (mapv #(max 1 (js/Math.round (* scale %))) [w h])))

(defn- svg-sample-size [size]
  (let [scale (/ 384 (apply max size))]
    (mapv #(max 1 (js/Math.round (* scale %))) size)))

(defn- row-runs [^js rgba width y]
  (loop [x 0, start nil, runs []]
    (if (< x width)
      (if (pos? (aget rgba (+ (* 4 (+ x (* y width))) 3)))
        (recur (inc x) (or start x) runs)
        (recur (inc x) nil (cond-> runs start (conj [start y x (inc y)]))))
      (cond-> runs start (conj [start y width (inc y)])))))

(defn- merge-runs [rows]
  (mapcat (fn [column]
            (reduce (fn [boxes [l top r bottom :as row]]
                      (let [[_ start _ end] (peek boxes)]
                        (if (= top end)
                          (conj (pop boxes) [l start r bottom])
                          (conj boxes row))))
                    [] column))
          (vals (group-by (fn [[l _ r]] [l r]) rows))))

(defn- alpha-mask [{:keys [width height rgba]} rectangle-limit]
  (when rgba
    (let [runs (into [] (mapcat #(row-runs rgba width %)) (range height))]
      ;; A fully occupied image uses its usual frame. Keep an empty image
      ;; reachable by its frame so it can be removed or replaced.
      (when (and (seq runs) (not (and (= (count runs) height)
                                     (every? (fn [[l _ r]] (and (zero? l) (= r width))) runs))))
        (let [rectangles (vec (merge-runs runs))]
          (when (<= (count rectangles) rectangle-limit)
            (let [paths (into-array (map (comp polygon/integer-path v/box-corners) rectangles))
                  contours (polygon/combine (.. clipper -ClipType -ctUnion) paths nil nil)]
              {:size [width height] :rectangles rectangles
               :contours (mapv #(mapv polygon/point (array-seq %)) (array-seq contours))})))))))

(defn- sample-source! [{:keys [kind artwork] :as object}]
  (case kind
    :raster-artwork
    (when (#{"image/png" "image/webp"} (:mime artwork))
      (-> (js/Promise.resolve (raster/data-url artwork))
          (.then raster/read-data-url)
          (.then (fn [image] (when (sample-alpha? image) (pixels/rgba image sample-size))))))

    :svg-artwork
    (when (exists? js/document)
      (when-let [source (svg/ink-sample-source object svg-sample-size)]
        (pixels/rgba source identity)))

    nil))

(defn- prepare! [{:keys [kind artwork] :as object}]
  (when artwork
    (or (.get pending artwork)
        (let [ready (-> (js/Promise.resolve nil)
                        (.then #(sample-source! object))
                        ;; Keep fragmented pixels from delaying an SVG drop.
                        (.then #(alpha-mask % (if (= :svg-artwork kind) 8192 js/Infinity)))
                        (.then (fn [mask]
                                 (when mask
                                   (.set masks artwork mask)
                                   (vswap! ink-revision inc))))
                        (.catch (constantly nil)))]
          (.set pending artwork ready)
          ready))))

(defn prepare-document! [document]
  (let [queries (into-array (keep prepare! (vals (:objects document))))]
    (-> (js/Promise.all queries)
        (.then (constantly document)))))

(defn painted-outline [{:keys [artwork center major minor] :as object}]
  (when-let [{[w h] :size :keys [contours rectangles]} (.get masks artwork)]
    (or (.get outlines object)
        (let [horizontal (v/displacement center major)
              vertical (v/displacement center minor)
              [hx hy] horizontal
              [vx vy] vertical
              axis-aligned? (or (< (max (abs hy) (abs vx)) 1e-12) (< (max (abs hx) (abs vy)) 1e-12))
              origin (v/displacement (v/translate horizontal vertical) center)
              project (fn [[x y]]
                        (v/translate origin (v/translate (v/scale horizontal (/ (* 2 x) w))
                                                         (v/scale vertical (/ (* 2 y) h)))))
              contours (mapv #(mapv project %) contours)
              edges (into [] (mapcat v/polygon-edges) contours)
              outline (cond-> {:box (v/points-box (mapcat identity contours)) :contours contours :edges edges
                               :boundary (mapv #(vector % (v/segment-box % 0)) edges)}
                        axis-aligned? (assoc :rectangles (mapv #(v/points-box (map project (v/box-corners %))) rectangles)))]
          (.set outlines object outline)
          outline))))
