(ns molsketch-cljs.formats.cdx-ring-fills
  "Translate ring fills into closed, filled ChemDraw curves."
  (:require [clojure.string :as str]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-artwork-layers :as artwork-layers]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.util :as v]))

(def match-tolerance 0.025)

(defn near? [a b]
  (<= (v/distance a b) match-tolerance))

(defn straight-segment? [[a c1 c2 b]]
  (when-not (near? a b)
    (let [direction (v/normalize (v/displacement a b) 1)
          length (v/distance a b)
          projections (map #(v/inner-product direction (v/displacement a %)) [c1 c2])]
      (and (apply <= (- match-tolerance) (concat projections [(+ length match-tolerance)]))
           (every? #(<= (v/distance-line-section a b %) match-tolerance) [c1 c2])))))

(defn fill-colour [object colors]
  (let [props (:properties object)
        field (fn [tag] (some-> (get props tag) (cdx/integer false)))
        flags (field 0xa08)
        filled? (case (field 0xa37)
                  (nil 0) (pos? (bit-and flags 128))
                  2 true
                  false)
        foreground (get colors (field 0x301))
        background (get colors (field 0x302))]
    (when (and (= 0x8008 (:tag object))
               (or (pos? (bit-and flags 1)) (= [1] (get props 0xa38)))
               filled?
               (zero? (bit-and flags (bit-not 129)))
               (not-any? #(> (field %) 1) [0xa35 0xa36])
               (not= [0] (get props 0x11))
               (= foreground (or background foreground)))
      foreground)))

(defn page-path [tree path]
  (some #(when (= 0x8001 (:tag (get-in tree %))) %)
        (mapv #(subvec path 0 %) (range 2 (inc (count path)) 2))))

(defn curve-polygon [segments]
  (when (and (>= (count segments) 2) (every? straight-segment? segments))
    (let [start (ffirst segments)
          end (peek (peek segments))
          vertices (mapv first segments)]
      (cond-> vertices (not (near? start end)) (conj end)))))

(defn matching-face [vertices nodes faces]
  ;; Matching the vertices also proves that the curve follows the same edges.
  ;; Ambiguous coincident atoms and duplicate curves stay in the source tree.
  (let [ids (mapv (fn [point]
                    (let [matches (keep (fn [[id node]] (when (near? point (:pos node)) id)) nodes)]
                      (when (= 1 (count matches)) (first matches)))) vertices)
        boundary (ring-fills/boundary ids)]
    (when (faces boundary) boundary)))

(defn read-fills [tree document colors]
  (let [curves (into [] (keep (fn [[id {:keys [cdx-path beziers]}]]
                                (when-let [colour (fill-colour (get-in tree cdx-path) colors)]
                                  (when-let [vertices (curve-polygon beziers)]
                                    {:id id :colour colour :vertices vertices :page (page-path tree cdx-path)}))))
                    (:objects document))]
    (if (empty? curves)
      {:document document}
      (let [nodes (group-by #(page-path tree (:cdx-path (val %))) (:nodes document))
            faces (set (ring-fills/faces document))
            matches (keep (fn [{:keys [vertices page] :as curve}]
                            (when-let [face (matching-face vertices (nodes page) faces)]
                              (assoc curve :face face))) curves)
            unique (filter #(= 1 (count %)) (vals (group-by :face matches)))
            fills (map first unique)
            graphics (into {} (map (juxt :face :id)) fills)]
        {:document (cond-> document (seq fills)
                     (-> (assoc :ring-fills (into {} (map (juxt :face :colour)) fills))
                         (update :objects #(apply dissoc % (vals graphics)))))
         :graphics graphics}))))

(defn curve-points [points]
  ;; ChemDraw stores one outer handle before and after the cubic segments.
  (let [start (first points)
        handles (mapcat (fn [[a b]] [a (curves/interpolate a b (/ 1 3)) (curves/interpolate a b (/ 2 3))])
                        (aromatic/paired points))
        padded (concat [start] handles [start start])]
    (into (cdx/bytes (count padded) 2) (mapcat cdx/point) padded)))

(defn fill-curve [id points colour-id original]
  (let [x (map first points)
        y (map second points)
        bounds [[(apply min x) (apply min y)] [(apply max x) (apply max y)]]
        colour (cdx/bytes colour-id 2)]
    (-> (or original {:tag 0x8008 :id id :children []})
        (update :properties merge {0xa [1 0] 0x204 (into [] (mapcat cdx/point) bounds)
                                   0x301 colour 0x302 colour 0xa08 [129 0] 0xa23 (curve-points points)
                                   0xa37 [2 0]})
        (dissoc :xml-index))))

(defn legacy-depth? [tree graphics]
  (when (seq graphics)
    (let [ids (set (vals graphics))]
      (some #(and (ids (:id %)) (= [0 128] (get-in % [:properties 0xa]))) (source/objects tree)))))

(def drawable-tags
  #{0x8002 0x8003 0x8004 0x8005 0x8006 0x8007 0x8008 0x8009 0x8020 0x8021 0x8027})

(defn layer-page [page fill-ids layers]
  ;; ChemDraw 18 needs explicit positive depth on both the fills and the
  ;; artwork above them, including bonds and labels inside a fragment.
  (let [objects (rest (source/objects page))
        artwork (filter #(or (drawable-tags (:tag %)) (get-in % [:properties 0xa])) objects)
        foreground (remove (comp fill-ids :id) artwork)
        depth (fn [{:keys [id properties]}] [(if-let [z (get properties 0xa)] (cdx/integer z true) id) id])
        divisor (max 32766 (count foreground))
        ranks (if (seq layers)
                (let [depth (fn [{:keys [id] :as object}]
                              (into [(if (fill-ids id) -0.5 (get layers id 0))] (depth object)))
                      divisor (max 32767 (count artwork))]
                  (into {} (map-indexed (fn [index object] [(:id object) (inc (quot (* index 32767) divisor))]))
                        (sort-by depth artwork)))
                (into (zipmap fill-ids (repeat 1))
                      (map-indexed (fn [index object] [(:id object) (+ 2 (quot (* index 32766) divisor))]))
                      (sort-by depth foreground)))]
    (letfn [(apply-depth [{:keys [id children] :as object}]
              (cond-> object
                (seq children) (assoc :children (mapv apply-depth children))
                (ranks id) (assoc-in [:properties 0xa] (cdx/bytes (ranks id) 2))
                ;; The binary reader sees the one-byte Closed property as
                ;; CurveSpacing. Use the Closed bit on the outline instead.
                (and (fill-ids id) (= [1] (get-in object [:properties 0xa38])))
                (update :properties #(-> % (dissoc 0xa38)
                                         (assoc 0xa08 (cdx/bytes (bit-or 1 (cdx/integer (get % 0xa08) false)) 2))))))]
      (apply-depth page))))

(defn- tree-paths [tree]
  (letfn [(visit [object path]
            (cons [path object]
                  (mapcat (fn [index child] (visit child (conj path :children index)))
                          (range) (:children object))))]
    (visit tree [])))

(defn unchanged? [baseline {:keys [face points colour]}]
  (and (= (str/lower-case colour) (some-> (get-in baseline [:ring-fills face]) str/lower-case))
       (= points (ring-fills/points baseline face))))

(defn write-fills [tree document baseline color-id graphics]
  (let [fills (ring-fills/layers document)
        layers (m/artwork-layers document)]
    (if (and (empty? fills) (empty? graphics) (empty? layers)) tree
      (let [paths (tree-paths tree)
            ;; CDXML pages may omit their ID. Their paths still distinguish
            ;; them from the root, from other pages and from groups.
            pages (into {} (for [[path {:keys [tag id]}] paths :when (= tag 0x8004)]
                             [id (page-path tree path)]))
            group-paths (into {} (for [[path {:keys [tag id]}] paths :when (= tag 0x8002)] [id path]))
            parents (groups/parent-index (:groups document))
            owner (fn [face]
                    (or (group-paths (second (groups/common-parent parents (map #(vector :nodes %) face))))
                        (pages (first face))))
            old-ids (set (vals graphics))
            sources (into {} (for [[path {id :id :as curve}] paths :when (old-ids id)]
                                [id {:curve curve :parent (pop (pop path))}]))
            id (volatile! (source/maximum-id tree))
            kept (into #{} (keep (fn [{:keys [face] :as fill}]
                                  (let [id (get graphics face)]
                                    (when (and (sources id) (= (owner face) (get-in sources [id :parent]))
                                               (unchanged? baseline fill)) id)))) fills)
            replacements (reduce (fn [by-owner {:keys [face points colour]}]
                                   (let [old-id (get graphics face)]
                                     (if-let [parent (when-not (kept old-id) (owner face))]
                                       (update by-owner parent (fnil conj [])
                                               (fill-curve (or old-id (vswap! id inc)) points (color-id colour)
                                                           (get-in sources [old-id :curve])))
                                       by-owner))) {} fills)
            active (into kept (map :id) (mapcat val replacements))
            filled-pages (into #{} (keep #(pages (first (:face %)))) fills)]
        (letfn [(visit [object path]
                  (let [children (into (get replacements path [])
                                       (keep-indexed (fn [index child]
                                                       (let [id (:id child)]
                                                         (when-not (and (old-ids id) (not (kept id)))
                                                           (visit child (conj path :children index))))))
                                       (:children object))]
                    (cond-> (assoc object :children children)
                      (and (= 0x8001 (:tag object))
                           (or (filled-pages path)
                               (and (seq layers) (some (comp layers :id) (source/objects object)))))
                      (layer-page active layers)
                      (layers (:id object)) (artwork-layers/write-layer (layers (:id object))))))]
          (visit tree []))))))
