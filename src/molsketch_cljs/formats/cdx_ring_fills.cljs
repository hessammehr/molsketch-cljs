(ns molsketch-cljs.formats.cdx-ring-fills
  "Translate ring fills into closed, filled ChemDraw curves."
  (:require [clojure.string :as str]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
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
        (update :properties merge {0xa (cdx/bytes -32768 2) 0x204 (into [] (mapcat cdx/point) bounds)
                                   0x301 colour 0x302 colour 0xa08 [129 0] 0xa23 (curve-points points)
                                   0xa37 [2 0] 0xa38 [1]})
        (dissoc :xml-index))))

(defn atom-pages [tree]
  (letfn [(visit [object page ids]
            (let [page (if (= 0x8001 (:tag object)) (:id object) page)
                  ids (cond-> ids (= 0x8004 (:tag object)) (assoc (:id object) page))]
              (reduce (fn [ids child] (visit child page ids)) ids (:children object))))]
    (visit tree nil {})))

(defn unchanged? [baseline {:keys [face points colour]}]
  (and (= (str/lower-case colour) (some-> (get-in baseline [:ring-fills face]) str/lower-case))
       (= points (ring-fills/points baseline face))))

(defn write-fills [tree document baseline color-id graphics]
  (let [fills (ring-fills/layers document)]
    (if (and (empty? fills) (empty? graphics)) tree
      (let [pages (atom-pages tree)
            old-ids (set (vals graphics))
            sources (into {} (keep #(when (old-ids (:id %)) [(:id %) %])) (source/objects tree))
            id (volatile! (source/maximum-id tree))
            kept (into #{} (keep (fn [{:keys [face] :as fill}]
                                  (let [id (get graphics face)]
                                    (when (and (sources id) (unchanged? baseline fill)) id)))) fills)
            replacements (reduce (fn [by-page {:keys [face points colour]}]
                                   (let [old-id (get graphics face)]
                                     (if-let [page (when-not (kept old-id) (pages (first face)))]
                                       (update by-page page (fnil conj [])
                                               (fill-curve (or old-id (vswap! id inc)) points (color-id colour) (sources old-id)))
                                       by-page))) {} fills)]
        (letfn [(visit [object]
                  (let [children (into (get replacements (:id object) [])
                                       (comp (remove #(and (old-ids (:id %)) (not (kept (:id %))))) (map visit))
                                       (:children object))]
                    (assoc object :children children)))]
          (visit tree))))))
