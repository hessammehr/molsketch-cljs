(ns molsketch-cljs.ring-fills
  (:require [clojure.string :as str]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

(def palette
  [["Mist blue" "#E1ECF3"] ["Soft sage" "#E7EEE1"] ["Pale straw" "#F5EDD6"]
   ["Shell pink" "#F4E4E8"] ["Lilac grey" "#EAE5F2"] ["Warm clay" "#F5E7DE"]])

(defn colour? [value]
  (and (string? value) (boolean (re-matches #"(?i)#[0-9a-f]{6}" value))))

(defn hex-colour [value]
  (let [hex (str/upper-case (str "#" (str/replace (str/trim value) #"^#" "")))]
    (when (colour? hex) hex)))

(defn boundary [ids]
  (when (and (vector? ids) (>= (count ids) 3) (every? some? ids) (apply distinct? ids))
    (aromatic/simple-cycle (aromatic/edges ids))))

(defn bond-edges [document]
  (into #{} (map (comp set :nodes)) (vals (:bonds document))))

(defn cycle-edge? [adjacent a b]
  ;; Ignore the edge itself. An alternate path connects its ends only on a cycle.
  (loop [pending (vec (disj (adjacent a) b)) seen #{a}]
    (when-let [id (peek pending)]
      (cond
        (= id b) true
        (seen id) (recur (pop pending) seen)
        :else (recur (into (pop pending) (adjacent id)) (conj seen id))))))

(defn- cyclic-components [document]
  (let [edges (bond-edges document)
        adjacent (aromatic/adjacency edges)
        cyclic-edge? (fn [edge]
                       (let [[a b] (seq edge)]
                         (and (> (count (adjacent a)) 1) (> (count (adjacent b)) 1)
                              (cycle-edge? adjacent a b))))]
    (aromatic/joined-by-vertex (filter cyclic-edge? edges))))

(defn ring-system [document atom]
  (some (fn [edges]
          (when (some #(contains? % atom) edges) (into #{} cat edges)))
        (cyclic-components document)))

(defn faces [document]
  (let [position #(get-in document [:nodes % :pos])]
    (into [] (comp (mapcat #(aromatic/enclosed-faces (set %) position)) (keep boundary))
          (cyclic-components document))))

(defn points [document face]
  (mapv #(get-in document [:nodes % :pos]) face))

(defn face-shape [document face]
  (let [polygon (points document face)
        area (abs (aromatic/signed-area-twice polygon))
        sides (vec (aromatic/paired polygon))]
    (when (and (> area 1e-8) (apply distinct? polygon)
               (not-any? crossings/crossing-point
                         (for [i (range (count sides)) j (range (inc i) (count sides))]
                           [(sides i) (sides j)])))
      {:face face :points polygon :area area})))

(defonce ^:private face-shapes (js/WeakMap.))

(defn- with-bounds [{:keys [points] :as shape}]
  (assoc shape :edges (vec (aromatic/paired points)) :box (v/points-box points)))

(defn- hit-shapes [document]
  (or (.get face-shapes document)
      (let [shapes (keep #(some-> (face-shape document %) with-bounds) (faces document))
            shapes (vec (sort-by (juxt :area :face) shapes))]
        (.set face-shapes document shapes)
        shapes)))

(defn selected-face [document atoms]
  (when (<= 3 (count atoms))
    (let [[face other] (sequence (comp (map :face) (filter #(every? atoms %)) (take 2))
                                 (hit-shapes document))]
      (when-not other face))))

(defn face-centres [document]
  (map (comp v/box-center :box) (hit-shapes document)))

(def ^:private edge-tolerance 1e-8)

(defn- containing-shape [shapes [x y :as point]]
  (some (fn [{[left top right bottom] :box :keys [edges] :as shape}]
          (when (and (< left x right) (< top y bottom)
                     (v/inside-polygon? edges point)
                     (not-any? (fn [[a b]] (< (v/distance-line-section a b point) edge-tolerance)) edges))
            shape))
        shapes))

(defn shape-at [document point]
  (containing-shape (hit-shapes document) point))

(defn edge-faces
  "Bounded ring faces on either side of the directed edge from a to b."
  [document [a b]]
  (let [edge #{a b}]
    (into {}
          (keep (fn [{:keys [face points] :as shape}]
                  (when-let [[from] (some #(when (= edge (set %)) %) (aromatic/paired face))]
                    (let [clockwise? (pos? (aromatic/signed-area-twice points))
                          side (if (= (= a from) clockwise?) :right :left)]
                      [side shape]))))
          (hit-shapes document))))

(defn at [document point]
  (:face (shape-at document point)))

(defn swept-faces [document from to & [exposed?]]
  (if (= from to)
    (if-let [face (at document from)]
      (if (or (nil? exposed?) (exposed? face [0 1])) #{face} #{})
      #{})
    (let [axis (v/displacement from to)
          length-squared (v/len-squared axis)
          normal (crossings/normal from to)
          distance #(crossings/projection from normal %)
          fraction #(/ (crossings/projection from axis %) length-squared)
          candidates (filterv #(v/segment-intersects-box? from to (:box %)) (hit-shapes document))
          cuts (into (sorted-set 0 1)
                     (comp (mapcat (fn [{:keys [points]}]
                                     ;; Include vertices on the line, including the ends of collinear sides.
                                     (concat (crossings/slice points distance)
                                             (filter #(< (abs (distance %)) edge-tolerance) points))))
                           (map fraction) (filter #(< 0 % 1))) candidates)]
      ;; Between polygon crossings the same face owns the entire interval.
      (into #{}
            (keep (fn [[start end :as interval]]
                    (let [midpoint (curves/interpolate from to (* 0.5 (+ start end)))]
                      (when-let [face (:face (containing-shape candidates midpoint))]
                        (when (or (nil? exposed?) (exposed? face interval)) face)))))
            (partition 2 1 cuts)))))

(defn valid? [document]
  (if-some [fills (:ring-fills document)]
    (and (map? fills)
         (let [edges (bond-edges document)]
           (every? (fn [[face colour]]
                     (and (colour? colour) (some? face) (= face (boundary face)) (every? (:nodes document) face)
                          (every? edges (aromatic/edges face)))) fills)))
    true))

(defn- directed-boundary [{:keys [face points]}]
  (let [ordered (if (pos? (aromatic/signed-area-twice points)) face (rseq face))]
    (vec (aromatic/paired ordered))))

(defn- face-index [shapes]
  (let [outlines (into {} (map (juxt :face directed-boundary)) shapes)]
    {:outlines outlines
     :owners (into {} (for [[face edges] outlines edge edges] [edge face]))}))

(defn- partition-faces [{:keys [outlines owners]} outline]
  (when (every? owners outline)
    (let [boundary (set outline)]
      (loop [pending [(owners (first outline))] seen #{} outside #{}]
        (if-let [face (peek pending)]
          (if (seen face)
            (recur (pop pending) seen outside)
            (let [edges (outlines face)
                  across (fn [[a b :as edge]] (when-not (boundary edge) (owners [b a])))]
              (recur (into (pop pending) (keep across) edges)
                     (conj seen face)
                     (into outside (remove across) edges))))
          ;; Walking the interior must recover the entire original outline.
          (when (and (> (count seen) 1) (= boundary outside))
            seen))))))

(defn- outline-in [document face]
  (when (every? (:nodes document) face)
    (some-> (face-shape document face) directed-boundary)))

(defn- with-fills [document fills]
  (if (seq fills) (assoc document :ring-fills fills) (dissoc document :ring-fills)))

(defn reconcile [document before]
  (if (or (identical? (:bonds document) (:bonds before))
          (not (or (seq (:ring-fills document)) (seq (:ring-fills before)))))
    document
    (let [available (faces document)
          current (select-keys (:ring-fills document) available)
          old (:ring-fills before)
          lost (apply dissoc old available)]
      (if (empty? lost)
        (with-fills document current)
        (let [after-index (face-index (hit-shapes document))
              before-index (face-index (hit-shapes before))
              split (into {} (for [[face colour] lost
                                   :let [outline (outline-in document face)]
                                   :when outline
                                   part (partition-faces after-index outline)]
                               [part colour]))
              joined (into {} (for [face available
                                    :when (and (not (get (:outlines before-index) face))
                                               (not (contains? split face)))
                                    :let [outline (outline-in before face)
                                          parts (when outline (partition-faces before-index outline))
                                          colours (map old (sort parts))
                                          colour (first colours)]
                                    :when (and colour (every? some? colours) (apply = (map str/lower-case colours)))]
                                [face colour]))]
          (with-fills document (merge joined split current)))))))

(defn retain [document]
  (if (seq (:ring-fills document))
    (with-fills document (select-keys (:ring-fills document) (faces document)))
    document))

(defn fill-matches? [document face colour]
  (= (some-> (get-in document [:ring-fills face]) str/lower-case)
     (some-> colour str/lower-case)))

(defn set-fill [document face colour]
  (with-fills document (if colour (assoc (:ring-fills document) face colour) (dissoc (:ring-fills document) face))))

(defn remap [fills node-id]
  (into {} (keep (fn [[face colour]]
                   (when-let [mapped (boundary (mapv node-id face))] [mapped colour]))) fills))

(defn layers [document]
  (when (seq (:ring-fills document))
    (let [edges (bond-edges document)]
      (->> (:ring-fills document)
           (keep (fn [[face colour]]
                   (when (every? edges (aromatic/edges face))
                     (when-let [shape (face-shape document face)]
                       (assoc shape :colour colour)))))
           (sort-by (juxt (comp - :area) :face))))))

(defonce ^:private painted-shapes (js/WeakMap.))

(defn painted-shape-at [document point]
  (when (seq (:ring-fills document))
    (let [shapes (or (.get painted-shapes document)
                     (let [shapes (mapv with-bounds (reverse (layers document)))]
                       (.set painted-shapes document shapes)
                       shapes))]
      (containing-shape shapes point))))

(defn interior-shape-at [document point]
  (let [bounded (shape-at document point)
        painted (painted-shape-at document point)]
    ;; A smaller ring's outline remains visible inside a painted host.
    (if (and bounded (or (nil? painted) (< (:area bounded) (:area painted))))
      bounded
      painted)))
