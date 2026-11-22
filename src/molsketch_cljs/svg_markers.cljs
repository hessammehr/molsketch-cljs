(ns molsketch-cljs.svg-markers
  "Marker positions and tangents on normalised SVG path segments."
  (:require [molsketch-cljs.util :as v]))

(def properties [:marker-start :marker-mid :marker-end])

(defn- tangent [points]
  (let [origin (first points)]
    (some #(when-not (= origin %) (v/displacement origin %)) (next points))))

(defn- edges [subpath]
  (let [[_ start] (first subpath)]
    (reduce (fn [edges [command data :as segment]]
              (let [from (or (:to (peek edges)) start)
                    points (case command
                             :cubic (into [from] data)
                             :line [from data]
                             :close [from start])]
                (conj edges {:to (peek points)
                             :outgoing (tangent points)
                             :incoming (some-> (tangent (rseq points)) v/invert)
                             :internal? (:arc-interior? (meta segment))})))
            [] (rest subpath))))

(defn- angle [incoming outgoing]
  (let [radians (fn [[x y]] (js/Math.atan2 y x))]
    (cond
      (and incoming outgoing)
      (let [a (radians incoming) b (radians outgoing)]
        (+ (/ (+ a b) 2) (if (> (abs (- a b)) js/Math.PI) js/Math.PI 0)))
      incoming (radians incoming)
      outgoing (radians outgoing)
      :else 0)))

(defn- subpath-vertices [subpath]
  (let [edges (edges subpath)
        closed? (= :close (first (peek subpath)))
        outgoing (mapv :outgoing edges)
        incoming (mapv :incoming edges)
        before (reductions #(or %2 %1) (when closed? (some identity (rseq incoming))) incoming)
        after (reverse (reductions #(or %2 %1) (when closed? (some identity outgoing)) (rseq outgoing)))
        entries (map (fn [point in out internal?]
                       (when-not internal? {:point point :angle (angle in out)}))
                     (cons (second (first subpath)) (map :to edges))
                     before after (cons false (map :internal? edges)))]
    (if (seq edges) (keep identity entries)
        ;; Consecutive moveto commands still contribute a marker vertex.
        [{:point (second (first subpath)) :angle 0}])))

(defn vertices [segments]
  (let [subpaths (reduce (fn [paths [command :as segment]]
                           (let [current (peek paths)]
                             (cond
                               (= :move command) (conj paths [segment])
                               (= :close (first (peek current))) (conj paths [(first current) segment])
                               :else (update paths (dec (count paths)) conj segment))))
                         [] segments)
        points (vec (mapcat subpath-vertices subpaths))
        size (count points)]
    (if (= 1 size)
      [(assoc (first points) :property :marker-start) (assoc (first points) :property :marker-end)]
      (mapv (fn [index vertex]
              (assoc vertex :property (cond (zero? index) :marker-start
                                            (= index (dec size)) :marker-end
                                            :else :marker-mid)))
            (range size) points))))
