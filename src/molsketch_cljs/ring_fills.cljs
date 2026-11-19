(ns molsketch-cljs.ring-fills
  (:require [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.util :as v]))

(def palette
  [["Mist blue" "#E1ECF3"] ["Soft sage" "#E7EEE1"] ["Pale straw" "#F5EDD6"]
   ["Shell pink" "#F4E4E8"] ["Lilac grey" "#EAE5F2"] ["Warm clay" "#F5E7DE"]])

(defn colour? [value]
  (and (string? value) (boolean (re-matches #"(?i)#[0-9a-f]{6}" value))))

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

(defn faces [document]
  (let [edges (bond-edges document)
        adjacent (aromatic/adjacency edges)
        cyclic-edges (filter (fn [edge]
                               (let [[a b] (seq edge)]
                                 (and (> (count (adjacent a)) 1) (> (count (adjacent b)) 1)
                                      (cycle-edge? adjacent a b)))) edges)
        position #(get-in document [:nodes % :pos])]
    (into [] (comp (mapcat #(aromatic/enclosed-faces (set %) position)) (keep boundary))
          (aromatic/joined-by-vertex cyclic-edges))))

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

(defn shape-at [document point]
  (let [shapes (or (.get face-shapes document)
                   (let [shapes (->> (faces document)
                                     (keep #(face-shape document %))
                                     (sort-by (juxt :area :face)) vec)]
                     (.set face-shapes document shapes)
                     shapes))]
    (some #(when (v/inside-polygon? (aromatic/paired (:points %)) point) %) shapes)))

(defn at [document point]
  (:face (shape-at document point)))

(defn valid? [document]
  (if-some [fills (:ring-fills document)]
    (and (map? fills)
         (let [edges (bond-edges document)]
           (every? (fn [[face colour]]
                     (and (colour? colour) (some? face) (= face (boundary face)) (every? (:nodes document) face)
                          (every? edges (aromatic/edges face)))) fills)))
    true))

(defn retain [document]
  (if (seq (:ring-fills document))
    (if-let [fills (not-empty (select-keys (:ring-fills document) (faces document)))]
      (assoc document :ring-fills fills)
      (dissoc document :ring-fills))
    document))

(defn set-fill [document face colour]
  (let [fills (if colour (assoc (:ring-fills document) face colour) (dissoc (:ring-fills document) face))]
    (if (seq fills) (assoc document :ring-fills fills) (dissoc document :ring-fills))))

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
