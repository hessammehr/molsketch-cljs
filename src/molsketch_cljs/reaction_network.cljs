(ns molsketch-cljs.reaction-network
  "Candidate positions for connected reaction cycles that share participants."
  (:require [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.util :as v]))

(defn- adjacency [vertices edges]
  (reduce (fn [links {:keys [from to]}]
            (-> links (update from conj to) (update to conj from)))
          (zipmap vertices (repeat (sorted-set))) edges))

(defn- walk [links start]
  (loop [pending [start] seen #{} order []]
    (if-let [id (peek pending)]
      (if (seen id)
        (recur (pop pending) seen order)
        (recur (into (pop pending) (reverse (links id))) (conj seen id) (conj order id)))
      order)))

(defn- branches-at [links root]
  (let [separate (update-vals (dissoc links root) #(disj % root))]
    (loop [remaining (into (sorted-set) (keys separate)) branches []]
      (if-let [id (first remaining)]
        (let [branch (set (walk separate id))]
          (recur (reduce disj remaining branch) (conj branches branch)))
        branches))))

(defn- rings [links anchor]
  ;; Long perimeters can enclose a shared path. Bound the search for dense schemes.
  (let [starts (if anchor [anchor] (sort (keys links)))]
    (loop [pending (mapv vector (reverse starts)) found [] budget 1200]
      (if (or (zero? budget) (empty? pending))
        (take 12 (sort-by (juxt (comp - count) identity) found))
        (let [path (peek pending)
              [start next] path
              end (peek path)
              neighbours (links end)
              close? (and (> (count path) 2) (neighbours start) (neg? (compare next end)))
              remaining (remove #(or (some #{%} path) (and (nil? anchor) (neg? (compare % start)))) neighbours)]
          (recur (into (pop pending) (map #(conj path %) (reverse remaining)))
                 (cond-> found close? (conj path)) (dec budget)))))))

(defn- perimeter [links boundary]
  (let [n (count boundary)
        outside (into {} (map-indexed (fn [i id]
                                       (let [angle (/ (* 2 js/Math.PI i) n)]
                                         [id [(- (js/Math.cos angle)) (js/Math.sin angle)]]))) boundary)
        inside (remove outside (keys links))]
    ;; Place interior participants at the average of their neighbours. The
    ;; fixed perimeter separates the outside and inside reaction paths.
    (if (seq inside)
      (loop [pose (into outside (map #(vector % [0 0])) inside) passes 64]
        (if (zero? passes) pose
          (recur (reduce (fn [next id]
                           (let [neighbours (links id)]
                             (assoc next id (v/scale (reduce v/translate (map pose neighbours)) (/ 1 (count neighbours))))))
                         pose inside)
                 (dec passes))))
      outside)))

(defn- clear-centres? [links pose]
  (let [points (vec (vals pose))
        segments (for [[from neighbours] links to neighbours :when (neg? (compare from to))]
                   {:id [from to] :axis [(pose from) (pose to)] :nodes #{from to} :depth [from to]})]
    (and (not-any? true? (for [i (range (count points)) j (range (inc i) (count points))]
                           (< (v/distance-squared (points i) (points j)) 1e-6)))
         (empty? (crossings/intersections segments)))))

(defn- perimeter-poses [links anchor]
  (let [seeds (if anchor [anchor] (take 4 (sort (keys links))))]
    (->> (concat (rings links anchor) (map #(walk links %) seeds))
         distinct (map #(perimeter links %)) (filter #(clear-centres? links %)))))

(defn- lobes [links]
  (when-let [[root branches] (->> (sort (keys links))
                                 (keep (fn [id] (let [branches (branches-at links id)]
                                                  (when (< 1 (count branches)) [id branches]))))
                                 (sort-by (fn [[_ branches]] (reduce max (map count branches))))
                                 first)]
    (let [n (count branches)
          poses (map (fn [branch]
                       (let [members (conj branch root)
                             local (update-vals (select-keys links members) #(into (sorted-set) (filter members) %))]
                         (first (perimeter-poses local root)))) branches)]
      (when (every? some? poses)
        (into {root [0 0]}
              (mapcat (fn [i pose]
                        (let [angle (/ (* 360 i) n)
                              extent (reduce max 0 (for [[id [x y]] pose :when (not= id root)] (/ (abs y) (+ 1 x))))
                              scale (if (or (= n 2) (zero? extent)) 1
                                      (min 1 (/ (js/Math.tan (/ (* 0.8 js/Math.PI) n)) extent)))]
                          (for [[id [x y]] pose :when (not= id root)]
                            [id (v/rotate-degrees [(+ 1 x) (* scale y)] angle)])))
                      (range n) poses))))))

(defn positions [centres edges]
  (let [links (adjacency (keys centres) edges)
        centre (v/scale (reduce v/translate (vals centres)) (/ 1 (count centres)))
        authored (update-vals centres #(v/displacement centre %))]
    (->> (concat [(lobes links)] (perimeter-poses links nil) [authored])
         (filter #(and % (clear-centres? links %))) distinct (take 6))))
