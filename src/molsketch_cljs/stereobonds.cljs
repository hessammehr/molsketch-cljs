(ns molsketch-cljs.stereobonds
  "Project an ordered tetrahedron onto an export bond without changing the canvas."
  (:require [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn- possible-marks [document id order]
  (let [position #(get-in document [:nodes % :pos])
        bonds (:bonds document)
        direction (fn [bond-id]
                    (if (zero? bond-id) [0 0]
                      (let [other (first (disj (:nodes (bonds bond-id)) id))
                            delta (v/displacement (position id) (position other))]
                        (when (> (v/len-squared delta) 1e-12) (v/normalize delta 1)))))
        points (mapv direction order)]
    (when (every? some? points)
      (sort-by (juxt (comp - :area) :bond)
               (for [[index bond-id] (map-indexed vector order)
                     :let [bond (bonds bond-id)]
                     :when (and bond (nil? (m/wedged-atom bond)))
                     :let [[a b c] (into (subvec points 0 index) (subvec points (inc index)))
                           ;; The other three directions lie in the page. Their
                           ;; signed area and ligand permutation determine the depth.
                           sign (* (if (odd? index) -1 1)
                                   (crossings/cross (v/displacement a b) (v/displacement a c)))]
                     :when (> (abs sign) 1e-6)]
                 {:bond bond-id :area (abs sign) :atom id
                  :display (let [face (if (pos? sign) :wedge :hash)]
                             (if (= id (first (m/ends bond))) face (m/opposite-wedge-end face)))})))))

(defn- assign-marks [choices]
  ;; Adjacent centres can compete for a bond. Reassign an earlier candidate
  ;; when needed rather than sacrificing one of the configurations.
  (letfn [(assign [assigned tried atom]
            (some (fn [{:keys [bond] :as mark}]
                    (when-not (tried bond)
                      (let [previous (get-in assigned [bond :atom])
                            result (if previous (assign assigned (conj tried bond) previous) assigned)]
                        (when result (assoc result bond mark))))) (choices atom)))]
    (reduce (fn [assigned atom]
              (or (assign assigned #{} atom)
                  (throw (ex-info "This stereocentre needs clearer bond directions for chemical export" {:atom atom}))))
            {} (sort-by #(vector (count (choices %)) %) (keys choices)))))

(defn materialize
  "Return a graph with explicit stereo bonds for the requested centres."
  ([document] (materialize document (keys (:nodes document))))
  ([document atoms]
   (let [choices (into {} (keep (fn [id]
                                 (when-let [order (m/tetrahedral-order document id)]
                                   [id (possible-marks document id order)]))) atoms)]
     (reduce-kv (fn [graph bond {:keys [display]}]
                  (update-in graph [:bonds bond] #(assoc (dissoc % :mol-stereo) :display display)))
                document (assign-marks choices)))))

(defn toolkit-order [order]
  ;; MOL writes bonds by ID, with the implicit neighbour last for RDKit.
  (let [basis (zipmap (concat (sort (remove #{0} order)) [0]) (range))
        rank (mapv basis order)
        inversions (count (for [a (range 4) b (range (inc a) 4) :when (> (rank a) (rank b))] a))]
    (if (odd? inversions) "ccw" "cw")))
