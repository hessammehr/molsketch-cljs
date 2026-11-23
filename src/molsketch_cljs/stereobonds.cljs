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
                                   (crossings/cross (v/displacement a b) (v/displacement a c)))
                           face (if (pos? sign) :wedge :hash)]
                     :when (> (abs sign) 1e-6)]
                 {:bond bond-id :area (abs sign) :face face
                  :display (if (= id (first (m/ends bond))) face (m/opposite-wedge-end face))})))))

(defn- chemdraw-mark-rank [document {:keys [bond area]}]
  (let [{:keys [display] :as entity} (get-in document [:bonds bond])
        [from to] (m/ends entity)]
    [(if (= :bold display) 1 0) (if (m/ring-path document from to) 1 0) (- area) bond]))

(defn mark-on-bonds [document atom order allowed]
  (when-let [{:keys [bond display]} (first (filter (comp allowed :bond) (possible-marks document atom order)))]
    (m/edit-bond document bond {:display display :clear-source-stereo? true})))

(defn- assign-marks [choices]
  ;; Adjacent centres can compete for a bond. Reassign an earlier candidate
  ;; when needed rather than sacrificing one of the configurations.
  (letfn [(assign [assigned tried site]
            (some (fn [{:keys [bond] :as mark}]
                    (when-not (tried bond)
                      (let [previous (get-in assigned [bond :site])
                            result (if previous (assign assigned (conj tried bond) previous) assigned)]
                        (when result (assoc result bond (assoc mark :site site)))))) (choices site)))]
    (reduce (fn [assigned site]
              (or (assign assigned #{} site)
                  (throw (ex-info "This stereocentre needs clearer bond directions for chemical export" {:atom (first site)}))))
            {} (sort-by #(vector (count (choices %)) %) (keys choices)))))

(defn- project [document atoms chemdraw?]
  (let [choices (into {} (mapcat (fn [id]
                                  (when-let [order (m/tetrahedral-order document id)]
                                    (let [marks (possible-marks document id order)
                                          marks (if chemdraw? (sort-by #(chemdraw-mark-rank document %) marks) marks)]
                                      ;; With four explicit ligands, give ChemDraw both depth directions.
                                      (if (and chemdraw? (not-any? zero? order))
                                        (for [face [:wedge :hash]] [[id face] (filter #(= face (:face %)) marks)])
                                        [[[id] marks]]))))) atoms)]
    (reduce-kv (fn [graph bond {:keys [display]}]
                 (update-in graph [:bonds bond] #(assoc (dissoc % :mol-stereo) :display display)))
               document (assign-marks choices))))

(defn materialize
  "Return a graph with explicit stereo bonds for the requested centres."
  ([document] (materialize document (keys (:nodes document))))
  ([document atoms] (project document atoms false)))

(defn materialize-for-chemdraw [document atoms]
  (project document atoms true))

(defn toolkit-order [order]
  ;; MOL writes bonds by ID, with the implicit neighbour last for RDKit.
  (let [basis (zipmap (concat (sort (remove #{0} order)) [0]) (range))
        rank (mapv basis order)
        inversions (count (for [a (range 4) b (range (inc a) 4) :when (> (rank a) (rank b))] a))]
    (if (odd? inversions) "ccw" "cw")))
