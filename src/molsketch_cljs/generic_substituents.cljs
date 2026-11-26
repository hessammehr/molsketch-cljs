(ns molsketch-cljs.generic-substituents
  "Terminal Reaxys substituent queries over RDKit's perceived bond and ring graph."
  (:require [clojure.set :as set]))

(def labels #{"ALK" "AEL" "AYL" "AOX" "ARY" "HAR" "CAL"})

(defn target [{:keys [defaults molecules]}]
  (let [{:keys [atoms bonds extensions]} (first molecules)
        {:keys [aromaticAtoms aromaticBonds atomRings]}
        (first (filter #(= "rdkitRepresentation" (:name %)) extensions))
        aromatic-bonds (set aromaticBonds)
        edges (mapv (fn [id bond]
                      (assoc bond :order (if (aromatic-bonds id) :aromatic (get bond :bo (get-in defaults [:bond :bo] 1)))))
                    (range) bonds)
        link-ids (into {} (map-indexed (fn [id edge] [(set (:atoms edge)) id])) edges)
        rings (mapv (fn [ring]
                      {:atoms (set ring)
                       :bonds (into #{} (map #(link-ids (set %))) (partition 2 1 (conj ring (first ring))))})
                    atomRings)
        neighbours (reduce-kv (fn [adj id {[a b] :atoms}]
                                (-> adj (update a (fnil conj []) [b id]) (update b (fnil conj []) [a id])))
                              {} edges)]
    {:elements (mapv #(get % :z (get-in defaults [:atom :z] 6)) atoms)
     :aromatic-atoms (set aromaticAtoms) :edges edges :neighbours neighbours :rings rings
     :ring-bonds (into #{} (mapcat :bonds) rings)}))

(defn- branch [{:keys [neighbours]} root blocked]
  (loop [pending [root] atoms #{} bonds #{}]
    (if-let [atom (peek pending)]
      (if (atoms atom)
        (recur (pop pending) atoms bonds)
        (let [links (remove (comp blocked first) (neighbours atom))]
          (recur (into (pop pending) (map first) links) (conj atoms atom) (into bonds (map second) links))))
      {:atoms atoms :bonds bonds})))

(defn- hydrocarbon-chain [{:keys [elements aromatic-atoms edges ring-bonds] :as target} root blocked order]
  (when (= 6 (elements root))
    (let [{:keys [atoms bonds] :as part} (branch target root blocked)
          bond-order #(:order (edges %))]
      (when (and (every? #(#{1 6} (elements %)) atoms)
                 (not-any? aromatic-atoms atoms)
                 (every? #(and (not (ring-bonds %)) (#{1 order} (bond-order %))) bonds)
                 (or (= order 1) (some #(= order (bond-order %)) bonds)))
        part))))

(defn- alkoxy [{:keys [elements neighbours edges] :as target} root blocked]
  (when (and (= 8 (elements root)) (= 2 (count (neighbours root))))
    (let [[[carbon bond] & other] (remove (comp blocked first) (neighbours root))]
      (when (and bond (empty? other) (= 1 (:order (edges bond))))
        (when-let [chain (hydrocarbon-chain target carbon (conj blocked root) 1)]
          (-> chain (update :atoms conj root) (update :bonds conj bond)))))))

(defn- fused-rings [rings root]
  (when-let [first-ring (first (filter #((:atoms %) root) rings))]
    (loop [part first-ring remaining (remove #{first-ring} rings)]
      (let [{fused true separate false}
            (group-by #(<= 2 (count (set/intersection (:atoms part) (:atoms %)))) remaining)]
        (if (seq fused) (recur (reduce #(merge-with set/union %1 %2) part fused) separate)
          part)))))

(defn- ring-match [{:keys [elements aromatic-atoms edges rings]} root blocked label]
  (when-let [{:keys [atoms bonds] :as part} (fused-rings rings root)]
    (let [carbon? #(= 6 (elements %))
          aromatic? (and (every? aromatic-atoms atoms) (every? #(= :aromatic (:order (edges %))) bonds))]
      (when (and (not-any? blocked atoms)
                 (case label
                   "ARY" (and aromatic? (every? carbon? atoms))
                   "HAR" (and aromatic? (some (complement carbon?) atoms))
                   "CAL" (and (every? carbon? atoms) (not-any? aromatic-atoms atoms)
                              (every? #(= 1 (:order (edges %))) bonds))))
        part))))

(defn match [target root matched-atoms label]
  (let [blocked (disj matched-atoms root)]
    (case label
      "ALK" (hydrocarbon-chain target root blocked 1)
      "AEL" (hydrocarbon-chain target root blocked 2)
      "AYL" (hydrocarbon-chain target root blocked 3)
      "AOX" (alkoxy target root blocked)
      ("ARY" "HAR" "CAL") (ring-match target root blocked label))))
