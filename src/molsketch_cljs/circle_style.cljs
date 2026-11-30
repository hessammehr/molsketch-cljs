(ns molsketch-cljs.circle-style
  (:require [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.util :as v]))

(defn replace-systems [document prior systems]
  (let [replaced (into #{} (mapcat :bonds) prior)
        entries (keep (fn [entry]
                        (when-let [remaining (not-empty (filterv #(not-any? replaced (:bonds %)) (:systems entry)))]
                          (assoc entry :systems remaining))) (m/aromatic-entries document))
        atoms (vec (sort (m/component document (-> systems first :boundary first))))]
    (assoc document :aromatic (conj (vec entries)
                               {:atoms atoms :signature (m/aromatic-signature document atoms) :systems systems}))))

(defn- mapped-source [{:keys [document system node-id]}]
  {:faces (mapv (fn [{:keys [face bonds]}]
                  {:face (mapv node-id face)
                   :style (merge (:circle-style system) (get (:face-styles system) bonds))})
                (drawing/aromatic-face-bonds document system))
   :edges (map (fn [id] (into #{} (map node-id) (get-in document [:bonds id :nodes]))) (:bonds system))
   :color (m/aromatic-colour document system)
   :line-width (drawing/aromatic-ring-width document (:bonds system))
   :hidden? (:hidden? system)})

(defn- face-edges [face] (set (aromatic/edges face)))

(defn fuse-systems
  "Retain the ink of previously verified aromatic faces when adding verified faces."
  [document added-faces sources]
  (let [mapped (mapv mapped-source sources)
        cycles (into {} (map (juxt face-edges identity))
                     (concat added-faces (map :face (mapcat :faces mapped))))
        faces (vals cycles)
        edges (into (into #{} (mapcat aromatic/edges) added-faces) (mapcat :edges) mapped)
        bond-ids (into {} (keep (fn [[id {:keys [nodes]}]] (when (edges nodes) [nodes id]))) (:bonds document))
        bonds (set (vals bond-ids))
        atoms (into #{} cat faces)
        [system] (when (= edges (set (keys bond-ids))) (aromatic/systems faces atoms bonds bond-ids))]
    (if (and system (= bonds (:bonds system)))
      (let [new-colour (m/aromatic-colour document system)
            new-width (drawing/aromatic-ring-width document bonds)
            styles (into {} (for [{:keys [faces color line-width]} mapped
                                  {:keys [face style]} faces
                                  :let [style (cond-> style
                                                (and (nil? (:color style)) (not= color new-colour)) (assoc :color color)
                                                (and (nil? (:line-width style)) (not= line-width new-width)) (assoc :line-width line-width))]
                                  :when (seq style)]
                              [(face-edges face) style]))
            face-styles (into {} (keep (fn [{:keys [face bonds]}]
                                        (when-let [style (styles (face-edges face))] [bonds style])))
                              (drawing/aromatic-face-bonds document system))
            styled (cond-> system
                     (and (:fused? system) (seq face-styles)) (assoc :face-styles face-styles)
                     (and (not (:fused? system)) (get face-styles bonds)) (assoc :circle-style (get face-styles bonds))
                     (every? :hidden? mapped) (assoc :hidden? true))]
        (replace-systems document [system] [styled]))
      document)))

(defn site [document face]
  (let [atoms (set face)]
    (some (fn [system]
            (when (every? (into (:seams system) (:boundary system)) atoms)
              (some (fn [{:keys [face bonds] :as circle}]
                      (when (= atoms (set face))
                        (assoc circle :system system
                               :overrides (if (:fused? system) (get-in system [:face-styles bonds])
                                              (:circle-style system)))))
                    (drawing/aromatic-circles document system))))
          (mapcat :systems (m/current-aromatic document)))))

(defn- patch-style [style edits]
  (reduce-kv (fn [style key value]
               (if (some? value) (assoc style key value) (dissoc style key))) style edits))

(defn- patch-system [system face-bonds edits]
  (if (:fused? system)
    (let [styles (update (:face-styles system {}) face-bonds #(patch-style % edits))
          styles (into {} (filter (comp seq val)) styles)]
      (cond-> (dissoc system :face-styles) (seq styles) (assoc :face-styles styles)))
    (let [style (patch-style (:circle-style system) edits)]
      (cond-> (dissoc system :circle-style) (seq style) (assoc :circle-style style)))))

(defn change-circle [document face {:keys [radius color] :as properties}]
  (let [{:keys [system bonds edge-length]} (site document face)]
    (when-not system
      (throw (ex-info "Choose a ring with a visible delocalisation circle" {})))
    (when (and (some? color) (not (ring-fills/colour? color)))
      (throw (ex-info "Use a six-digit hex colour" {})))
    (when-not (every? #(or (nil? %) (and (number? %) (js/Number.isFinite %) (pos? %)))
                      [radius (:line-width properties)])
      (throw (ex-info "Use positive dimensions in points" {})))
    (let [edits (cond-> (select-keys properties [:line-width :color])
                  (contains? properties :radius) (assoc :radius-ratio (when radius (/ radius edge-length))))
          revised (update document :aromatic
                          (fn [_]
                            (mapv (fn [entry]
                                    (update entry :systems #(mapv (fn [candidate]
                                                                   (if (= (:bonds candidate) (:bonds system))
                                                                     (patch-system candidate bonds edits) candidate)) %)))
                                  (m/aromatic-entries document))))
          {:keys [face shape ring-width]} (site revised face)
          {:keys [cx cy r stroke-width]} (second shape)
          clearance (when face
                      (apply min (map (fn [[a b]] (v/distance-line-section a b [cx cy]))
                                      (aromatic/paired (ring-fills/points revised face)))))]
      (when (or (nil? shape)
                (and radius (> (abs (- radius r)) 0.001))
                (> (+ r (/ (+ stroke-width ring-width) 2)) clearance))
        (throw (ex-info "Leave room between the circle, ring bonds and labels" {})))
      revised)))
