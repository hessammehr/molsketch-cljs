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

(defn extend-system [before after prior face ring-bonds]
  (let [faces (mapcat #(drawing/aromatic-faces before %) prior)
        faces (cons face faces)
        atoms (into #{} cat faces)
        bonds (into (set ring-bonds) (mapcat :bonds) prior)
        bond-ids (into {} (map (fn [id] [(get-in after [:bonds id :nodes]) id])) bonds)
        [system] (aromatic/systems faces atoms bonds bond-ids)]
    (if (= bonds (:bonds system))
      (let [new-colour (m/aromatic-colour after system)
            new-width (drawing/aromatic-ring-width after bonds)
            styles (into {} (mapcat (fn [source]
                                      (let [colour (m/aromatic-colour before source)
                                            width (drawing/aromatic-ring-width before (:bonds source))]
                                        (for [{:keys [bonds]} (drawing/aromatic-face-bonds before source)
                                              :let [style (merge (:circle-style source) (get (:face-styles source) bonds))
                                                    style (cond-> style
                                                            (and (nil? (:color style)) (not= colour new-colour)) (assoc :color colour)
                                                            (and (nil? (:line-width style)) (not= width new-width)) (assoc :line-width width))]
                                              :when (seq style)]
                                          [bonds style])))) prior)
            styled (cond-> system (seq styles) (assoc :face-styles styles)
                     (every? :hidden? prior) (assoc :hidden? true))]
        (replace-systems after prior [styled]))
      after)))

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
