(ns molsketch-cljs.chairs
  "Chair projections of saturated six-membered rings with separable substituents."
  (:require [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.stereobonds :as stereobonds]
            [molsketch-cljs.util :as v]))

(defn- substituents [document ring ring-bonds]
  (let [cut (update document :bonds #(apply dissoc % ring-bonds))
        bonds (sort-by key (:bonds cut))]
    (into {}
          (for [root ring]
            [root (into []
                        (keep (fn [[id bond]]
                                (when ((:nodes bond) root)
                                  (let [end (first (disj (:nodes bond) root))]
                                    {:bond id :atom end :atoms (m/component (update cut :bonds dissoc id) end)}))))
                        bonds)]))))

(defn site [document id]
  (when-let [bond (get-in document [:bonds id])]
    (let [ends (m/ends bond)
          faces (vals (ring-fills/edge-faces document ends))
          ring (:face (first faces))]
      (when (and (= 1 (count faces)) (= 6 (count ring)))
        (let [members (set ring)
              edges (set (aromatic/edges ring))
              bonds (into #{} (keep (fn [[id bond]] (when (edges (:nodes bond)) id))) (:bonds document))
              single? (fn [id]
                        (let [bond (get-in document [:bonds id])]
                          (and (= 1 (:order bond 1)) (not-any? bond [:topology :query-order])
                               (not (m/dative-bond? bond)))))
              branches (substituents document ring bonds)]
          (when (and (= 6 (count bonds)) (every? single? bonds)
                     (not-any? #(= :wavy (get-in document [:bonds % :display])) bonds)
                     (every? (fn [[_ neighbours]]
                               (and (<= (count neighbours) 2)
                                    (every? (fn [{:keys [bond atoms]}]
                                              (and (single? bond) (not-any? members atoms))) neighbours)))
                             branches))
            {:ring ring :bonds bonds :branches branches}))))))

(defn ring-bond [document ring]
  (let [edge (set (take 2 ring))]
    (some (fn [[id bond]] (when (and (= edge (:nodes bond)) (site document id)) id)) (:bonds document))))

(defn- project [height [x y z]]
  ;; Keep the axial direction vertical, with the near edges lower on the page.
  [(- (* 1.15 x) (* 0.09 y)) (* height (- (* -0.11 x) (* 0.4 y) (* 1.32 z)))])

(def ^:private chair
  (mapv (fn [i]
          (let [angle (* i (/ js/Math.PI 3))
                x (- (js/Math.cos angle))
                y (js/Math.sin angle)
                z (if (even? i) -1 1)
                radial (/ (js/Math.sqrt 8) 3)]
            {:position [x y (/ z (js/Math.sqrt 32))]
             :axial [0 0 z]
             :equatorial [(* x radial) (* y radial) (/ (- z) 3)]}))
        (range 6)))

(def ^:private flipped-chair
  (mapv #(update-vals % (fn [[x y z]] [x y (- z)])) chair))

(defn- median-edge [points]
  (let [lengths (vec (sort (map #(apply v/distance %) (aromatic/paired points))))]
    (/ (+ (lengths 2) (lengths 3)) 2)))

(defn- clockwise? [[a b c d]]
  (let [[ax ay az] (map - a d)
        [bx by bz] (map - b d)
        [cx cy cz] (map - c d)]
    ;; The screen uses downwards Y and depth towards the viewer.
    (neg? (+ (* ax (- (* by cz) (* bz cy)))
             (* ay (- (* bz cx) (* bx cz)))
             (* az (- (* bx cy) (* by cx)))))))

(defn- mean-position [points]
  (v/scale (reduce v/translate points) (/ 1 (count points))))

(defn- assignment [ring-bonds frames root neighbours sense axial-bonds]
  (let [{:keys [position axial equatorial]} (frames root)
        extra (mapv :bond neighbours)
        ring-rays (into {} (keep (fn [[id {:keys [nodes]}]]
                                  (when (nodes root)
                                    (let [other (first (disj nodes root))]
                                      [id (mapv - (:position (frames other)) position)]))))
                        ring-bonds)
        ligand-ids (cond-> extra (= 1 (count extra)) (conj 0))
        rays (fn [directions]
               (let [ligands (into ring-rays (map vector ligand-ids directions))
                     sorted (mapv ligands (concat (sort (remove zero? (keys ligands))) (when (ligands 0) [0])))]
                 (when (or (not (#{"cw" "ccw"} sense))
                           (and (= 4 (count sorted)) (= (= sense "cw") (clockwise? sorted))))
                   (mapv (fn [branch direction]
                           (assoc branch :ray (project 1 direction) :axial? (= direction axial)))
                         neighbours directions))))]
    (some (fn [directions]
            (let [branches (rays directions)]
              (when (and (some? branches)
                         (or (nil? axial-bonds)
                             (every? #(= (:axial? %) (contains? axial-bonds (:bond %))) branches)))
                branches)))
          [[equatorial axial] [axial equatorial]])))

(defn- place-branch [drawing before root position {:keys [atom atoms ray]}]
  (let [old (get-in before [:nodes root :pos])
        axis (v/displacement old (get-in before [:nodes atom :pos]))
        theta (- (v/angle ray) (v/angle axis))]
    (m/transform-selection drawing (m/molecular-items drawing atoms)
                           #(v/translate position (v/rotate-degrees (v/displacement old %) theta)) false)))

(defn- mark-stereo [drawing root neighbours sense]
  (let [allowed (into #{} (comp (map :bond)
                                (filter (fn [id]
                                          (let [bond (get-in drawing [:bonds id])]
                                            (and (m/plain-single-bond? bond) (nil? (:abbreviation-ports bond)))))))
                      neighbours)]
    (case sense
      ("cw" "ccw")
      (let [ids (vec (sort (keep (fn [[id bond]] (when ((:nodes bond) root) id)) (:bonds drawing))))
            order (cond-> ids
                    (= 3 (count ids)) (conj 0)
                    (= sense "ccw") (assoc 0 (ids 1) 1 (ids 0)))]
        (when-let [marked (stereobonds/mark-on-bonds drawing root order allowed)]
          (update-in marked [:nodes root] #(assoc (dissoc % :mol-parity :tetrahedral-order)
                                                 :clear-source-stereo? true))))
      :unknown
      (if (some #(= :wavy (get-in drawing [:bonds (:bond %) :display])) neighbours) drawing
        (when-let [bond (first (sort allowed))]
          (m/edit-bond drawing bond {:display :wavy :clear-source-stereo? true})))
      drawing)))

(defn- layout [document {:keys [ring bonds branches]} stereo height offset projection axial-bonds]
  (let [before (ring-fills/points document ring)
        projected-ring (mapv #(project height (:position %)) projection)
        ring (if (= (pos? (aromatic/signed-area-twice before))
                    (pos? (aromatic/signed-area-twice projected-ring))) ring (vec (reverse ring)))
        members (set ring)
        slots (vec (take 6 (drop offset (cycle ring))))
        frames (zipmap slots projection)
        centre (mean-position before)
        scale (/ (median-edge before) (median-edge projected-ring))
        positions (zipmap slots (map #(v/translate centre (v/scale % scale)) projected-ring))
        ring-bonds (select-keys (:bonds document) bonds)
        arranged (mapv (fn [root] [root (assignment ring-bonds frames root (branches root) (stereo root) axial-bonds)]) slots)]
    (when (every? (comp some? second) arranged)
      (let [moved (reduce (fn [result [root substituents]]
                            (let [position (positions root)
                                  delta (v/displacement (get-in document [:nodes root :pos]) position)
                                  shifted (m/transform-selection result #{[:nodes root]} #(v/translate % delta) false)]
                              (reduce #(place-branch %1 document root position %2) shifted substituents)))
                          document arranged)
            front (set (map set (take 3 (drop 3 (aromatic/paired slots)))))
            exocyclic (mapcat second arranged)
            prepared (reduce (fn [doc {:keys [bond]}]
                               (if (members (m/wedged-atom (get-in doc [:bonds bond])))
                                 (m/edit-bond doc bond {:display :solid :clear-source-stereo? true})
                                 doc)) moved exocyclic)
            outlined (reduce-kv (fn [doc id {:keys [nodes]}]
                                  (m/edit-bond doc id {:display (if (front nodes) :bold :solid) :clear-source-stereo? true}))
                                prepared ring-bonds)
            marked (reduce (fn [doc [root neighbours]]
                             (or (mark-stereo doc root neighbours (stereo root)) (reduced nil)))
                           outlined arranged)]
        (when marked
          {:document marked
           :offset offset
           :axial-bonds (into #{} (comp (filter :axial?) (map :bond)) exocyclic)
           :score [(reduce + 0 (map (comp count :atoms) (filter :axial? exocyclic)))
                   height
                   (reduce + (map #(v/distance-squared (get-in document [:nodes % :pos]) (positions %)) slots))]})))))

(defn- label-collisions [document]
  (let [boxes (into [] (keep (fn [id]
                              (let [{:keys [runs box]} (drawing/label-layout document id)]
                                (when (seq runs) (vec (mapcat identity box))))))
                    (keys (:nodes document)))
        text-overlaps (count (for [[index box] (map-indexed vector boxes)
                                   other (subvec boxes (inc index))
                                   :when (v/boxes-intersect? box other)]
                               box))
        bond-overlaps (reduce + (for [bond (vals (:bonds document))
                                      :let [[a b] (m/ends bond)
                                            style (drawing/style document bond)
                                            width (or (drawing/bond-clearance-width bond style) (:line-width style))
                                            axis (drawing/visible-bond-axis document a b width)]
                                      :when axis]
                                  (count (drawing/atom-labels-across document [[axis (/ width 2)]] (:nodes bond)))))]
    (+ text-overlaps bond-overlaps)))

(defn candidates [document site stereo place & [opposite-of]]
  (let [component (m/component document (first (:ring site)))
        offset (:offset opposite-of)
        projection (if opposite-of flipped-chair chair)
        offsets (if opposite-of (map #(mod (+ offset %) 6) [0 2 4]) (range 6))
        axial-bonds (when opposite-of
                      (into #{} (comp (map :bond) (remove (:axial-bonds opposite-of)))
                            (mapcat val (:branches site))))
        rank (fn [{:keys [document score] :as candidate}]
               (let [part (m/selected-document document (m/molecular-items document component))
                     clashes [(count (drawing/bond-crossings part)) (label-collisions part)]]
                 (assoc candidate :rank (into (cond-> clashes
                                               opposite-of (conj (if (= offset (:offset candidate)) 0 1)))
                                             score))))
        at-height (fn [height]
                    (keep (fn [offset]
                            (when-let [candidate (layout document site stereo height offset projection axial-bonds)]
                              (when-let [placed (place (:document candidate))]
                                (rank (assoc candidate :document placed)))))
                          offsets))
        regular (vec (at-height 1))
        ;; Stretch the projection before lengthening any of the substituents.
        taller (when-not (some #(= [0 0] (subvec (:rank %) 0 2)) regular)
                 (mapcat at-height [1.25 1.75]))]
    (sort-by :rank (into regular taller))))
