(ns molsketch-cljs.hydrogens
  "Change hydrogen representation without moving the existing atoms."
  (:require [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.stereobonds :as stereobonds]
            [molsketch-cljs.util :as v]))

(defn- with-count [node count]
  (merge (atoms/update-node node {:hydrogen-count count})
         (select-keys node [:valence :mass-difference])))

(defn atom-ids [document selection]
  (if (seq selection) (m/selection-nodes document (m/expand-selection document selection))
    (set (keys (:nodes document)))))

(defn- clear-positions [origin length clearance points slots]
  (let [safe (* clearance clearance)]
    (reduce (fn [placed [angle freedom]]
              (let [options (for [scale [1 1.15 0.9]
                                  shift [0 -0.5 0.5 -1 1]
                                  :let [offset (* freedom shift)
                                        point (v/translate origin (v/rotate-degrees [(* scale length) 0] (+ angle offset)))
                                        gap (reduce min safe (map #(v/distance-squared point %) (into points placed)))]]
                              [[(- gap) (abs (- scale 1)) (abs offset)] point])]
                (conj placed (second (first (sort-by first options)))))) [] slots)))

(defn- positions [document id quantity]
  (let [origin (get-in document [:nodes id :pos])
        length (get-in document [:style :bond-length])
        clearance (* 0.86 (get-in document [:style :font-size]))
        angle #(mod (v/angle (v/displacement origin (get-in document [:nodes % :pos]))) 360)
        directions (sort (map angle (m/neighbours document id)))
        reach (+ (* 1.15 length) clearance)
        neighbours (into [] (comp (map :pos) (filter #(< (v/distance origin %) reach)))
                         (vals (dissoc (:nodes document) id)))
        point #(v/translate origin (v/rotate-degrees [length 0] %))
        slots (cond
                (empty? directions)
                (case quantity
                  1 [[0 25]]
                  2 [[-60 20] [60 20]]
                  (mapv #(vector (+ -30 (* % (/ 360 quantity))) (/ 90 quantity)) (range quantity)))

                (and (= 1 quantity) (= 1 (count directions)))
                (let [candidates (m/sprout-positions document id 1)
                      angle (v/angle (v/displacement origin (first candidates)))]
                  [[angle (if (next candidates) 25 0)]])

                :else
                (let [gaps (mapv (fn [a b] {:start a :span (- b a) :count 0})
                                 directions (concat (rest directions) [(+ 360 (first directions))]))
                      free-space (fn [point] (reduce min (* length length) (map #(v/distance-squared point %) neighbours)))
                      rank (fn [{:keys [start span count]}]
                             [(- (js/Math.round (* 1000 (/ span (+ count 2)))))
                              (- (free-space (point (+ start (/ span 2))))) start])
                      allocated (reduce (fn [gaps _]
                                          (let [[index] (first (sort-by (comp rank second) (map-indexed vector gaps)))]
                                            (update-in gaps [index :count] inc))) gaps (range quantity))]
                  (mapcat (fn [{:keys [start span count]}]
                            (let [step (/ span (inc count))]
                              (map #(vector (+ start (* % step)) (* 0.34 step)) (range 1 (inc count)))))
                          allocated)))]
    (clear-positions origin length clearance neighbours slots)))

(defn- grow-record [document parent child]
  (cond-> document
    (seq (:records document))
    (update :records (fn [records]
                       (mapv #(cond-> % (contains? (:nodes %) parent) (update :nodes conj child)) records)))))

(defn add-atoms [document counts]
  (reduce (fn [{:keys [document changes] :as state} [id count]]
            (let [node (get-in document [:nodes id])]
              (if (and (pos? count) (not= :H (:elem node)) (atoms/simple-label? node)
                       (not-any? node [:abbreviation :attachment-point :element-list]))
                (let [points (positions document id count)
                      style (select-keys (:style node) [:font :font-size :color])
                      [grown bonds] (reduce (fn [[doc bonds] point]
                                              (let [[doc h] (m/add-atom doc point (cond-> {:elem :H}
                                                                                   (seq style) (assoc :style style)))
                                                    bond (m/next-id doc)
                                                    pair-style (select-keys style [:color])]
                                                [(-> doc (m/connect id h (when (seq pair-style) {:style pair-style}))
                                                     (grow-record id h)) (conj bonds bond)]))
                                            [(update-in document [:nodes id] with-count 0) []] points)]
                  {:document grown :changes (assoc changes id {:added bonds})})
                state)))
          {:document document :changes {}} (sort-by key counts)))

(defn- protected-items [document]
  (into (into #{} (map #(vector :nodes %))
              (mapcat identity (mapcat #(mapcat % m/reaction-map-roles) (mapcat val (:schemes document)))))
        (mapcat (fn [[_ object]]
                  (concat (map :item (vals (:anchors object))) (:bracket-members object))))
        (:objects document)))

(defn removable [document ids]
  (let [protected (protected-items document)
        nodes (:nodes document)]
    (reduce-kv (fn [groups id bond]
                 (let [[a b] (m/ends bond)
                       [h parent] (if (= :H (:elem (nodes a))) [a b] [b a])
                       hydrogen (nodes h)
                       heavy (nodes parent)]
                   (if (and (= :H (:elem hydrogen)) (not= :H (:elem heavy))
                            (or (ids parent) (ids h))
                            (= 1 (:order bond 1)) (not (m/dative-bond? bond)) (not= :wavy (:display bond))
                            (= 1 (count (m/incident-bonds document h)))
                            (not (or (protected [:bonds id]) (protected [:nodes h])))
                            (atoms/simple-label? heavy) (atoms/simple-label? hydrogen)
                            (not-any? heavy [:abbreviation :attachment-point :element-list])
                            (not-any? hydrogen [:isotope :mass-difference :atom-map :abbreviation
                                                 :attachment-point :generic-nickname :chemical-symbols])
                            (every? #(zero? (or (hydrogen %) 0)) [:charge :radical]))
                     (update groups parent (fnil conj []) {:atom h :bond id})
                     groups)))
               {} (:bonds document))))

(defn collapse-atoms [document counts groups]
  (let [updated (reduce-kv (fn [doc parent hydrogens]
                            (update-in doc [:nodes parent] with-count (+ (get counts parent 0) (count hydrogens))))
                          document groups)
        removed (into #{} (map #(vector :nodes (:atom %))) (mapcat val groups))]
    {:document (if (seq removed) (m/delete-selection updated removed) document)
     :changes (update-vals groups #(hash-map :removed (mapv :bond %)))}))

(defn- revised-order [before id stereo {:keys [added removed]}]
  (when (#{"cw" "ccw"} stereo)
    (let [ids (into [] (comp (filter (fn [[_ bond]] ((:nodes bond) id))) (map key))
                    (sort-by key (:bonds before)))
          existing (m/tetrahedral-order before id)
          order (or existing (cond-> ids (= 3 (count ids)) (conj 0)))
          order (cond-> order (and (nil? existing) (= "ccw" stereo))
                  (assoc 0 (order 1) 1 (order 0)))]
      (when (= 4 (count order))
        (replace (merge (when-let [bond (first added)] {0 bond}) (zipmap removed (repeat 0))) order)))))

(defn restore-stereo [before document stereo changes repair?]
  (let [orders (into {} (keep (fn [[id change]]
                                (when-let [order (revised-order before id (get stereo id) change)]
                                  (when (or repair? (empty? (m/stereocentre-bonds document id))) [id order]))))
                     changes)
        changed (reduce-kv (fn [doc id order]
                             (let [doc (reduce (fn [doc [bond _]]
                                                 (m/edit-bond doc bond {:display :solid :clear-source-stereo? true}))
                                               doc (m/stereocentre-bonds doc id))]
                               (update-in doc [:nodes id] assoc :tetrahedral-order order :clear-source-stereo? true)))
                           document orders)
        changed (reduce #(update-in %1 [:nodes %2] dissoc :mol-parity) changed (keys changes))
        marked (stereobonds/materialize changed (keys orders))]
    (reduce #(update-in %1 [:nodes %2] dissoc :tetrahedral-order) marked (keys orders))))

(defn complete [document]
  (-> document m/synchronize-groups m/reconcile-schemes m/retain-warnings))
