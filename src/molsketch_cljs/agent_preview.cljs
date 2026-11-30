(ns molsketch-cljs.agent-preview
  (:require [clojure.set :as set]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]))

(defn- changed-keys [before after]
  (into #{} (remove #(= (get before %) (get after %)))
        (concat (keys before) (keys after))))

(defn- steps [document]
  (into {} (map (juxt :id identity)) (mapcat val (:schemes document))))

(defn- changed-items [before after]
  (let [old-steps (steps before)
        new-steps (steps after)
        changed-steps (changed-keys old-steps new-steps)
        objects (changed-keys (:objects before) (:objects after))
        step-values (for [id (into (set (keys old-steps)) (keys new-steps))
                          step (distinct [(old-steps id) (new-steps id)])
                          :when (and step (or (changed-steps id) (some objects (m/step-objects step))))]
                      step)
        groups (changed-keys (:groups before) (:groups after))
        fills (changed-keys (:ring-fills before) (:ring-fills after))
        old-aromatic (set (:aromatic before))
        new-aromatic (set (:aromatic after))
        aromatic (set/union (set/difference old-aromatic new-aromatic) (set/difference new-aromatic old-aromatic))]
    {:steps changed-steps
     :nodes (into (changed-keys (:nodes before) (:nodes after))
                  cat [(mapcat m/step-atoms step-values) (mapcat identity fills) (mapcat :atoms aromatic)])
     :bonds (changed-keys (:bonds before) (:bonds after))
     :objects (into objects (mapcat m/step-objects step-values))
     :groups groups}))

(defn- local-bounds [document items]
  (let [items (into #{} (mapcat (fn [[kind ids]] (map #(vector kind %) ids))) (dissoc items :steps))
        selection (into #{} (comp (mapcat (partial groups/leaves (:groups document)))
                                  (filter #(get-in document %))) items)
        atoms (m/selection-nodes document selection)
        context (into atoms (mapcat #(m/neighbours document %)) atoms)
        objects (keep (fn [[kind id]] (when (= kind :objects) id)) selection)]
    (when (seq selection) (drawing/bounds document context objects))))

(defn- union [a b]
  (if (and a b)
    (mapv #(%1 %2 %3) [min min max max] a b)
    (or a b)))

(defn frames [before after selection]
  (let [changed (changed-items before after)
        whole (or (union (when (seq (m/all-items before)) (drawing/bounds before))
                         (when (seq (m/all-items after)) (drawing/bounds after)))
                  (drawing/bounds after))
        focus (when (= (:style before) (:style after))
                (let [items (if (some seq (vals changed)) changed
                                (update-vals (group-by first selection) #(map second %)))]
                  (union (local-bounds before items) (local-bounds after items))))]
    {:whole whole :focus (or focus whole) :changed-steps (count (:steps changed))}))
