(ns molsketch-cljs.agent-preview
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]))

(defn- changed-keys [before after]
  (into #{} (remove #(= (get before %) (get after %)))
        (concat (keys before) (keys after))))

(defn- steps [document]
  (into {} (map (juxt :id identity)) (mapcat val (:schemes document))))

(defn- step-positions [document]
  (let [schemes (sort-by key (:schemes document))]
    (into {} (for [[scheme-index [_ steps]] (map-indexed vector schemes)
                   [step-index {:keys [id]}] (map-indexed vector steps)
                   :let [step (inc step-index) scheme (inc scheme-index)]]
               [id {:order [scheme step]
                    :label (str (when (next schemes) (str "Scheme " scheme " · ")) "Step " step)}]))))

(defn- caption-sides [step]
  (reduce (fn [sides [id role]] (update sides id (fnil conj #{}) role))
          {} (for [role m/reaction-condition-roles
                   {:keys [object]} (get step role)
                   :when object]
               [object role])))

(defn- caption-name [document id]
  (let [text (-> (get-in document [:objects id]) captions/runs captions/text
                 (str/replace #"\s+" " ") str/trim)]
    (if (seq text) (str "“" text "”") "a caption")))

(defn- caption-changes [before after old-step new-step]
  (let [old (caption-sides old-step)
        new (caption-sides new-step)]
    (mapcat (fn [id]
              (let [previous (get old id #{})
                    current (get new id #{})
                    removed (set/difference previous current)
                    added (set/difference current previous)]
                (if (and (= 1 (count removed)) (= 1 (count added)))
                  [(str "Moved " (caption-name after id) " from " (name (first removed))
                        " to " (name (first added)) " the arrow")]
                  (concat (for [role (filter removed m/reaction-condition-roles)]
                            (str "Unlinked " (caption-name before id) " from " (name role) " the arrow"))
                          (for [role (filter added m/reaction-condition-roles)]
                            (str "Linked " (caption-name after id) " " (name role) " the arrow"))))))
            (sort (into (set (keys old)) (keys new))))))

(defn- counted-changes [before after singular plural & [role]]
  (let [old (set before) new (set after)]
    (for [[verb change preposition] [["Unlinked" (set/difference old new) " from "]
                                     ["Linked" (set/difference new old) " "]]
          :let [count (count change)]
          :when (pos? count)]
      (str verb " " count " " (if (= count 1) singular plural)
           (when role (str preposition (name role) " the arrow"))))))

(defn- step-changes [before after a b]
  (concat (caption-changes before after a b)
          (mapcat (fn [role]
                    (counted-changes (keep :atoms (get a role)) (keep :atoms (get b role))
                                     "reagent" "reagents" role))
                  m/reaction-condition-roles)
          (counted-changes (:arrows a) (:arrows b) "arrow" "arrows")
          (counted-changes (:pluses a) (:pluses b) "plus sign" "plus signs")
          (counted-changes (:reactants a) (:reactants b) "reactant" "reactants")
          (counted-changes (:products a) (:products b) "product" "products")
          (counted-changes (mapcat #(get a %) m/reaction-map-roles)
                           (mapcat #(get b %) m/reaction-map-roles)
                           "mapped atom pair" "mapped atom pairs")
          (cond (nil? a) ["Created reaction step"] (nil? b) ["Removed reaction step"])))

(defn reaction-changes [before after]
  (let [old-steps (steps before)
        new-steps (steps after)
        previous (step-positions before)
        current (step-positions after)
        position #(or (current %) (previous %))]
    (vec (for [id (sort-by (juxt (comp :order position) identity) (changed-keys old-steps new-steps))
               :let [label (:label (position id))
                     changes (step-changes before after (old-steps id) (new-steps id))]
               change (or (seq changes) ["Updated reaction settings"])]
           (str label " · " change)))))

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
