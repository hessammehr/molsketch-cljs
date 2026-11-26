(ns molsketch-cljs.reactions
  (:require [clojure.set :as set]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn molecule [document id] (vec (sort (m/component document id))))

(defn step-molecules [step]
  (concat (mapcat step m/reaction-molecule-roles)
          (keep :atoms (mapcat step m/reaction-condition-roles))))

(defn assigned-participant [steps atom]
  (let [[atoms other] (->> steps (mapcat step-molecules) (filter #(some #{atom} %))
                           (map set) distinct)]
    (when-not other atoms)))

(defn linked-participant [document atom]
  (assigned-participant (mapcat val (:schemes document)) atom))

(defn participant-for-pick [document picked & [steps]]
  (when-let [atom (first picked)]
    (let [assigned (or (assigned-participant steps atom) (linked-participant document atom))]
      (if (set/subset? picked assigned) assigned picked))))

(def roles
  (concat m/reaction-molecule-roles m/reaction-object-roles
          m/reaction-condition-roles m/reaction-map-roles))

(defn plus-sign? [{:keys [kind text overall-charge?]}]
  (or (= :plus kind) (and (= :text kind) (not overall-charge?) (= "+" text))))

(defn plus-links [document id]
  (filter #(some #{id} (:pluses %)) (mapcat val (:schemes document))))

(defn condition-caption? [document id]
  (some (fn [step]
          (some #(= id (:object %)) (mapcat step m/reaction-condition-roles)))
        (mapcat val (:schemes document))))

(defn unlink-plus [document id]
  (m/map-scheme-steps document
    (fn [step]
      (cond-> step
        (some #{id} (:pluses step)) (update :pluses #(filterv (complement #{id}) %))))))

(defn replace-caption [document id caption]
  (let [previous (get-in document [:objects id])]
    (cond-> (assoc-in document [:objects id] caption)
      (and (plus-sign? previous) (not (plus-sign? caption))) (unlink-plus id))))

(defn normalize-step [step] (merge (zipmap roles (repeat [])) step))

(defn assign-step-roles [step roles]
  (let [assigned (set (mapcat #(get step %) m/reaction-condition-roles))]
    (reduce (fn [updated side]
              (assoc updated side (into (get step side []) (remove assigned) (get roles side))))
            (merge step roles) m/reaction-condition-roles)))

(defn- linked-steps [document arrow]
  (for [[scheme steps] (sort-by key (:schemes document))
        [index step] (map-indexed vector steps)
        :when (some #{arrow} (:arrows step))]
    {:scheme scheme :steps steps :active index}))

(defn linked-step [document arrow] (first (linked-steps document arrow)))

(defn unlinkable-step [document arrow]
  (let [[linked other] (linked-steps document arrow)]
    (when-not other linked)))

(defn step-arrow? [document id]
  (let [{:keys [kind arrow-type]} (get-in document [:objects id])]
    (and (= :arrow kind)
         (or (not= :none arrow-type) (linked-step document id)))))

(defn step-items [step]
  (into (set (map #(vector :nodes %) (m/step-atoms step)))
        (map #(vector :objects %)) (m/step-objects step)))

(defn step-item-claims
  "List each use of artwork in a reaction role. Atom maps do not claim positions."
  [step]
  (let [atoms (concat (mapcat identity (mapcat step m/reaction-molecule-roles))
                      (mapcat :atoms (mapcat step m/reaction-condition-roles)))]
    (concat (map #(vector :nodes %) atoms)
            (map #(vector :objects %) (m/step-objects step)))))

(defn- claimed-atoms [document steps]
  (m/selection-nodes document (mapcat step-item-claims steps)))

(defn- mechanism-atoms [document {:keys [kind anchors]}]
  (when (= :arrow kind)
    (let [from (m/anchor-atoms document (:from anchors))
          to (m/anchor-atoms document (:to anchors))]
      (when (and (seq from) (seq to))
        (into (set from) to)))))

(defn scoped-items
  "Include standalone mechanism arrows with both attachments inside the requested steps."
  [document steps]
  (let [items (into #{} (mapcat step-items) steps)
        atoms (claimed-atoms document steps)
        assigned (into #{} (mapcat :arrows) (mapcat val (:schemes document)))]
    (into items
          (keep (fn [[id object]]
                  (when-let [anchors (when-not (assigned id) (mechanism-atoms document object))]
                    (when (set/subset? anchors atoms)
                      [:objects id]))))
          (:objects document))))

(defn artwork-scopes [document [kind id]]
  (let [object (when (= kind :objects) (get-in document [:objects id]))
        arrow? (= :arrow (:kind object))]
    (if-let [{:keys [steps active]} (when arrow? (linked-step document id))]
      {:route steps :step [(steps active)]}
      (let [atoms (case kind :nodes [id] :bonds (get-in document [:bonds id :nodes]) nil)
            anchors (mechanism-atoms document object)
            includes-mechanism? (when anchors #(set/subset? anchors (claimed-atoms document %)))
            matches? (cond
                       includes-mechanism? #(includes-mechanism? [%])
                       (and (= kind :objects) (not arrow?)) #(some #{id} (m/step-objects %))
                       (seq atoms) (fn [step]
                                     (some #(every? (set %) atoms) (step-molecules step))))]
        (when matches?
          (let [[match other] (keep (fn [steps]
                                     (let [matched (filterv matches? steps)]
                                       (when (or (seq matched) (and includes-mechanism? (includes-mechanism? steps)))
                                         (cond-> {:route steps}
                                           (= 1 (count matched)) (assoc :step matched)))))
                                   (vals (:schemes document)))]
            (if other {:ambiguous? true} match)))))))

(defn linked-items [document arrow scope]
  (when (= :arrow (get-in document [:objects arrow :kind]))
    (when-let [steps (get (artwork-scopes document [:objects arrow]) scope)]
      (m/expand-selection document (scoped-items document steps)))))

(def participant-arrow-types #{:normal :equilibrium :retrosynthetic})

(defn reaction-shaft? [{:keys [kind from to arrow-type line-type head no-go]}]
  (and (= kind :arrow) from to
       (participant-arrow-types (or arrow-type :normal))
       (not= :wavy line-type) (not= :none head)
       (not= :cross no-go) (> (v/distance from to) 1e-8)))

(defn retrosynthetic? [arrow] (= :retrosynthetic (:arrow-type arrow)))

(defn endpoint-roles [arrow]
  (if (retrosynthetic? arrow) [:products :reactants] m/reaction-molecule-roles))

(defn above-side [[x y]]
  (if (or (neg? x) (and (zero? x) (pos? y))) 1 -1))

(defn participant-arrow [document {:keys [arrows] :as step}]
  (let [[id] arrows
        arrow (get-in document [:objects id])]
    (when (and (= 1 (count arrows)) (m/step-participants? step)
               (= :arrow (:kind arrow))
               (or (participant-arrow-types (:arrow-type arrow :normal))
                   ;; A source scheme may explicitly use a shaft without arrowheads.
                   (and (= :none (:arrow-type arrow)) (:id step)))
               (not (:anchors arrow)))
      id)))

(defn single-participant-arrow [document {:keys [reactants products] :as step}]
  (when (and (seq reactants) (seq products))
    (participant-arrow document step)))

(defn single-straight-arrow [document step]
  (when-let [id (single-participant-arrow document step)]
    (when-not (some (get-in document [:objects id]) [:arc :control :control2 :beziers])
      id)))

(defn condition-only-arrow [document {:keys [arrows] :as step}]
  (let [[id] arrows
        arrow (get-in document [:objects id])]
    (when (and (= 1 (count arrows)) (m/step-assigned? step) (not (m/step-participants? step))
               (reaction-shaft? arrow) (not-any? arrow [:anchors :arc :control :control2 :beziers]))
      id)))

(defn save-scheme [document id steps]
  (let [next-id (m/next-id document)
        scheme-id (or id next-id)
        previous (into {} (map (juxt :arrows :id)) (get-in document [:schemes id]))
        fresh-id (atom (if id (dec next-id) next-id))]
    [(-> (reduce (fn [doc arrow]
                   (cond-> doc (get-in doc [:objects arrow :free-reaction-arrow?])
                     (update-in [:objects arrow] dissoc :free-reaction-arrow?)))
                 document (mapcat :arrows steps))
         (assoc-in [:schemes scheme-id]
                   (mapv #(assoc (normalize-step (m/retain-detached-participant document %))
                                 :id (or (:id %) (previous (:arrows %)) (swap! fresh-id inc))) steps)))
     scheme-id]))

(defn atom-roles [step]
  (mapv #(set (mapcat identity (get step %))) m/reaction-molecule-roles))

(defn grouped-participants? [document {:keys [arrows] :as step}]
  (when (seq (:groups document))
    (let [roles (atom-roles step)
          participants (apply set/union roles)]
      (and (every? seq roles)
           (some (fn [arrow]
                   (let [members (m/expand-selection document #{[:objects arrow]})]
                     (set/subset? participants (m/selection-nodes document members))))
                 arrows)))))

(defn molecule-sets [step role]
  (into #{} (map set) (get step role)))

(defn valid-pair? [[left right] [a b]] (and (left a) (right b)))

(defn condition-object? [{:keys [kind pos]}]
  (and (#{:text :plus} kind) (some? pos)))

(defn step-error [document step & [allow-conditions?]]
  (let [[left right :as atoms] (atom-roles step)]
    (cond
      (not (and (seq (:arrows step)) (every? #(step-arrow? document %) (:arrows step))))
      "Choose a reaction arrow"
      (not (or (seq left) (seq right) (and allow-conditions? (m/step-assigned? step))))
      "Choose a reactant or product"
      (seq (set/intersection left right)) "A molecule can only be on one side of a step"
      (not (every? #(valid-pair? atoms %) (mapcat step m/reaction-map-roles)))
      "Map each reactant atom to a product atom")))

(defn authored-step-error [document step]
  (or (step-error document step true)
      (when (some (set (:arrows step)) (keep :object (mapcat step m/reaction-condition-roles)))
        "A step’s arrow cannot also be its condition")))

(defn mapped-pairs [step]
  (into [] (comp (mapcat step) (distinct)) m/reaction-map-roles))

(defn bond-changes
  "Compare bonds whose two ends have unambiguous atom correspondence in this step."
  [document step {:keys [aromatic unchecked] :or {aromatic #{} unchecked #{}}}]
  (let [roles (atom-roles step)
        pairs (filterv #(valid-pair? roles %) (mapped-pairs step))
        left-counts (frequencies (map first pairs))
        right-counts (frequencies (map second pairs))
        pairs (filterv (fn [[a b]] (= 1 (left-counts a) (right-counts b))) pairs)
        left-index (into {} (map (fn [[a _]] [a a])) pairs)
        right-index (into {} (map (fn [[a b]] [b a])) pairs)
        index (fn [atoms]
                (into {} (keep (fn [[id bond]]
                                 (let [[a b] (map atoms (m/ends bond))]
                                   (when (and (some? a) (some? b))
                                     [(if (< a b) [a b] [b a]) {:id id :query? (boolean (:query-order bond))
                                                   :order (cond
                                                            (aromatic id) :aromatic
                                                            (m/dative-bond? bond) [:dative (atoms (first (m/dative-ends bond)))]
                                                            (= 1.5 (:order bond)) :aromatic
                                                            :else (:order bond 1))}]))))
                      (:bonds document)))
        left (index left-index)
        right (index right-index)
        compared (set/union (set (keys left)) (set (keys right)))]
    (reduce (fn [result key]
              (let [{a :id a-order :order a-query? :query?} (left key)
                    {b :id b-order :order b-query? :query?} (right key)]
                (cond
                  (nil? a) (update result :changes conj {:kind :formed :bonds [b]})
                  (nil? b) (update result :changes conj {:kind :broken :bonds [a]})
                  (or (unchecked a) (unchecked b) a-query? b-query?) (update result :unchecked inc)
                  (not= a-order b-order) (update result :changes conj {:kind :order-changed :bonds [a b]})
                  :else result)))
            {:changes [] :compared (count compared) :unchecked 0}
            (sort compared))))

(defn update-maps [step f]
  (reduce #(update %1 %2 f) step m/reaction-map-roles))

(defn reconcile-branch-transfer
  "Keep participant roles with their stationary molecules after moving a branch."
  [document fixed transferred]
  (let [residue (fn [ids]
                  (if (some transferred ids)
                    (or (not-empty (filterv (complement transferred) ids)) [fixed])
                    ids))
        trim-step (fn [step]
                    (let [step (reduce #(update %1 %2 (partial mapv residue)) step m/reaction-molecule-roles)]
                      (reduce (fn [step role]
                                (update step role #(mapv (fn [entry]
                                                           (cond-> entry (:atoms entry) (update :atoms residue))) %)))
                              step m/reaction-condition-roles)))
        reconciled (-> document (m/map-scheme-steps trim-step) m/reconcile-schemes)
        updated (m/map-scheme-steps
                 reconciled
                 (fn [step]
                   (let [roles (atom-roles step)]
                     (update-maps step #(filterv (fn [pair]
                                                   (or (not-any? transferred pair) (valid-pair? roles pair))) %)))))]
    {:document updated :removed-maps? (not= (:schemes reconciled) (:schemes updated))}))

(defn reverse-step [{:keys [reactants products] :as step}]
  (cond-> (-> step (assoc :reactants products :products reactants)
              (update-maps #(mapv (fn [[a b]] [b a]) %)))
    (:detached-participant step)
    (update-in [:detached-participant :role] {:reactants :products :products :reactants})))

(defn atom-identity [node]
  (when node [(:elem node :C) (:isotope node 0)]))

(defn- newly-incompatible [before after property pairs]
  ;; Native files can contain existing assignments between unlike atoms.
  (into #{}
        (filter (fn [[a b]]
                  (let [original (property (before a))]
                    (and (some? original) (= original (property (before b)))
                         (not= (property (after a)) (property (after b)))))))
        pairs))

(defn retain-compatible-atom-maps [document previous]
  (if (identical? (:nodes document) (:nodes previous))
    document
    (let [before #(atom-identity (get-in previous [:nodes %]))
          current #(atom-identity (get-in document [:nodes %]))]
      (m/map-scheme-steps
       document
       (fn [step]
         (let [wrong-element (newly-incompatible before current first (mapped-pairs step))
               step (cond-> step
                      (seq wrong-element) (update-maps #(filterv (complement wrong-element) %)))
               wrong-isotope (newly-incompatible before current identity (:auto-map step))]
           (cond-> step
             (seq wrong-isotope) (-> (update :auto-map #(filterv (complement wrong-isotope) %))
                                     (update :atom-map #(filterv (complement (reduce disj wrong-isotope (:manual-map step))) %))))))))))

(defn remove-pair [step pair]
  (update-maps step #(filterv (complement #{pair}) %)))

(defn manual-pair [step [a b :as pair]]
  (if (some #{pair} (mapped-pairs step))
    (remove-pair step pair)
    (-> step
        (update-maps #(filterv (fn [[from to]] (and (not= a from) (not= b to))) %))
        (update :atom-map conj pair)
        (update :manual-map conj pair))))

(defn- replace-scheme [document scheme steps]
  (if (seq steps)
    (let [[document id] (save-scheme document scheme steps)
          moved (set (keep :id steps))]
      (update document :schemes
              (fn [schemes]
                (into {} (keep (fn [[scheme entries]]
                                 (when-let [entries (seq (if (= scheme id) entries (remove (comp moved :id) entries)))]
                                   [scheme (vec entries)]))) schemes))))
    (if (contains? (:schemes document) scheme)
      (let [schemes (dissoc (:schemes document) scheme)]
        (if (seq schemes) (assoc document :schemes schemes) (dissoc document :schemes)))
      document)))

(defn apply-draft [document scheme steps]
  (let [updated (replace-scheme document scheme steps)]
    (if-let [previous (seq (mapcat :arrows (get-in document [:schemes scheme])))]
      (let [retained (into #{} (mapcat :arrows) (mapcat val (:schemes updated)))]
        (reduce (fn [doc id]
                  (if (= :arrow (get-in doc [:objects id :kind]))
                    (assoc-in doc [:objects id :free-reaction-arrow?] true)
                    doc))
                updated (remove retained previous)))
      updated)))

(defn unlink-step [document arrow]
  (when-let [{:keys [scheme steps active]} (unlinkable-step document arrow)]
    (-> (apply-draft document scheme (into (subvec steps 0 active) (subvec steps (inc active))))
        (m/split-disconnected-schemes document))))

(defn selection-step [document selection]
  (let [selection (m/expand-selection document selection)
        ids (m/selection-nodes document selection)
        object-ids (sort (keep (fn [[kind id]] (when (= :objects kind) id)) selection))
        arrows (filterv #(step-arrow? document %) object-ids)
        {:keys [from to arrow-type] :as arrow} (get-in document [:objects (first arrows)])]
    (when-not (and (= 1 (count arrows)) (participant-arrow-types (or arrow-type :normal))
                   (> (v/distance from to) 1e-8))
      (throw (ex-info "Select one reaction arrow with its participants" {})))
    (let [[tail-role head-role] (endpoint-roles arrow)
          axis (v/displacement from to) length2 (v/len-squared axis)
          along #(/ (v/inner-product axis (v/displacement from %)) length2)
          side (fn [point] (let [[dx dy] axis [x y] (v/displacement from point)]
                             (if (pos? (* (above-side axis) (- (* dx y) (* dy x)))) :above :below)))
          molecules (for [component (m/components document) :when (some ids component)
                          :let [atoms (vec (sort component))
                                center (v/scale (reduce v/translate [0 0] (map #(get-in document [:nodes % :pos]) atoms))
                                                (/ 1 (count atoms)))]]
                      [atoms center])
          step (reduce (fn [step [atoms center]]
                         (let [fraction (along center)]
                           (cond
                             (<= fraction 0) (update step tail-role conj atoms)
                             (>= fraction 1) (update step head-role conj atoms)
                             :else (update step (side center) conj {:atoms atoms}))))
                       {:reactants [] :products [] :arrows arrows :above [] :below [] :pluses []}
                       (sort-by (comp along second) molecules))]
      (when-not (and (seq (:reactants step)) (seq (:products step)))
        (throw (ex-info "Select a molecule past each end of the reaction arrow" {})))
      (reduce (fn [step id]
                (let [{:keys [pos] :as object} (get-in document [:objects id])]
                  (cond (plus-sign? object) (update step :pluses conj id)
                        (and pos (<= 0 (along pos) 1)) (update step (side pos) conj {:object id})
                        :else step)))
              step (remove (set arrows) object-ids)))))

(defn link-selection [document selection]
  (let [{:keys [arrows] :as step} (selection-step document selection)
        linked (first (for [[scheme-id steps] (sort-by key (:schemes document))
                            [index previous] (map-indexed vector steps) :when (= arrows (:arrows previous))]
                        [scheme-id index (:id previous)]))]
    (if-let [[scheme-id index id] linked]
      (update-in document [:schemes scheme-id index]
                 (fn [previous]
                   (assoc (if (m/step-participants? previous)
                            (merge previous step)
                            (assign-step-roles previous step))
                          :id id)))
      (first (save-scheme document nil [step])))))
