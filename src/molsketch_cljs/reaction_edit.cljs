(ns molsketch-cljs.reaction-edit
  "Draft operations for editing a reaction scheme by picking existing artwork."
  (:require [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-layout :as layout]
            [molsketch-cljs.reactions :as reactions]))

(defn current-step [{:keys [steps active]}] (get steps active))

(defn indexes-by-arrow [steps]
  (into {} (for [[index step] (map-indexed vector steps) arrow (:arrows step)] [arrow index])))

(defn linked-step [document arrow]
  (first (for [[scheme steps] (sort-by key (:schemes document))
               :let [index (get (indexes-by-arrow steps) arrow)]
               :when (some? index)]
           {:scheme scheme :steps steps :active index})))

(defn selected-arrows [document selection]
  (sort (keep (fn [[kind id]] (when (and (= :objects kind) (= :arrow (get-in document [:objects id :kind]))) id))
              (m/expand-selection document selection))))

(defn choose-role [draft role]
  (-> draft (assoc :role role) (dissoc :map-start :error)))

(defn choose-step [draft index]
  (if (get-in draft [:steps index])
    (-> draft (assoc :active index) (choose-role :reactants))
    draft))

(defn blank-step [arrow] (reactions/normalize-step {:arrows [arrow]}))

(defn add-step [{:keys [base steps] :as draft} arrow]
  (if-let [index (get (indexes-by-arrow steps) arrow)]
    (choose-step draft index)
    (let [{linked-steps :steps linked-index :active :as linked} (linked-step base arrow)]
      (if (and (empty? steps) (nil? (:scheme draft)) linked)
        (-> (merge draft linked) (choose-role :reactants))
        (-> draft (update :steps conj (or (get linked-steps linked-index) (blank-step arrow)))
            (choose-step (count steps)))))))

(defn start [document selection]
  (let [arrows (selected-arrows document selection)
        linked (some #(linked-step document %) arrows)
        seed (when (and (= 1 (count arrows)) (nil? linked))
               (try (reactions/normalize-step (reactions/selection-step document selection))
                    (catch :default _ (blank-step (first arrows)))))
        draft (merge {:base document :steps (if seed [seed] []) :active 0 :role :reactants} linked)
        draft (reduce add-step draft (remove (indexes-by-arrow (:steps draft)) arrows))]
    (cond-> draft (empty? (:steps draft)) (choose-role :new-step))))

(defn move-step [{:keys [steps active] :as draft} delta]
  (let [to (+ active delta)]
    (if (and (get steps active) (get steps to))
      (-> draft (assoc :steps (assoc steps active (steps to) to (steps active)))
          (choose-step to))
      draft)))

(defn remove-step [{:keys [steps active] :as draft}]
  (if (get steps active)
    (let [steps (into (subvec steps 0 active) (subvec steps (inc active)))
          draft (assoc draft :steps steps)]
      (if (seq steps) (choose-step draft (min active (dec (count steps)))) (choose-role draft :new-step)))
    draft))

(defn toggle-entry [entries match? value]
  (if (some match? entries) (into [] (remove match?) entries) (conj entries value)))

(defn toggle-molecule [step document role atom]
  (let [opposite ({:reactants :products :products :reactants} role)
        same? #(some #{atom} %)
        participant (or (first (filter same? (get step opposite))) (reactions/molecule document atom))
        updated (-> step (update role toggle-entry same? participant)
                    (update opposite #(into [] (remove same?) %)))
        atoms (reactions/atom-roles updated)]
    (reactions/update-maps updated #(filterv (partial reactions/valid-pair? atoms) %))))

(defn toggle-condition [step document role [kind id]]
  (let [opposite ({:above :below :below :above} role)
        same? (if (= kind :nodes) #(some #{id} (:atoms %)) #(= id (:object %)))
        value (or (first (filter same? (get step opposite)))
                  (if (= kind :nodes) {:atoms (reactions/molecule document id)} {:object id}))]
    (-> step (update role toggle-entry same? value) (update opposite #(into [] (remove same?) %)))))

(defn update-step [draft f & args] (apply update-in draft [:steps (:active draft)] f args))

(defn pick-map [{:keys [map-start base] :as draft} atom]
  (let [[left right] (reactions/atom-roles (current-step draft))
        element #(get-in base [:nodes % :elem] :C)]
    (cond
      (left atom) (update draft :map-start #(when (not= atom %) atom))
      (not (and map-start (right atom))) (assoc draft :error "Choose a reactant atom, then its product atom")
      (not= (element map-start) (element atom)) (assoc draft :error "Map atoms of the same element")
      :else (-> draft (update-step reactions/manual-pair [map-start atom]) (dissoc :map-start)))))

(defn pick [{:keys [base role active steps] :as draft} [kind id]]
  (let [object (when (= kind :objects) (get-in base [:objects id]))
        atom (case kind :nodes id :bonds (first (m/ends (get-in base [:bonds id]))) nil)
        arrow? (= :arrow (:kind object))
        draft (dissoc draft :error)]
    (case role
      :new-step
      (if arrow? (add-step draft id) (assoc draft :error "Click an arrow to add a step"))
      (:reactants :products)
      (if atom (update-step draft toggle-molecule base role atom)
          (assoc draft :error "Click an atom or bond in the molecule"))
      (:above :below)
      (cond
        atom (update-step draft toggle-condition base role [:nodes atom])
        object (update-step draft toggle-condition base role [:objects id])
        :else (assoc draft :error "Click a caption or molecule"))
      :pluses
      (if (reactions/plus-sign? object) (update-step draft update :pluses toggle-entry #{id} id)
          (assoc draft :error "Click a plus sign"))
      :arrows
      (let [owner (get (indexes-by-arrow steps) id)
            linked (linked-step base id)
            original (get (:steps linked) (:active linked))
            step (current-step draft)]
        (cond
          (not arrow?) (assoc draft :error "Click a reaction arrow")
          (or (and owner (not= owner active)) (and original (not= (:id original) (:id step))))
          (assoc draft :error "Use Add step to bring in a linked arrow")
          (and (= owner active) (= 1 (count (:arrows step)))) (assoc draft :error "Each step needs an arrow")
          :else (update-step draft update :arrows toggle-entry #{id} id)))
      :atom-map
      (if (= :nodes kind) (pick-map draft id) (assoc draft :error "Click the atom itself"))
      draft)))

(defn validation-error [{:keys [base steps]}]
  (let [originals (into {} (map (juxt :id identity)) (mapcat val (:schemes base)))]
    (first (keep-indexed (fn [index step]
                           (when (not= step (get originals (:id step)))
                             (when-let [error (reactions/step-error base step)]
                               (str "Step " (inc index) " · " error)))) steps))))

(defn step-items [step]
  (into (set (map #(vector :nodes %) (m/step-atoms step)))
        (map #(vector :objects %)) (m/step-objects step)))

(defn toggle-layout [draft]
  (update draft :layout? not))

(defn change [draft f & args]
  (let [next (apply f draft args)]
    (if (and (= (:layout? draft) (:layout? next)) (= (:steps draft) (:steps next)))
      next
      (let [next (dissoc next :layout-preview :layout-error)]
        (if (:layout? next)
          (try (assoc next :layout-preview (layout/arrange-horizontal (:base next) (:steps next)))
               (catch :default error (assoc next :layout-error (.-message error))))
          next)))))
