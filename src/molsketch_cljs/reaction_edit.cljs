(ns molsketch-cljs.reaction-edit
  "Draft operations for assigning reaction roles and placing conditions."
  (:require [clojure.set :as set]
            [molsketch-cljs.atom-mapping :as mapping]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.history :as history]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-geometry :as geometry]
            [molsketch-cljs.reaction-layout :as layout]
            [molsketch-cljs.reaction-suggestions :as suggestions]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(def step-items reactions/step-items)

(defn current-step [{:keys [steps active]}] (get steps active))

(defn destination-candidate [{:keys [hovered candidate]}]
  (or hovered candidate))

(defn preview-artwork [{:keys [base direction-preview caption-artwork]}]
  (or direction-preview caption-artwork base))

(def ^:private opposite-role {:reactants :products :products :reactants :above :below :below :above})

(def member-roles (set (keys opposite-role)))

(def step-picking-roles (conj member-roles :atom-map :pluses))

(defn indexes-by-arrow [steps]
  (into {} (for [[index step] (map-indexed vector steps) arrow (:arrows step)] [arrow index])))

(defn selected-arrows [document selection]
  (sort (keep (fn [[kind id]] (when (and (= :objects kind) (reactions/step-arrow? document id)) id))
              (m/expand-selection document selection))))

(defn selected-scheme [document selection]
  (when-let [arrows (seq (selected-arrows document selection))]
    (let [selected (set arrows)
          [[scheme steps] & others] (filter (fn [[_ steps]] (some selected (mapcat :arrows steps)))
                                             (:schemes document))]
      (when (and scheme (empty? others) (every? (set (mapcat :arrows steps)) arrows))
        [scheme steps]))))

(defn- suggestion-scope [document selection]
  (let [selection (m/expand-selection document selection)]
    (when (or (seq (m/selection-nodes document selection))
              (some (fn [[kind id]] (and (= :objects kind)
                                         (#{:text :plus} (get-in document [:objects id :kind])))) selection))
      selection)))

(defn step-arrows [document selection]
  (let [arrows (selected-arrows document selection)]
    (if (next arrows)
      (let [primary (into #{} (filter (fn [id]
                                        (let [arrow (get-in document [:objects id])]
                                          (or (reactions/linked-step document id)
                                              (= :equilibrium (:arrow-type arrow))
                                              (suggestions/shaft arrow))))) arrows)
            scope (or (suggestion-scope document selection) (m/all-items document))
            routed (into primary (suggestions/curves-between-molecules document scope (remove primary arrows)))]
        (or (seq (filter routed arrows)) arrows))
      arrows)))

(defn choose-role [draft role]
  (-> draft (assoc :role role) (dissoc :map-start :error :suggestion :attachment-warning :copy-feedback :fragment-edit)))

(defn choose-step [{:keys [role] :as draft} index]
  (if (get-in draft [:steps index])
    (-> draft (assoc :active index) (choose-role (if (#{nil :new-step} role) :reactants role)))
    draft))

(defn blank-step [arrow] (reactions/normalize-step {:arrows [arrow]}))

(defn unassigned? [step]
  (and (= 1 (count (:arrows step))) (not (m/step-participants? step))))

(defn roles-incomplete? [step]
  (and (= 1 (count (:arrows step))) (some #(empty? (get step %)) m/reaction-molecule-roles)))

(defn suggest-roles [{:keys [steps scope active] :as draft} & [{:keys [include-open-steps?]}]]
  (let [eligible? (if include-open-steps? roles-incomplete? unassigned?)
        open-steps (filter eligible? steps)]
    (if (empty? open-steps)
      draft
      (let [document (preview-artwork draft)
            proposals (suggestions/propose document (or scope (m/all-items document)) steps)
            accepted (mapv (fn [step proposal] (when (eligible? step) proposal)) steps proposals)
            n (count (filter some? accepted))
            updated (mapv (fn [step roles] (if roles (reactions/assign-step-roles step roles) step)) steps accepted)
            complete? (= n (count open-steps))
            order? (and complete? (every? #(or (:id %) (unassigned? %)) steps))
            ordered (if order? (suggestions/sequence-order updated) updated)
            active (cond
                     (not order?) active
                     (and (= n (count steps)) (not-any? :id steps)) 0
                     :else (get (indexes-by-arrow ordered) (first (:arrows (get steps active))) active))]
        (-> draft
            (assoc :steps ordered :active active :suggestion
                   (cond
                     (zero? n) "No clear assignments. Pick molecules or select a smaller part of the drawing."
                     complete? "Review suggested roles. Enter applies the scheme."
                     :else (str n " of " (count open-steps) " incomplete steps filled. Pick roles for the remaining steps.")))
            (dissoc :error :map-start))))))

(defn add-step [{:keys [base steps] :as draft} arrow]
  (if-let [index (get (indexes-by-arrow steps) arrow)]
    (choose-step draft index)
    (let [{linked-steps :steps linked-index :active :as linked} (reactions/linked-step base arrow)]
      (if (and (empty? steps) (nil? (:scheme draft)) linked)
        (-> (merge draft linked) (choose-role :reactants))
        (-> draft (update :steps conj (or (get linked-steps linked-index) (blank-step arrow)))
            (choose-step (count steps)))))))

(defn start [document selection & [linked-context]]
  (let [selection (m/expand-selection document selection)
        arrows (step-arrows document selection)
        linked (or linked-context (some #(reactions/linked-step document %) arrows))
        scope (when (seq arrows) (suggestion-scope document selection))
        draft (merge {:base document :scope scope :steps [] :active 0 :role :reactants} linked)
        draft (reduce add-step draft (remove (indexes-by-arrow (:steps draft)) arrows))]
    (cond-> draft
      (empty? (:steps draft)) (choose-role :new-step)
      (and scope (seq arrows)) suggest-roles)))

(defn move-step [{:keys [steps active] :as draft} delta]
  (let [to (+ active delta)]
    (if (and (get steps active) (get steps to))
      (-> draft (assoc :steps (assoc steps active (steps to) to (steps active)))
          (choose-step to))
      draft)))

(defn- reverse-draft [{:keys [base scheme steps active reversed-arrows caption-artwork] :as draft} route?]
  (let [targets (if route? steps [(current-step draft)])
        arrows (into #{} (mapcat :arrows) targets)
        target-ids (into #{} (keep :id) targets)
        other-draft-steps (when-not route? (keep-indexed #(when (not= active %1) %2) steps))
        prior-steps (remove (comp target-ids :id) (mapcat val (:schemes base)))
        shared? (some arrows (mapcat :arrows (concat other-draft-steps prior-steps)))]
    (cond
      (empty? arrows) (assoc draft :error (if route? "Add a reaction arrow before reversing the route"
                                                "Add an arrow before reversing this step"))
      shared? (assoc draft :error (if route? "An arrow in this route also belongs to a step outside it"
                                           "An arrow in this step also belongs to another step"))
      :else
      (try
        (let [reversed (reduce (fn [ids id] (if (ids id) (disj ids id) (conj ids id))) (or reversed-arrows #{}) arrows)
              preview (when (seq reversed)
                        (let [draft-ids (into #{} (keep :id) steps)
                              other-steps (remove (comp draft-ids :id) (mapcat val (dissoc (:schemes base) scheme)))]
                          (geometry/reverse-arrows (or caption-artwork base) reversed (concat other-steps steps))))
              revised (if route? (mapv reactions/reverse-step (rseq steps))
                                  (update steps active reactions/reverse-step))]
          (-> draft
              (assoc :steps revised :active (if route? (- (dec (count steps)) active) active)
                     :reversed-arrows reversed :direction-preview preview
                     :suggestion (if route? "Route reversed · Apply scheme to keep it"
                                            "Step reversed · Apply scheme to keep it"))
              (dissoc :error :map-start :attachment-warning)))
        (catch :default error (assoc draft :error (.-message error)))))))

(defn reverse-route [draft] (reverse-draft draft true))

(defn reverse-current-step [draft] (reverse-draft draft false))

(defn remove-step [{:keys [steps active] :as draft}]
  (if (get steps active)
    (let [steps (into (subvec steps 0 active) (subvec steps (inc active)))
          draft (assoc draft :steps steps)]
      (if (seq steps) (choose-step draft (min active (dec (count steps)))) (choose-role draft :new-step)))
    draft))

(defn toggle-entry [entries match? value]
  (if (some match? entries) (into [] (remove match?) entries) (conj entries value)))

(defn- with-separators [step order pairs]
  (let [step (assoc step :pluses (filterv (complement pairs) order))]
    ;; Keep the sign order while a draft can still restore detached links.
    (if (seq pairs)
      (vary-meta step assoc ::detached-pluses {:order order :pairs pairs})
      (vary-meta step dissoc ::detached-pluses))))

(defn- toggle-plus [step id]
  (if-let [{:keys [order pairs]} (::detached-pluses (meta step))]
    (with-separators step (if (pairs id) order (toggle-entry order #{id} id)) (dissoc pairs id))
    (update step :pluses toggle-entry #{id} id)))

(defn- edit-separator-order [step edit]
  (if-let [{:keys [order pairs]} (::detached-pluses (meta step))]
    (let [updated (edit order)]
      (with-separators step updated (select-keys pairs updated)))
    (update step :pluses edit)))

(defn- reconcile-separators [document before after]
  (let [{:keys [order pairs] :or {order (:pluses before)}} (::detached-pluses (meta before))]
    (if (seq order)
      (let [arrow (when (seq (:pluses before)) (reactions/participant-arrow document before))
            linked (when arrow
                     (let [boxes (geometry/step-participant-boxes document before (geometry/participant-boxes document))]
                       (geometry/step-separators document boxes before (get-in document [:objects arrow]))))
            neighbours (into (or pairs {}) (map (fn [[id {:keys [pair]}]] [id pair])) linked)
            lanes (mapv #(reactions/molecule-sets after %) m/reaction-molecule-roles)
            together? (fn [[_ pair]] (some #(every? % pair) lanes))]
        (with-separators after order (into {} (remove together?) neighbours)))
      after)))

(defn- toggle-molecule [step document role atom]
  (let [opposite (opposite-role role)
        same? #(some #{atom} %)
        participant (or (first (filter same? (get step opposite))) (reactions/molecule document atom))
        updated (-> step (update role toggle-entry same? participant)
                    (update opposite #(into [] (remove same?) %)))
        atoms (reactions/atom-roles updated)]
    (reactions/update-maps updated #(filterv (partial reactions/valid-pair? atoms) %))))

(defn toggle-condition [step document role [kind id]]
  (let [opposite (opposite-role role)
        same? (if (= kind :nodes) #(some #{id} (:atoms %)) #(= id (:object %)))
        value (or (first (filter same? (get step opposite)))
                  (if (= kind :nodes) {:atoms (reactions/molecule document id)} {:object id}))]
    (-> step (update role toggle-entry same? value) (update opposite #(into [] (remove same?) %)))))

(defn update-step [draft f & args] (apply update-in draft [:steps (:active draft)] f args))

(defn caption-target [{:keys [role] :as draft}]
  (let [[arrow & others] (:arrows (current-step draft))]
    (when (and (not= :new-step role) arrow (empty? others)
               (geometry/condition-target (preview-artwork draft) arrow))
      {:arrow arrow :side (if (= role :below) :below :above)})))

(defn condition-caption? [{:keys [steps] :as draft} id]
  (let [document (preview-artwork draft)
        caption (get-in document [:objects id])]
    (and (= :text (:kind caption)) (not (:overall-charge? caption))
         (not (reactions/plus-sign? caption))
         (not (m/alternative-definition document [:objects id]))
         (some #(= id (:object %)) (mapcat #(mapcat % m/reaction-condition-roles) steps)))))

(defn caption-placement [{:keys [scheme steps]} document id]
  (geometry/editable-condition (reactions/apply-draft document scheme steps) id))

(defn- change-step-artwork [{:keys [base direction-preview caption-artwork] :as draft} edit]
  (cond-> (assoc draft :caption-artwork (edit (or caption-artwork base)))
    direction-preview (update :direction-preview edit)))

(defn cancel-fragment-edit [draft]
  (dissoc draft :fragment-edit :error))

(defn start-fragment-edit [draft mode]
  (if (and (member-roles (:role draft)) (current-step draft))
    (-> draft
        (assoc :fragment-edit {:mode mode :picked []})
        (dissoc :error :suggestion :attachment-warning))
    (assoc draft :error "Choose a molecule role before editing its fragments")))

(defn- role-atoms [role entry]
  (if (#{:reactants :products} role) entry (:atoms entry)))

(defn- molecule-entry [role atoms]
  (if (#{:reactants :products} role) atoms {:atoms atoms}))

(defn- replace-participants [step role picked groups]
  (let [chosen (set picked)
        selected? #(chosen (role-atoms role %))
        [before after] (split-with (complement selected?) (step role))]
    (assoc step role (into (into (vec before) (map (partial molecule-entry role)) groups)
                          (remove selected?) after))))

(defn- participant-fragments [document atoms]
  (loop [remaining (into (sorted-set) atoms) fragments []]
    (if-let [id (first remaining)]
      (let [component (m/component document id)]
        (recur (reduce disj remaining component) (conj fragments (vec (sort component)))))
      fragments)))

(defn- fragment-target [{:keys [base role fragment-edit] :as draft} [kind id]]
  (when-let [atom (case kind :nodes id :bonds (first (m/ends (get-in base [:bonds id]))) nil)]
    (let [step (current-step draft)
          contains-atom? #(some #{atom} %)
          current (some #(let [atoms (role-atoms role %)] (when (contains-atom? atoms) atoms)) (step role))
          others (some (fn [slot] (some #(contains-atom? (role-atoms slot %)) (step slot)))
                       (disj member-roles role))
          mode (:mode fragment-edit)
          atoms (or current (reactions/molecule base atom))]
      (cond
        (and (= :group mode) others)
        {:entry (molecule-entry role atoms) :error "This fragment belongs to another role in this step"}
        (= :group mode) {:entry (molecule-entry role atoms) :atoms atoms}
        current
        (let [parts (participant-fragments base atoms)]
          (if (next parts) {:entry (molecule-entry role atoms) :atoms atoms :parts parts}
            {:entry (molecule-entry role atoms) :error "This participant already consists of one connected fragment"}))
        :else {:entry (molecule-entry role atoms) :error "Choose a grouped participant in this role"}))))

(defn- internal-separators [document step atoms]
  (when-let [id (reactions/participant-arrow document step)]
    (let [boxes (geometry/step-participant-boxes document step (geometry/participant-boxes document))]
      (into #{} (keep (fn [[id {:keys [pair]}]] (when (every? #(set/subset? % atoms) pair) id)))
            (geometry/step-separators document boxes step (get-in document [:objects id]))))))

(defn- discard-merged-separators [{:keys [base steps scheme active] :as draft} before atoms]
  (if-let [ids (not-empty (internal-separators (preview-artwork draft) before atoms))]
    (let [others (concat (keep-indexed #(when (not= %1 active) %2) steps)
                         (mapcat val (dissoc (:schemes base) scheme)))
          shared (into #{} (mapcat :pluses) others)
          owned (set/difference ids shared)]
      (cond-> (update-step draft edit-separator-order #(filterv (complement ids) %))
        (seq owned) (change-step-artwork #(m/delete-selection % (set (map (fn [id] [:objects id]) owned))))))
    draft))

(defn finish-fragment-group [{:keys [role fragment-edit] :as draft}]
  (let [picked (:picked fragment-edit)]
    (if-not (next picked)
      (assoc draft :error "Pick at least two fragments or participants to group")
      (let [before (current-step draft)
            atoms (into (sorted-set) cat picked)
            updated (-> draft cancel-fragment-edit
                        (update-step replace-participants role picked [(vec atoms)])
                        (assoc :suggestion "Fragments grouped · Apply scheme to keep the edit"))]
        (if (#{:reactants :products} role)
          (discard-merged-separators updated before atoms)
          updated)))))

(defn- place-split-separators [{:keys [role] :as draft} parts]
  (let [document (preview-artwork draft)
        step (current-step draft)]
    (if-let [shaft (when (#{:reactants :products} role)
                     (when-let [id (reactions/participant-arrow document step)] (get-in document [:objects id])))]
      (let [axis (v/displacement (:from shaft) (:to shaft))
            boxes (geometry/step-participant-boxes document step (geometry/participant-boxes document))
            along #(v/inner-product axis (v/box-center (boxes %)))
            lane (sort-by along (reactions/molecule-sets step role))
            split (set (map set parts))
            gaps (for [[left right] (partition 2 1 lane) :when (and (split left) (split right) (< (along left) (along right)))]
                   (geometry/gap-center (boxes left) (boxes right)))
            obstacles (concat (map #(drawing/bounds document % []) (m/components document))
                              (map #(drawing/bounds document [] [%]) (keys (:objects document))))
            style (drawing/style document {})
            signs (keep (fn [point]
                          (when point
                            (let [sign (m/plus-mark document point)
                                  radius (+ (/ (+ (:line-width style) (first (:span sign))) 2) (:margin style))
                                  bounds (v/segment-box [point point] radius)]
                              (when-not (some #(v/boxes-intersect? bounds %) obstacles) sign))))
                        gaps)
            first-id (m/next-id document)
            objects (into (sorted-map) (map-indexed (fn [i sign] [(+ first-id i) sign])) signs)]
        (cond-> draft
          (seq objects) (-> (change-step-artwork #(update % :objects merge objects))
                            (update-step edit-separator-order #(into % (keys objects))))
          (< (count objects) (count gaps))
          (assoc :suggestion "Fragments separated · Add plus signs where needed")))
      draft)))

(defn- pick-fragment [{:keys [role fragment-edit] :as draft} item]
  (if-let [{:keys [atoms parts error]} (fragment-target draft item)]
    (cond
      error (assoc draft :error error)
      (= :group (:mode fragment-edit))
      (-> draft (update-in [:fragment-edit :picked] toggle-entry #{atoms} atoms) (dissoc :error))
      :else
      (-> draft cancel-fragment-edit
          (update-step replace-participants role [atoms] parts)
          (assoc :suggestion "Fragments separated · Apply scheme to keep the edit")
          (place-split-separators parts)))
    (assoc draft :error "Click a molecule to edit its fragment group")))

(defn add-caption [{:keys [layout-preview] :as draft} id {:keys [arrow side]} caption]
  (let [caption (if layout-preview
                  (geometry/place-condition (preview-artwork draft) arrow side caption id)
                  caption)]
    (-> draft
        (change-step-artwork #(reactions/replace-caption % id caption))
        (update-step update side (fnil conj []) {:object id})
        (assoc :suggestion "Condition placed · Apply scheme to keep it")
        (dissoc :error))))

(defn update-caption [{:keys [layout-preview] :as draft} id
                      {:keys [arrow step side original-side entry] :as condition} caption]
  (let [moved? (and original-side (not= side original-side))
        document (preview-artwork draft)
        ;; Arrangement owns the preview positions. Update the authored geometry
        ;; first so disabling the layout restores the authored route.
        caption (if layout-preview
                  (let [original (get-in document [:objects id])
                        revised (merge (dissoc caption :rotation) (select-keys original [:pos :rotation]))]
                    (cond
                      moved? (geometry/place-condition document arrow side revised id)
                      condition (geometry/refit-caption document id revised (caption-placement draft document id))
                      :else revised))
                  caption)]
    (cond-> (-> draft
                (change-step-artwork #(reactions/replace-caption % id caption))
                (assoc :suggestion "Condition updated · Apply scheme to keep it")
                (dissoc :error))
      moved? (-> (update-in [:steps (peek step) original-side] #(filterv (partial not= entry) %))
                 (update-in [:steps (peek step) side] (fnil conj []) entry)))))

(defn remove-caption [{:keys [steps active] :as draft} id]
  (let [remove-entry (fn [entries] (filterv #(not= id (:object %)) entries))
        updated (mapv (fn [step]
                        (let [next (reduce #(update %1 %2 remove-entry) step m/reaction-condition-roles)]
                          (when (or (= step next) (m/step-assigned? next)) next)))
                      steps)
        steps (into [] (keep identity) updated)
        next-active (max 0 (min (dec (count steps)) (count (keep identity (subvec updated 0 active)))))]
    (cond-> (-> draft
                (change-step-artwork #(m/delete-selection % #{[:objects id]}))
                (assoc :steps steps :active next-active :suggestion "Condition removed · Apply scheme to keep it")
                (dissoc :error))
      (nil? (get updated active)) (dissoc :map-start)
      (empty? steps) (assoc :layout? false :role :new-step))))

(defn mappable? [step]
  (and (seq (:reactants step)) (seq (:products step))))

(defn reviewable? [step]
  (and (mappable? step) (<= 2 (count (reactions/mapped-pairs step)))))

(defn- participants [step]
  (into (reactions/molecule-sets step :reactants) (reactions/molecule-sets step :products)))

(defn- route-molecules [steps]
  (into #{} (mapcat participants) steps))

(defn- connected-to? [molecules steps]
  (loop [reached molecules pending (mapv participants steps)]
    (let [{near true distant false} (group-by #(boolean (some reached %)) pending)]
      (cond
        (empty? distant) true
        (empty? near) false
        :else (recur (into reached cat near) distant)))))

(defn- matching-routes [document steps]
  (let [molecules (route-molecules steps)]
    (for [[id existing] (sort-by key (:schemes document))
          :let [existing-molecules (route-molecules existing)]
          :when (some molecules existing-molecules)]
      [id existing-molecules])))

(defn draft-destinations [{:keys [base scheme steps]}]
  (when (and (nil? scheme) (< 1 (count (:schemes base))) (seq steps)
             (not-any? :id steps) (every? mappable? steps))
    (let [routes (matching-routes base steps)]
      (when (next routes)
        (into [] (keep (fn [[id molecules]] (when (connected-to? molecules steps) id))) routes)))))

(defn attach-draft-to [{:keys [base steps] :as draft} scheme]
  (let [arrow (first (:arrows (current-step draft)))
        ordered (suggestions/sequence-order (into (get-in base [:schemes scheme]) steps))]
    (assoc draft :scheme scheme :steps ordered :active (get (indexes-by-arrow ordered) arrow 0))))

(defn attach-inferred [{:keys [base scheme steps] :as draft} & [{:keys [join-open?]}]]
  (let [complete? (every? mappable? steps)]
    (if (and (nil? scheme) (seq steps) (or complete? join-open?))
      (let [routes (matching-routes base steps)
            [id molecules] (first routes)]
        (cond
          (empty? routes) draft
          ;; The missing end may help identify which route this arrow belongs to.
          (next routes)
          (cond-> draft complete?
            (assoc :attachment-warning "Several schemes share a participant."
                   :candidate-schemes (mapv first routes)))
          (not (connected-to? molecules steps))
          (assoc draft :attachment-warning "Some new steps are disconnected. Enter saves a separate scheme.")
          :else
          (assoc (attach-draft-to draft id)
                 :suggestion "New steps join the existing scheme. Enter applies the scheme.")))
      draft)))

(defn- open-arrow-step [document id]
  (when-let [{:keys [steps active] :as link} (reactions/unlinkable-step document id)]
    (let [step (steps active)]
      (when (and (= [id] (:arrows step)) (not (mappable? step)))
        (assoc link :step step)))))

(defn linkable-arrow? [document id]
  (let [arrow (get-in document [:objects id])]
    (and (suggestions/reaction-span arrow) (empty? (:anchors arrow))
         (or (nil? (reactions/linked-step document id)) (some? (open-arrow-step document id))))))

(defn linkable-end? [document id end]
  (let [arrow (get-in document [:objects id])
        role (get (reactions/endpoint-roles arrow) ({:from 0 :to 1} end))
        step (:step (open-arrow-step document id))]
    (and role (linkable-arrow? document id) (empty? (get step role)))))

(defn partial-reaction? [document id]
  (m/step-participants? (:step (open-arrow-step document id))))

(defn open-participant-end [document id]
  (when (partial-reaction? document id)
    (let [arrow (get-in document [:objects id])]
      (some (fn [[end role]]
              (when (linkable-end? document id end)
                {:end end :side (if (= :reactants role) :reactant :product)}))
            (map vector [:from :to] (reactions/endpoint-roles arrow))))))

(defn direct-link-context [document]
  (let [boxes (geometry/participant-boxes document)]
    {:boxes boxes :unit (:bond-length (drawing/style document {}))
     :reading (delay (suggestions/direct-context document boxes))
     :conditions (delay (geometry/new-arrow-condition-context document boxes))}))

(defn preview-direct-link [document {component-boxes :boxes :keys [reading conditions]} id arrow tail head
                           & [{:keys [previous snap-angle?]}]]
  (let [partial? (not (and tail head))
        participants (into (vec (mapcat #(get previous %) m/reaction-molecule-roles)) (keep identity) [tail head])
        boxes (geometry/with-participant-boxes document component-boxes participants)
        clearance {:carried-objects (when previous (geometry/carried-condition-objects document id))
                   :obstacle-boxes component-boxes}
        link (cond
               (and tail head (some tail head)) {:error "Choose a different participant at each arrow end"}
               partial?
               (geometry/fit-open-reaction-arrow document boxes arrow tail head snap-angle? clearance)
               :else
               (geometry/arrow-between document boxes tail head arrow [(:from arrow) (:to arrow)] clearance))
        groups (select-keys boxes (remove component-boxes (map set participants)))
        reading (update @reading :entries suggestions/grouped-entries groups)
        roles (suggestions/direct-roles reading id (reactions/endpoint-roles arrow) (:arrow link) tail head previous)
        participants (for [[kind role] [[:reactant :reactants] [:product :products]]
                           atoms (get roles role)]
                       {:kind kind :item atoms :box (boxes (set atoms))})
        separators (for [id (:pluses roles)]
                     {:kind :separator :item id :box (get-in reading [:plus-boxes id])})
        nearby (when (and (:arrow link) tail head)
                 (geometry/new-arrow-conditions document @conditions (:arrow link) roles id))
        highlights (for [{:keys [role entry box]} nearby]
                     {:kind role :item (or (:object entry) (:atoms entry)) :box box})]
    (assoc link :partial? partial?
           :roles (reduce (fn [result {:keys [role entry]}] (update result role (fnil conj []) entry)) roles nearby)
           :highlights (into (vec participants) (concat separators highlights)))))

(defn preview-existing-link [document {component-boxes :boxes :as context} id tail head & [destination]]
  (let [original (get-in document [:objects id])
        {step :step scheme :scheme} (open-arrow-step document id)
        roles (reactions/endpoint-roles original)
        scope (get-in document [:schemes (or destination scheme)])
        chosen (mapv #(reactions/participant-for-pick document % scope) [tail head])
        existing-boxes (geometry/step-participant-boxes document step component-boxes)
        assigned (when step (geometry/end-molecules existing-boxes step original))
        [tail head :as ends] (mapv (fn [index pick] (or pick (get assigned index))) [0 1] chosen)
        boxes (geometry/with-participant-boxes document existing-boxes (remove nil? ends))
        new-ends (keep (fn [[role atoms]] (when (and atoms (empty? (get step role))) atoms))
                       (map vector roles chosen))]
    (cond
      (not (linkable-arrow? document id)) {:error "Choose a free reaction arrow or one with an unassigned end"}
      (not-every? boxes (remove nil? ends)) {:error "Choose a molecule at the arrow end"}
      (not (seq new-ends)) {:error "Choose a molecule for an unassigned end"}
      (some (fn [[role pick]] (and pick (seq (get step role)) (not ((reactions/molecule-sets step role) pick))))
            (map vector roles chosen)) {:error "That end already has an assigned molecule"}
      (and tail head (some tail head)) {:error "Choose a different molecule at each arrow end"}
      (some #(some % (m/step-atoms step)) (when step new-ends))
      {:error "Choose a molecule without another role in this step"}
      :else
      (let [points (geometry/participant-endpoints boxes original ends)
            arrow (m/fit-arrow-ends original points)
            {:keys [arrow error] :as link} (preview-direct-link document context id arrow tail head {:previous step})]
        (if error
          link
          (let [updated (geometry/update-arrow document id arrow true)
                carried (for [side m/reaction-condition-roles {:keys [object atoms]} (get step side)]
                          {:kind side :item (or object atoms)
                           :box (drawing/bounds updated atoms (when object [object]))})]
            (-> link
                (assoc :document updated :partial? (not (mappable? (merge step (:roles link)))))
                (update :highlights into carried))))))))

(defn- bridge-schemes [document step previous-scheme original-steps]
  (when (mappable? step)
    (let [schemes (cond-> (:schemes document)
                    (and previous-scheme (not (next original-steps))) (dissoc previous-scheme))
          matches (fn [role]
                    (let [molecules (reactions/molecule-sets step role)]
                      (keep (fn [[id entries]]
                              (when (some molecules (route-molecules entries)) id))
                            schemes)))
          [[source other-source] [target other-target]] (map matches m/reaction-molecule-roles)]
      (when (and source target (not= source target) (not (or other-source other-target))
                 (or (not (next original-steps)) (#{source target} previous-scheme))
                 (not-any? (set (mapcat :arrows (schemes source))) (mapcat :arrows (schemes target))))
        [source target]))))

(defn- merge-bridged-schemes [document id step [source target]]
  (let [existing (fn [scheme]
                   (remove #(some #{id} (:arrows %)) (get-in document [:schemes scheme])))]
    (reactions/apply-draft document source (concat (existing source) [step] (existing target)))))

(defn draft-merge-schemes [{:keys [base scheme steps]}]
  (let [[step & more] steps
        [arrow & other-arrows] (:arrows step)]
    (when (and (nil? scheme) (empty? more) arrow (empty? other-arrows)
               (nil? (reactions/linked-step base arrow)))
      (bridge-schemes base step nil nil))))

(defn merge-draft-schemes [document {:keys [steps]} merge-schemes]
  (let [step (first steps)]
    (merge-bridged-schemes document (first (:arrows step)) step merge-schemes)))

(defn apply-direct-link [document id {:keys [arrow roles] positioned :document} & [destination]]
  (let [{previous-scheme :scheme previous :step original-steps :steps active :active} (open-arrow-step document id)
        document (or positioned (assoc-in document [:objects id] arrow))
        step (-> previous (reactions/assign-step-roles roles) (assoc :arrows [id]) reactions/normalize-step)
        step (cond-> step (reactions/participant-arrow document step) (assoc :follow-participants? true))
        bridge (when (or (nil? destination) (= :merge destination))
                 (bridge-schemes document step previous-scheme original-steps))
        {:keys [scheme steps attachment-warning candidate-schemes error] :as draft}
        (cond
          (= :merge destination)
          (when-not bridge {:error "Each end of the step must identify a different reaction scheme"})

          (and destination (not= destination previous-scheme))
          (let [existing (get-in document [:schemes destination])]
            (cond
              (next original-steps) {:error "The arrow already belongs to another multi-step scheme"}
              (not (some (participants step) (route-molecules existing)))
              {:error "The step must share a drawn molecule with the chosen scheme"}
              :else {:scheme destination :steps (suggestions/sequence-order (conj existing step))}))

          (or destination (next original-steps))
          {:scheme previous-scheme :steps (assoc original-steps active step)}

          :else (attach-inferred {:base (update document :schemes dissoc previous-scheme) :steps [step] :active 0}
                                 {:join-open? true}))]
    (cond
      error draft
      (= :merge destination) {:document (merge-bridged-schemes document id step bridge)}
      :else {:document (reactions/apply-draft document (or scheme previous-scheme) steps)
             :joined? (and scheme (not= scheme previous-scheme))
             :attachment-warning attachment-warning :candidate-schemes candidate-schemes
             :merge-schemes bridge})))

(defn map-steps [{:keys [base steps] :as draft} eligible?]
  (assoc draft :steps
         (mapv (fn [index step]
                 (if (and (eligible? step) (mappable? step))
                   (try (mapping/fill-step base step)
                        (catch :default error
                          (throw (ex-info (str "Step " (inc index) " · " (.-message error)) {:step index}))))
                   step))
               (range) steps)))

(defn suggest-all-maps [{:keys [steps] :as draft}]
  (if (some mappable? steps)
    (try
      (let [updated (map-steps draft (constantly true))
            added (reduce + (map (fn [before after]
                                   (- (count (reactions/mapped-pairs after)) (count (reactions/mapped-pairs before))))
                                 steps (:steps updated)))]
        (-> updated (choose-role :atom-map)
            (assoc :suggestion (case added
                                 0 "No new matches in the scheme."
                                 1 "Review 1 new pair across the scheme."
                                 (str "Review " added " new pairs across the scheme.")))))
      (catch :default error (assoc draft :error (.-message error))))
    (assoc draft :error "Link reactants and products before suggesting atom maps")))

(defn suggest-maps [{:keys [base active] :as draft}]
  (let [step (current-step draft)
        [left right] (reactions/atom-roles step)
        draft (choose-role draft :atom-map)]
    (if (and (seq left) (seq right))
      (try
        (let [updated (mapping/fill-step base step)
              total (count (reactions/mapped-pairs updated))
              added (- total (count (reactions/mapped-pairs step)))
              summary (if (pos? added) (str "Review " added " suggested " (if (= added 1) "pair." "pairs.")) "No new matches.")
              remaining (str " Unmapped atoms · " (- (count left) total) " in reactants, " (- (count right) total) " in products.")]
          (assoc-in (assoc draft :suggestion (str summary remaining))
                    [:steps active] updated))
        (catch :default error (assoc draft :error (.-message error))))
      (assoc draft :error "Link reactants and products before suggesting atom maps"))))

(defn remove-map [draft pair]
  (if (some #{pair} (some-> (current-step draft) reactions/mapped-pairs))
    (-> draft (update-step reactions/remove-pair pair) (dissoc :map-start :error :suggestion))
    draft))

(defn atom-side [step atom]
  (let [[left right] (reactions/atom-roles step)]
    (cond (left atom) :reactants (right atom) :products)))

(defn preview-map [{:keys [base] :as draft} from to]
  (let [step (current-step draft)
        source (atom-side step from)
        destination (atom-side step to)]
    (when (and source to)
      (let [[a b :as pair] (if (= :reactants source) [from to] [to from])
            pairs (reactions/mapped-pairs step)
            element #(get-in base [:nodes % :elem] :C)]
        (cond
          (or (nil? destination) (= source destination))
          {:action :blocked :error "Choose an atom on the other side of the step"}
          (some #{pair} pairs) {:action :remove :pair pair :replaced [pair]}
          (not= (element from) (element to)) {:action :blocked :error "Map atoms of the same element"}
          :else (let [replaced (filterv (fn [[left right]] (or (= left a) (= right b))) pairs)]
                  {:action (if (seq replaced) :replace :add) :pair pair :replaced replaced}))))))

(defn apply-map [draft {:keys [error pair]}]
  (cond
    error (assoc draft :error error)
    pair (-> draft (update-step reactions/manual-pair pair)
             (dissoc :map-start :error :suggestion :attachment-warning))
    :else draft))

(defn map-pick-preview [{:keys [map-start] :as draft} atom]
  (when (not= atom map-start)
    (let [step (current-step draft)
          side (atom-side step atom)]
      (if (and side (or (nil? map-start) (= side (atom-side step map-start))))
        {:action :source :target atom :side side}
        (when-let [preview (preview-map draft map-start atom)]
          (assoc preview :target atom))))))

(defn cancel-map-pick [draft]
  (dissoc draft :map-start :error))

(defn pick-map [{:keys [map-start] :as draft} atom]
  (let [step (current-step draft)
        side (atom-side step atom)]
    (cond
      (nil? side) (assoc draft :error "Choose an atom in a reactant or product")
      (= atom map-start) (cancel-map-pick draft)
      (or (nil? map-start) (= side (atom-side step map-start))) (assoc draft :map-start atom)
      :else (apply-map draft (preview-map draft map-start atom)))))

(defn- pick-role [{:keys [base role active steps] :as draft} [kind id]]
  (let [object (when (= kind :objects) (get-in (preview-artwork draft) [:objects id]))
        atom (case kind :nodes id :bonds (first (m/ends (get-in base [:bonds id]))) nil)
        arrow? (and object (reactions/step-arrow? base id))
        arrow-step (when (and arrow? (step-picking-roles role)) (get (indexes-by-arrow steps) id))
        draft (dissoc draft :error :suggestion :attachment-warning)]
    (case role
      :new-step
      (if arrow? (add-step draft id) (assoc draft :error "Click a reaction arrow"))
      (:reactants :products :above :below)
      (let [participant? (#{:reactants :products} role)
            existing? (and object (some #(= id (:object %)) (get (current-step draft) role)))]
        (cond
          atom (if participant? (update-step draft toggle-molecule base role atom)
                   (update-step draft toggle-condition base role [:nodes atom]))
          ;; Let the user remove an existing link to imported artwork.
          (and (not participant?) (or existing? (reactions/condition-object? object)))
          (update-step draft toggle-condition base role [:objects id])
          (some? arrow-step) (choose-step draft arrow-step)
          :else (assoc draft :error (if participant? "Click an exposed reactant or product molecule"
                                       "Click a caption or molecule"))))
      :pluses
      (cond
        (reactions/plus-sign? object) (update-step draft toggle-plus id)
        (some? arrow-step) (choose-step draft arrow-step)
        :else (assoc draft :error "Click a plus sign"))
      :arrows
      (let [owner (get (indexes-by-arrow steps) id)
            linked (reactions/linked-step base id)
            original (get (:steps linked) (:active linked))
            step (current-step draft)]
        (cond
          (not arrow?) (assoc draft :error "Click a reaction arrow")
          (or (and owner (not= owner active)) (and original (not= (:id original) (:id step))))
          (assoc draft :error "Use Add step to bring in a linked arrow")
          (and (= owner active) (= 1 (count (:arrows step)))) (assoc draft :error "Each step needs an arrow")
          :else (update-step draft update :arrows toggle-entry #{id} id)))
      :atom-map
      (cond
        (= :nodes kind) (pick-map draft id)
        (some? arrow-step) (choose-step draft arrow-step)
        :else (assoc draft :error "Click the atom itself"))
      draft)))

(defn- fragment-step-at [{:keys [steps]} [kind id]]
  (when (= :objects kind) (get (indexes-by-arrow steps) id)))

(defn pick [{:keys [role active fragment-edit] :as draft} item]
  (if fragment-edit
    (if-let [index (fragment-step-at draft item)]
      (if (= index active) draft (choose-step draft index))
      (pick-fragment draft item))
    (let [next (pick-role draft item)
          before (current-step draft)]
      (if (and (#{:reactants :products} role) (= active (:active next))
               (not= (get before role) (get (current-step next) role)))
        (update-step next (partial reconcile-separators (preview-artwork draft) before))
        next))))

(defn- assignment-preview [role current updated]
  (let [before (get current role)
        after (get updated role)
        opposite (opposite-role role)]
    (if-let [entry (first (remove (set after) before))]
      {:action :remove :slot role :entry entry}
      (when-let [entry (first (remove (set before) after))]
        {:action (if (not= (get current opposite) (get updated opposite)) :move :add)
         :slot role :entry entry}))))

(defn- fragment-preview [{:keys [role active fragment-edit] :as draft} [_ id :as item]]
  (if-let [index (fragment-step-at draft item)]
    (when (not= index active) {:action :step :index index :slot :arrows :entry id})
    (when-let [{:keys [atoms entry error]} (fragment-target draft item)]
      {:action (cond error :blocked
                     (= :split (:mode fragment-edit)) :split-participant
                     (some #{atoms} (:picked fragment-edit)) :unpick-fragment
                     :else :pick-fragment)
       :slot role :entry entry :message error})))

(defn- assignment-role-preview [{:keys [role base steps active scheme] :as draft} [kind id :as item]]
  (let [arrow-role? (#{:arrows :new-step} role)]
    (when (and item (if arrow-role?
                      (and (= kind :objects) (reactions/step-arrow? base id))
                      (or (member-roles role) (= kind :objects))))
      (let [updated (pick-role draft item)
            arrow-preview (fn [action] {:action action :entry id :slot :arrows :index (:active updated)})]
        (cond
          (and arrow-role? (:error updated))
          (assoc (arrow-preview :blocked) :message (:error updated))

          (= role :new-step)
          (arrow-preview (cond
                           (and (nil? scheme) (:scheme updated)) :open-scheme
                           (= (count steps) (count (:steps updated))) :step
                           :else :new-step))

          (not= active (:active updated)) (arrow-preview :step)
          (or (member-roles role) (#{:arrows :pluses} role))
          (assignment-preview role (current-step draft) (current-step updated)))))))

(defn role-preview [draft item]
  (if (:fragment-edit draft) (fragment-preview draft item) (assignment-role-preview draft item)))

(defn enclosed-role-picks
  "Find whole participants and captions to assign from left to right."
  [{:keys [role] :as draft} enclosed]
  (let [document (or (:layout-preview draft) (preview-artwork draft))
        step (current-step draft)
        conditions? (#{:above :below} role)
        atoms-of (if conditions? :atoms identity)
        selected (into #{} (mapcat atoms-of) (get step role))
        opposite (into {} (for [entry (get step (opposite-role role))
                                :let [atoms (set (atoms-of entry))]
                                atom atoms]
                            [atom atoms]))
        atoms (into #{} (keep (fn [[kind id]] (when (= :nodes kind) id))) enclosed)
        participants (into #{} (map #(or (some opposite %) %))
                           (filter #(every? atoms %) (m/components document)))
        molecules (for [ids participants :when (and (every? atoms ids) (not-any? selected ids))]
                    [:nodes (apply min ids)])
        captions (when conditions?
                   (let [assigned (into #{} (keep :object) (get step role))]
                     (for [[kind id :as item] enclosed
                           :when (and (= :objects kind) (not (assigned id))
                                      (reactions/condition-object? (get-in document [:objects id])))]
                       item)))]
    (sort-by (fn [[kind id]] [(get-in document [kind id :pos]) id]) (concat molecules captions))))

(defn active-bond-review [{:keys [bond-review active]}]
  (get-in bond-review [:results active]))

(defn reviewed-centres [{:keys [base bond-review]}]
  (let [centres (for [{:keys [kind bonds]} (mapcat :changes (vals (:results bond-review)))
                      :let [centre ({:formed :made-or-broken :broken :made-or-broken :order-changed :order-changed} kind)]
                      :when centre
                      id bonds
                      :let [bond (get-in base [:bonds id])]
                      :when (and bond (nil? (:reaction-center bond)))]
                  [id centre])]
    (reduce (fn [marks [id centre]]
              (let [earlier (get marks id centre)]
                (assoc marks id (if (= earlier centre) centre :made-or-changed))))
            {} centres)))

(defn validation-error [{:keys [base steps]}]
  (let [originals (into {} (map (juxt :id identity)) (mapcat val (:schemes base)))]
    (first (keep-indexed (fn [index step]
                           (when (not= step (get originals (:id step)))
                             (when-let [error (reactions/authored-step-error base step)]
                               (str "Step " (inc index) " · " error)))) steps))))

(defn copy-drawing [{:keys [steps scheme layout-preview layout-items layout-error] :as draft} scope]
  (let [steps (if (= :route scope) steps (when-let [step (current-step draft)] [step]))]
    (when-let [error (or layout-error (validation-error draft)
                         (when (empty? steps) "Choose a reaction step to copy"))]
      (throw (ex-info error {})))
    (let [artwork (or layout-preview (preview-artwork draft))
          [document id] (reactions/save-scheme artwork scheme steps)
          selection (or (when (= :route scope) layout-items) (reactions/scoped-items document steps))]
      (m/copy-document (update document :schemes select-keys [id]) selection))))

(defn toggle-layout [draft]
  (update draft :layout? not))

(def ^:private draft-content-keys
  [:scheme :steps :caption-artwork :reversed-arrows :direction-preview :layout?])

(def ^:private draft-history-keys (conj draft-content-keys :active :role))

(defn record-change [before after]
  ;; Switching roles or steps is navigation. Store it only as context for an actual edit.
  (if (= (select-keys before draft-content-keys) (select-keys after draft-content-keys))
    after
    (let [present (select-keys before draft-history-keys)
          edits (:edit-history before (history/create present))]
      (assoc after :edit-history (history/commit (assoc edits :present present)
                                                 (select-keys after draft-history-keys))))))

(defn undo-available? [draft]
  (or (:map-start draft) (:fragment-edit draft) (seq (get-in draft [:edit-history :past]))))

(defn redo-available? [draft] (seq (get-in draft [:edit-history :future])))

(defn- restore-edit [{:keys [edit-history] :as draft} move]
  (when edit-history
    (let [{:keys [present] :as edited} (move edit-history)]
      (when-not (identical? edited edit-history)
        (-> (apply dissoc draft draft-history-keys)
            (dissoc :map-start :fragment-edit :error :suggestion :attachment-warning :bond-review)
            (merge present)
            (assoc :edit-history edited))))))

(defn undo [draft]
  (cond
    (:fragment-edit draft) (cancel-fragment-edit draft)
    (:map-start draft) (cancel-map-pick draft)
    :else (or (restore-edit draft history/undo) draft)))

(defn redo [draft] (or (restore-edit draft history/redo) draft))

(defn change [draft f & args]
  (let [next (apply f (dissoc draft :copy-feedback) args)
        steps-changed? (not= (:steps draft) (:steps next))
        review-stale? (case (get-in draft [:bond-review :scope])
                        :scheme steps-changed?
                        :step (or (not= (:active draft) (:active next))
                                  (not= (current-step draft) (current-step next)))
                        false)
        next (cond-> next review-stale? (dissoc :bond-review))]
    (if (and (= (:layout? draft) (:layout? next)) (not steps-changed?)
             (identical? (:caption-artwork draft) (:caption-artwork next))
             (= (:reversed-arrows draft) (:reversed-arrows next)))
      next
      (let [next (dissoc next :layout-preview :layout-items :layout-error :layout-offset)]
        (if (:layout? next)
          (try (let [{:keys [document items offset]} (layout/preview-reaction (preview-artwork next) (:steps next) (:scheme next))]
                 (assoc next :layout-preview document :layout-items items :layout-offset offset))
               (catch :default error (assoc next :layout-error (.-message error))))
          next)))))
