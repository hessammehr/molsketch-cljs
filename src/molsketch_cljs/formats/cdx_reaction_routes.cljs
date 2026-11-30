(ns molsketch-cljs.formats.cdx-reaction-routes
  "Recover authoring routes after a native save rewrites the reaction tables."
  (:require [clojure.set :as set]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-geometry :as geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/reaction-route/1/")

(def ^:private roles
  (vec (concat m/reaction-molecule-roles m/reaction-object-roles
               m/reaction-condition-roles m/reaction-map-roles)))

(defn- coordinates [document id]
  (when-let [{:keys [from to pos center]} (or (get-in document [:nodes id]) (get-in document [:objects id]))]
    (let [points (cond (and from to) [from to] pos [pos] center [center])]
      (when points (into [] cat points)))))

(defn- print-tag [entry]
  (str tag-prefix (js/JSON.stringify (clj->js entry))))

(defn- step-items [step]
  (concat (m/step-atoms step) (m/step-objects step)))

(defn tags
  "Record item positions and neighbours, then save each step's route, rank and ordered role lists."
  [document]
  (let [schemes (:schemes (m/retain-schemes document))
        steps (mapcat val schemes)
        arrows (mapcat :arrows steps)
        items (into (sorted-set) (mapcat #(concat (step-items %) (get-in % [:detached-participant :atoms]))) steps)
        positions (mapv #(coordinates document %) items)]
    (when (and (seq steps) (every? seq positions) (apply distinct? arrows) (every? (comp seq :arrows) steps))
      (concat (map (fn [id position]
                     (let [rounded (mapv #(js/Math.round (* 1000 %)) position)
                           neighbours (when (get-in document [:nodes id]) (sort (m/neighbours document id)))]
                       [id (print-tag [0 id rounded (vec neighbours)])]))
                   items positions)
              (for [[scheme route] (sort-by key schemes)
                    [rank {:keys [arrows detached-participant] :as step}] (map-indexed vector route)]
                [(first arrows)
                 (print-tag
                  (cond-> [1 (count steps) scheme rank
                           (mapv (fn [role]
                                   (let [entries (or (get step role) [])]
                                     (if (some #{role} m/reaction-condition-roles)
                                       (mapv #(or (:object %) (:atoms %)) entries)
                                       entries)))
                                 roles)]
                    detached-participant
                    (conj [(.indexOf m/reaction-molecule-roles (:role detached-participant))
                           (:atoms detached-participant)])))])))))

(defn decode [value]
  (when (re-matches #"\[[0-9.,eE+\-\[\]]+\]" value)
    (try (js->clj (js/JSON.parse value)) (catch :default _ nil))))

(defn- offset [recorded current]
  (when (and (= (count recorded) (count current)) (seq current) (every? js/Number.isFinite recorded))
    (let [deltas (mapv #(- %1 (/ %2 1000)) current recorded)
          dx (first deltas)
          dy (second deltas)]
      (when (and dy (every? #(<= (abs %) 0.015)
                            (map - deltas (cycle [dx dy]))))
        [dx dy]))))

(defn- recorded-step [ids [total scheme rank lists detached]]
  (let [ids-in (fn [values] (mapv ids values))
        conditions (fn [entries] (mapv #(if (vector? %) {:atoms (ids-in %)} {:object (ids %)}) entries))
        entries (concat (map (partial mapv ids-in) (take 2 lists))
                        (map ids-in (take 2 (drop 2 lists)))
                        (map conditions (take 2 (drop 4 lists)))
                        (map (partial mapv ids-in) (drop 6 lists)))
        step (zipmap roles entries)
        [side atoms] (when (vector? detached) detached)
        role (when (#{0 1} side) (get m/reaction-molecule-roles side))
        detached-atoms (when (vector? atoms) (ids-in atoms))
        step (cond-> step
               (and role (seq detached-atoms) (every? some? detached-atoms))
               (assoc :detached-participant {:role role :atoms detached-atoms}))]
    (when (and (every? #(and (integer? %) (<= 0 %)) [total scheme rank])
               (= (count roles) (count lists))
               (every? vector? lists)
               (seq (:arrows step))
               (m/step-assigned? step)
               (every? some? (step-items step)))
      {:total total :scheme scheme :rank rank :step step})))

(defn- resolve-items [document marks]
  (let [records (group-by (comp first second) (distinct marks))
        items (mapv first (vals records))
        ids (into {} (map (fn [[current [old]]] [old current])) items)]
    (when (and (every? #(= 1 (count %)) (vals records)) (apply distinct? (vals ids)))
      {:ids ids
       :shifts (into {}
                     (keep (fn [[current [_ position neighbours]]]
                             (when (and (vector? position)
                                        (or (not (get-in document [:nodes current]))
                                            (and (vector? neighbours)
                                                 (= (set (map ids neighbours)) (m/neighbours document current)))))
                               (when-let [shift (offset position (coordinates document current))]
                                 [current shift]))))
                     items)})))

(defn- merge-scope [scopes items]
  (let [{joined true separate false} (group-by #(boolean (some items %)) scopes)]
    (conj (vec separate) (into items cat joined))))

(defn- same-shift? [shifts reference items]
  (and reference
       (every? (fn [id]
                 (when-let [shift (shifts id)]
                   (every? #(<= (abs %) 0.015) (map - shift reference))))
               items)))

(defn- intact-witnesses [document models marks]
  (let [marks (group-by (comp first second) marks)
        {:keys [ids shifts]} (resolve-items document (map #(update % 1 subvec 1) (marks 0)))
        recorded (when ids
                   (try
                     (mapv (fn [[owner data]]
                             (when-let [entry (recorded-step ids (subvec data 1))]
                               (when (= owner (first (get-in entry [:step :arrows]))) entry)))
                           (distinct (marks 1)))
                     (catch :default _ nil)))
        groups (group-by :scheme recorded)]
    (when (and (seq recorded) (every? some? recorded)
               (every? #(= (count recorded) (:total %)) recorded)
               (apply distinct? (mapcat (comp :arrows :step) recorded))
               (every? (fn [entries] (= (range (count entries)) (sort (map :rank entries)))) (vals groups)))
      ;; An edit invalidates related routes, including routes linked by a new native step.
      ;; Independent schemes can still use their own evidence from the original drawing.
      (let [route-items #(into #{} (mapcat step-items) %)
            saved (map #(route-items (map :step %)) (vals groups))
            scopes (reduce merge-scope [] (concat saved (map route-items (vals models))))
            owners (into {} (for [[scope items] (map-indexed vector scopes) id items] [id scope]))
            by-scope (group-by #(owners (first (get-in % [:step :arrows]))) recorded)]
        (vec (for [entries (vals by-scope)
                   :let [items (route-items (map :step entries))
                         reference (shifts (first items))]
                   :when (same-shift? shifts reference items)
                   {:keys [step] :as entry} entries]
               (if (same-shift? shifts reference (get-in step [:detached-participant :atoms]))
                 (update entry :step (partial m/retain-detached-participant document))
                 (update entry :step dissoc :detached-participant))))))))

(defn- matches-participants? [component-of step]
  (let [molecules (concat (mapcat step m/reaction-molecule-roles)
                          (keep :atoms (mapcat step m/reaction-condition-roles)))]
    (every? (fn [ids]
              (let [members (set ids)]
                (every? #(set/subset? (component-of %) members) ids)))
            molecules)))

(defn- adjacent-shafts?
  ([document left right] (adjacent-shafts? document left right 0.02))
  ([document left right span-tolerance]
   (let [{:keys [from to] :as original} (get-in document [:objects left])
         updated (get-in document [:objects right])
         gap (* 0.65 (get-in document [:style :bond-length]))]
     (and (not= left right) (= :arrow (:kind original) (:kind updated))
          from to (:from updated) (:to updated)
          (not-any? #(some % [:arc :control :control2 :beziers]) [original updated])
          (= (:arrow-type original :normal) (:arrow-type updated :normal))
          (< (v/distance from (:from updated)) gap)
          (< (v/distance (v/displacement from to) (v/displacement (:from updated) (:to updated)))
             span-tolerance)))))

(defn parallel-step-arrows?
  "Warn about nearby straight shafts that are visually parallel and equal in length."
  [document]
  (let [linked (into #{} (mapcat :arrows) (mapcat val (:schemes (m/retain-schemes document))))
        arrows (into [] (keep (fn [[id object]] (when (= :arrow (:kind object)) id))) (:objects document))
        tolerance (max 0.02 (/ (get-in document [:style :line-width]) 2))]
    (some (fn [id] (some #(adjacent-shafts? document id % tolerance) arrows)) linked)))

(defn- adjacent-step? [document saved native]
  (and (= 1 (count (:arrows saved)) (count (:arrows native)))
       (adjacent-shafts? document (first (:arrows saved)) (first (:arrows native)))
       (every? (fn [role]
                 (let [recorded (reactions/molecule-sets saved role)
                       assigned (reactions/molecule-sets native role)]
                   (and (= (empty? recorded) (empty? assigned))
                        (set/subset? assigned recorded))))
               m/reaction-molecule-roles)))

(defn- substituted-shafts [document recorded native known keyed]
  ;; ChemDraw sometimes assigns the same participants to a neighbouring parallel arrow.
  (let [unrecorded (remove #(some known (:arrows %)) native)
        missing (remove #(keyed (:arrows %)) (map :step recorded))
        candidates (keep (fn [saved]
                           (let [[candidate & others] (filter #(adjacent-step? document saved %) unrecorded)]
                             (when (and candidate (empty? others)) (:id candidate))))
                         missing)]
    (into #{} (keep (fn [[id count]] (when (= count 1) id))) (frequencies candidates))))

(defn- steps-replaced-by-free-arrows [recorded keyed free-steps]
  ;; A native save can point a step at an explicitly unlinked arrow elsewhere on the
  ;; page. Match the unchanged participants and surviving conditions to one saved step.
  (let [missing (remove #(keyed (:arrows %)) (map :step recorded))
        matches (for [saved missing
                      :when (and (= 1 (count (:arrows saved))) (m/step-participants? saved))
                      native free-steps
                      :when (and (= 1 (count (:arrows native)))
                                 (every? #(= (reactions/molecule-sets saved %)
                                             (reactions/molecule-sets native %)) m/reaction-molecule-roles)
                                 (every? #(set/subset? (set (native %)) (set (saved %)))
                                         (cons :pluses m/reaction-condition-roles)))]
                  [(:arrows saved) (:id native)])
        saved-uses (frequencies (map first matches))
        native-uses (frequencies (map second matches))]
    (into #{} (keep (fn [[arrows id]]
                      (when (= 1 (saved-uses arrows) (native-uses id)) arrows))) matches)))

(defn- simple-step? [step]
  (and (= 1 (count (:arrows step)))
       (not-any? seq (map step (concat [:pluses] m/reaction-condition-roles m/reaction-map-roles)))))

(defn- collapsed-parallel-steps [document recorded keyed]
  (let [saved (map :step recorded)
        simple (filter simple-step? saved)]
    ;; ChemDraw can collapse parallel steps with one side specified and supply
    ;; the other side from an adjacent route. Require both changes as evidence.
    (into #{} cat
          (for [[present absent] [[:reactants :products] [:products :reactants]]
                :let [partial (filter #(and (empty? (% absent)) (seq (% present))) simple)
                      missing (remove #(keyed (:arrows %)) partial)
                      available (into #{} (mapcat #(reactions/molecule-sets % present)) saved)]
                step partial
                :let [[native & others] (keyed (:arrows step))
                      molecules (reactions/molecule-sets step present)
                      added (reactions/molecule-sets native absent)]
                :when (and native (empty? others) (simple-step? native) (seq added)
                           (= molecules (reactions/molecule-sets native present)) (set/subset? added available))
                lost missing
                :when (and (= molecules (reactions/molecule-sets lost present))
                           (adjacent-shafts? document (first (:arrows step)) (first (:arrows lost))))]
            [(:arrows step) (:arrows lost)]))))

(defn- collapsed-annotation-steps [document recorded keyed]
  (let [steps (filter #(= 1 (count (:arrows %))) (map :step recorded))
        {reactions true annotations false} (group-by #(boolean (m/step-participants? %)) steps)
        assignments (remove #{:arrows} roles)
        conditions (set m/reaction-condition-roles)
        ;; ChemDraw may merge a reaction and caption-only step onto either shaft.
        ;; When it moves the reaction to the caption's shaft, CDX may also omit the caption link.
        matches (for [annotation annotations reaction reactions
                      :let [a (:arrows annotation) b (:arrows reaction)
                            [native & others] (concat (keyed a) (keyed b))
                            on-caption? (= a (:arrows native))]
                      :when (and native (empty? others)
                                 (adjacent-shafts? document (first a) (first b))
                                 (every? (fn [role]
                                           (let [saved (into (set (reaction role)) (annotation role))
                                                 actual (set (native role))]
                                             (if (and on-caption? (conditions role))
                                               (set/subset? actual saved)
                                               (= actual saved))))
                                         assignments))]
                  [a b])
        uses (frequencies (mapcat identity matches))]
    (into #{} cat (filter #(every? (fn [arrows] (= 1 (uses arrows))) %) matches))))

(defn- insert-condition [step [role rank entry]]
  (update step role (fn [entries]
                      (let [slot (min rank (count entries))]
                        (into (conj (subvec entries 0 slot) entry) (subvec entries slot))))))

(defn- restore-reagents [models keyed records]
  (let [steps (mapcat val models)
        assigned (into #{} (mapcat :atoms) (mapcat #(mapcat % m/reaction-condition-roles) steps))
        repairs (into {}
                      (keep (fn [{saved :step}]
                              (let [[native & others] (keyed (:arrows saved))]
                                (when (and native (empty? others)
                                           (every? #(= (reactions/molecule-sets saved %)
                                                       (reactions/molecule-sets native %)) m/reaction-molecule-roles))
                                  (let [participants (into #{} cat (mapcat native m/reaction-molecule-roles))
                                        entries (for [role m/reaction-condition-roles
                                                      [rank {:keys [atoms] :as entry}] (map-indexed vector (saved role))
                                                      :when (and (seq atoms) (not-any? assigned atoms)
                                                                 (not-any? participants atoms))]
                                                  [role rank entry])]
                                    (when (seq entries) [(:id native) entries]))))))
                      records)]
    (when (seq repairs)
      (let [repair-step (fn [step] (reduce insert-condition step (repairs (:id step))))]
        {:repair-step repair-step
         :restored-reagent-atoms (into #{} (mapcat (fn [[_ _ entry]] (:atoms entry))) (mapcat val repairs))}))))

(defn- collapsed-route-participants [document keyed recorded]
  (let [collapsed (keep (fn [{:keys [scheme step]}]
                          (let [[native & others] (keyed (:arrows step))]
                            (when (and native (empty? others) (reactions/grouped-participants? document step))
                              (let [members (m/expand-selection document #{[:objects (first (:arrows step))]})
                                    atoms (m/selection-nodes document members)
                                    side (some (fn [[role opposite]]
                                                 (when (and (= [atoms] (mapv set (native role)))
                                                            (not-any? atoms (mapcat identity (native opposite))))
                                                   role))
                                               [[:reactants :products] [:products :reactants]])]
                                (when (and side (not= (reactions/atom-roles native) (reactions/atom-roles step)))
                                  {:scope [scheme atoms] :side side :arrows (:arrows step)})))))
                        recorded)]
    ;; A native table can use the entire artwork group as a product on
    ;; one shaft and as a reactant on the next. Confirm both sides of the
    ;; collapse before replacing an individual step's native assignments.
    (into {}
          (for [[[_ atoms] steps] (group-by :scope collapsed)
                :when (= #{:reactants :products} (set (map :side steps)))
                {:keys [arrows]} steps]
            [arrows atoms]))))

(defn- grouped-repair [document saved native unassigned collapsed-route]
  (let [participants (apply set/union (reactions/atom-roles saved))
        collapsed? #(let [atoms (set (:atoms %))]
                      (or (= participants atoms) (= collapsed-route atoms)))
        conditions (mapcat native m/reaction-condition-roles)
        added (set/difference (apply set/union (reactions/atom-roles native)) (or collapsed-route participants))]
    ;; A native re-save can treat both molecules in the arrow's group as one reagent.
    (when (and (not= (reactions/atom-roles native) (reactions/atom-roles saved))
               (reactions/grouped-participants? document saved)
               (or collapsed-route (some collapsed? conditions))
               (empty? (:pluses native))
               (empty? (reactions/mapped-pairs native))
               (every? @unassigned added))
      (merge native saved
             (into {} (map (fn [role] [role (filterv (complement collapsed?) (native role))]))
                   m/reaction-condition-roles)))))

(defn- grouped-repairs [document keyed recorded unassigned]
  (let [collapsed (collapsed-route-participants document keyed recorded)]
    (into {} (keep (fn [{saved :step}]
                     (let [[native & others] (keyed (:arrows saved))]
                       (when (and native (empty? others))
                         (when-let [repaired (grouped-repair document saved native unassigned (collapsed (:arrows saved)))]
                           [(:id native) repaired])))))
          recorded)))

(defn- off-shaft? [document {:keys [from to]} points]
  (let [[dx dy] (v/normalize (v/displacement from to) 1)
        offsets (map #(v/inner-product [(- dy) dx] (v/displacement from %)) points)
        margin (* 2 (get-in document [:style :bond-length]))]
    (or (every? #(< margin %) offsets) (every? #(> (- margin) %) offsets))))

(defn- distant-from-open-tip? [document {:keys [from to] :as arrow} role atoms]
  (let [[tail-role] (reactions/endpoint-roles arrow)
        [x y :as tip] (if (= role tail-role) from to)
        points (mapv #(get-in document [:nodes % :pos]) atoms)
        [left top right bottom] (v/points-box points)
        nearest [(max left (min x right)) (max top (min y bottom))]
        length (get-in document [:style :bond-length])]
    (and (> (v/distance tip nearest) (* 6 length))
         (off-shaft? document arrow points))))

(defn- repair-open-ends [document recorded keyed following]
  ;; An unchanged draft can acquire a distant participant off the shaft on a native save.
  ;; A nearby or aligned addition, or an explicitly mapped addition, remains a native edit.
  (into {} (for [{saved :step} recorded
                 :let [id (reactions/participant-arrow document saved)]
                 :when (contains? following id)
                 :let [[native & others] (keyed (:arrows saved))]
                 :when (and native (empty? others) (empty? (reactions/mapped-pairs native))
                            (= (:pluses saved) (:pluses native)))
                 missing m/reaction-molecule-roles
                 :let [occupied (first (remove #{missing} m/reaction-molecule-roles))
                       additions (native missing)]
                 :when (and (empty? (saved missing)) (seq additions) (seq (saved occupied))
                            (= (reactions/molecule-sets saved occupied) (reactions/molecule-sets native occupied))
                            (every? #(distant-from-open-tip? document (get-in document [:objects id]) missing %) additions))]
             [(:id native) (assoc native missing [])])))

(defn- keep-detached-participants [document recorded keyed component-of]
  ;; A native save can infer the connection again from the picture. Recover
  ;; only the explicitly detached molecule while its original geometry agrees.
  (into {} (for [{saved :step} recorded
                 :let [{:keys [role atoms] :as detached} (:detached-participant saved)
                       [native & others] (keyed (:arrows saved))]
                 :when (and detached native (empty? others) (empty? (reactions/mapped-pairs native))
                            (= (:pluses saved) (:pluses native))
                            (matches-participants? component-of {role [atoms]}))
                 :let [occupied (first (remove #{role} m/reaction-molecule-roles))
                       added (set (mapcat identity (native role)))
                       reopened (m/retain-detached-participant document
                                  (assoc native role [] :detached-participant detached))]
                 :when (and (= (reactions/molecule-sets saved occupied) (reactions/molecule-sets native occupied))
                            (or (empty? added) (= added (set atoms)))
                            (:detached-participant reopened))]
             [(:id native) reopened])))

(defn- repair-condition-only-steps [document models recorded keyed unassigned]
  (let [claims (frequencies (mapcat (comp set m/step-atoms) (mapcat val models)))
        unattached? (fn [atoms] (every? #(and (= 1 (claims %)) (@unassigned %)) atoms))
        inferred? (fn [{:keys [atoms]}] (and (seq atoms) (unattached? atoms)))]
    (into {} (for [{saved :step} recorded
                   :let [id (reactions/condition-only-arrow document saved)
                         [native & others] (keyed (:arrows saved))
                         participants (when native (mapcat native m/reaction-molecule-roles))]
                   ;; An off-shaft assignment plus changed role lists can be a native guess.
                   ;; Require unchanged, unassigned artwork and the original condition roles.
                   :when (and id native (empty? others) (seq participants)
                              (empty? (reactions/mapped-pairs native)) (= (:pluses saved) (:pluses native))
                              (every? #(off-shaft? document (get-in document [:objects id])
                                                   (map (fn [atom] (get-in document [:nodes atom :pos])) %)) participants)
                              (every? unattached? participants))
                   :let [conditions (into {} (map (fn [role] [role (filterv (complement inferred?) (native role))]))
                                          m/reaction-condition-roles)]
                   :when (= conditions (select-keys saved m/reaction-condition-roles))]
               [(:id native) (merge native conditions (select-keys saved m/reaction-molecule-roles))]))))

(defn- condition-sides [step]
  (into {} (for [role m/reaction-condition-roles entry (step role)] [entry role])))

(defn- reclassified-conditions? [document arrow native moved current]
  (let [conditions (mapv (fn [[{:keys [object atoms] :as entry}]]
                           {:entry entry :box (drawing/bounds document atoms (when object [object]))})
                         moved)
        authored (into {} moved)]
    (if (some arrow [:arc :beziers :control :control2])
      ;; ChemDraw can classify unchanged conditions against the chord.
      (let [curved (into {} (map (juxt :entry :role))
                         (geometry/new-arrow-conditions document {:conditions conditions} arrow native))
            chord (geometry/chord-condition-sides document arrow conditions)]
        (and (= authored curved) (= (select-keys current (keys authored)) chord)))
      (let [[dx dy] (v/displacement (:from arrow) (:to arrow))]
        ;; On a down-pointing vertical shaft ChemDraw calls the left side below.
        (and (< (abs dx) 0.015) (pos? dy)
             (let [vertical (assoc-in arrow [:to 0] (first (:from arrow)))]
               (= authored (geometry/chord-condition-sides document vertical conditions))))))))

(defn- repair-condition-sides [document recorded keyed]
  (letfn [(repair [{saved :step}]
            (let [[id :as arrows] (:arrows saved)
                  [native & others] (keyed arrows)
                  arrow (get-in document [:objects id])]
              (when (and native (empty? others) (= 1 (count arrows)) (:from arrow) (:to arrow)
                         (every? #(= (reactions/molecule-sets saved %) (reactions/molecule-sets native %))
                                 m/reaction-molecule-roles))
                (let [authored (condition-sides saved)
                      current (condition-sides native)
                      moved (remove (fn [[entry side]] (= side (current entry))) authored)]
                  (when (and (seq moved) (= (set (keys authored)) (set (keys current)))
                             (reclassified-conditions? document arrow native moved current))
                    [(:id native) (merge native (select-keys saved m/reaction-condition-roles))])))))]
    (into {} (keep repair) recorded)))

(defn- restore-unclaimed-conditions [native saved claims]
  (reduce insert-condition native
          (for [role m/reaction-condition-roles
                [index {:keys [object atoms] :as entry}] (map-indexed vector (saved role))
                :when (if object (not (contains? claims [:objects object]))
                        (not-any? #(contains? claims [:nodes %]) atoms))]
            [role index entry])))

(defn- repair-partial-shaft-sets [recorded models free-steps]
  (let [steps (mapcat val models)
        occupied (into #{} (mapcat :arrows) (concat steps free-steps))
        claims (into #{} (mapcat reactions/step-item-claims) (concat steps free-steps))]
    (into {}
          (keep (fn [{saved :step}]
                  (when (next (:arrows saved))
                    (let [arrows (set (:arrows saved))
                          [match & others] (filter #(and (seq (:arrows %)) (every? arrows (:arrows %))) steps)
                          missing (remove (set (:arrows match)) (:arrows saved))]
                      ;; A native save can keep only one shaft and drop its shared
                      ;; condition. Trust the witnessed artwork and unchanged roles.
                      (when (and match (empty? others) (seq missing) (not-any? occupied missing)
                                 (every? #(= (reactions/molecule-sets saved %) (reactions/molecule-sets match %))
                                         m/reaction-molecule-roles))
                        [(:id match) (restore-unclaimed-conditions (assoc match :arrows (:arrows saved)) saved claims)])))))
          recorded)))

(defn restore [document models marks unassigned free-steps & [following]]
  (let [recorded (intact-witnesses document models marks)
        component-of (when (seq recorded)
                       (into {} (for [component (m/components document) atom component] [atom component])))
        intact? (every? #(matches-participants? component-of (:step %)) recorded)
        shaft-repairs (when (and intact? (some (comp next :arrows :step) recorded))
                        (repair-partial-shaft-sets recorded models free-steps))
        models (if (seq shaft-repairs)
                 (update-vals models #(mapv (fn [step] (get shaft-repairs (:id step) step)) %))
                 models)
        groups (group-by :scheme recorded)
        saved (mapv (comp :arrows :step) recorded)
        known (set (mapcat identity saved))
        native-steps (mapcat val models)
        native (filterv #(some known (:arrows %)) native-steps)
        keyed (group-by :arrows native)
        damaged? (not= (frequencies saved) (frequencies (map :arrows native)))
        duplicated? (some #(next %) (vals keyed))
        ;; ChemDraw drops the entire step table for arrows with only conditions.
        missing (remove keyed saved)
        annotated (into #{} (keep (fn [{:keys [step]}]
                                    (when-not (m/step-participants? step) (:arrows step)))) recorded)
        annotation-loss? (and (seq missing) (every? annotated missing))]
    ;; Keep native role and atom-map edits whenever the original arrow owners can be matched.
    (when (and (or annotation-loss? (seq models) (seq free-steps)) (seq recorded)
               (every? #(every? known (:arrows %)) native))
      (let [substituted (when damaged?
                          (substituted-shafts document recorded (concat native-steps free-steps) known keyed))
            collapsed (when damaged?
                        (into (into (collapsed-parallel-steps document recorded keyed)
                                    (collapsed-annotation-steps document recorded keyed))
                              (steps-replaced-by-free-arrows recorded keyed free-steps)))
            restore-all? (or duplicated? (seq substituted))
            native-routes (->> (vals models) (map #(mapv :arrows %)) (filter #(some (partial some known) %)) set)
            saved-routes (into #{} (map (fn [entries] (mapv (comp :arrows :step) (sort-by :rank entries)))) (vals groups))
            grouped (when (and intact? (seq (:groups document)))
                      (grouped-repairs document keyed recorded unassigned))
            open-ends (when (and intact? (seq following)) (repair-open-ends document recorded keyed following))
            role-repairs (merge grouped open-ends)
            annotations (when intact? (repair-condition-only-steps document models recorded keyed unassigned))
            detached (when intact? (keep-detached-participants document recorded keyed component-of))
            condition-rows (when (and intact? (not damaged?)) (repair-condition-sides document recorded keyed))
            repairs (merge role-repairs annotations detached condition-rows)
            apply-repair (fn [step] (get repairs (:id step) step))
            models (if (seq repairs) (update-vals models #(mapv apply-repair %)) models)
            keyed (if (seq repairs) (update-vals keyed #(mapv apply-repair %)) keyed)
            {:keys [repair-step restored-reagent-atoms]} (when (and intact? (not damaged?))
                                                          (restore-reagents models keyed recorded))]
        (cond
          (and intact? (or damaged? (not= saved-routes native-routes))
               (or (not damaged?) restore-all? (seq collapsed) annotation-loss?))
          (let [occupied (into (or substituted #{}) (map :id) native)
                remaining (into {} (keep (fn [[scheme steps]]
                                           (when-let [steps (not-empty (filterv #(not (occupied (:id %))) steps))]
                                             [scheme steps]))) models)
                fresh (volatile! (m/next-id (assoc document :schemes models)))
                recovered (if (and (seq collapsed) (not (or restore-all? annotation-loss?)))
                            (filter #(let [arrows (get-in % [:step :arrows])]
                                       (or (keyed arrows) (collapsed arrows) (annotated arrows))) recorded)
                            recorded)
                routes (into {} (for [[_ entries] (sort-by key (group-by :scheme recovered))]
                                  [(vswap! fresh inc)
                                   (mapv (fn [{:keys [step]}]
                                           (let [arrows (:arrows step)
                                                 [match & others] (keyed arrows)]
                                             (if (and match (not restore-all?) (not (contains? collapsed arrows)))
                                               (if repair-step (repair-step match) match)
                                               (assoc (merge (when (empty? others) match) step)
                                                      :id (if (and match (empty? others)) (:id match) (vswap! fresh inc))))))
                                         (sort-by :rank entries))]))]
            {:schemes (merge remaining routes)
             :restored-arrows (into #{} (mapcat (comp :arrows :step)) recovered)
             :restored-condition-sides? (boolean (seq condition-rows))
             :restored-reagent-atoms restored-reagent-atoms
             :retired-steps (set/difference occupied (into #{} (map :id) (mapcat val routes)))})

          (or repair-step (seq repairs) (seq shaft-repairs))
          {:schemes (if repair-step (update-vals models #(mapv repair-step %)) models)
           :restored-arrows (into #{} (mapcat :arrows) (concat (vals role-repairs) (vals shaft-repairs)))
           :restored-condition-sides? (boolean (seq condition-rows))
           :restored-reagent-atoms restored-reagent-atoms})))))
