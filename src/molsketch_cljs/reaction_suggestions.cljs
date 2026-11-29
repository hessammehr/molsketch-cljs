(ns molsketch-cljs.reaction-suggestions
  "Read provisional reaction roles from arrow-relative drawing geometry."
  (:require [clojure.set :as set]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-geometry :as geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(defn reaction-span [{:keys [from to] :as arrow}]
  (when (reactions/reaction-shaft? arrow)
    {:endpoints [from to] :roles (reactions/endpoint-roles arrow)}))

(defn shaft [{:keys [anchors control control2 arc beziers] :as arrow}]
  (when-not (or (seq anchors) control control2 arc (seq beziers))
    (reaction-span arrow)))

(defn- curve-span [{:keys [anchors] :as arrow}]
  (when (and (empty? anchors) (nil? (shaft arrow)))
    (reaction-span arrow)))

(defn- positioned [entry [left top right bottom :as box]]
  (assoc entry :point (v/box-center box) :outline [[left top] [right top] [left bottom] [right bottom]]))

(defn position [document items entry]
  (positioned entry (arrange/bounds document items)))

(defn artwork [document scope]
  (let [nodes (m/selection-nodes document scope)]
    (concat
     (for [component (m/components document) :when (some nodes component)
           :let [atoms (vec (sort component))]]
       (position document (into #{} (map #(vector :nodes %)) atoms) {:kind :molecule :atoms atoms}))
     (for [[kind id :as item] (sort scope) :when (= kind :objects)
           :let [{:keys [kind] :as object} (get-in document [:objects id])]
           :when (or (= kind :text) (= kind :plus))]
       (position document #{item} {:kind (if (reactions/plus-sign? object) :plus :caption) :object id})))))

(defn coordinates [[from to]]
  (let [[x y :as axis] (v/normalize (v/displacement from to) 1)
        project (fn [basis point] (v/inner-product basis (v/displacement from point)))]
    [(partial project axis) (partial project [(- y) x]) (v/distance from to)]))

(defn projected [entry along across]
  (let [edges (map along (:outline entry))]
    (assoc entry :along (along (:point entry)) :across (across (:point entry))
           :low (apply min edges) :high (apply max edges))))

(defn side-entries [entries end direction unit]
  (->> entries
       (keep (fn [{:keys [kind along across low high] :as entry}]
               (let [center (* direction (- along end))
                     near (max 0 (* direction (- (if (pos? direction) low high) end)))
                     far (* direction (- (if (pos? direction) high low) end))]
                 (when (and (#{:molecule :plus :arrow} kind) (pos? center)
                            (<= (abs across) (* 1.15 unit)))
                   (assoc entry :center center :near near :far far
                          :cost (+ near (* 1.5 (abs across))))))))
       (sort-by (juxt :center :kind #(or (:atoms %) [(:object %)])))))

(defn read-side [entries unit separated?]
  (let [[first-entry & more] entries
        close? (fn [a b]
                 (let [gap (- (:near b) (:far a))]
                   (and (<= gap (* 3 unit)) (or (not separated?) (>= gap 0)))))
        competing? (fn [a entries]
                     (some #(<= (- (:cost %) (:cost a)) (* 0.55 unit))
                           (take-while #(= :molecule (:kind %)) entries)))]
    (when (and (= :molecule (:kind first-entry)) (<= (:near first-entry) (* 6 unit))
               (not (competing? first-entry more)))
      (loop [molecules [first-entry] pluses [] entries more]
        (let [[between [plus next & remaining]] (split-with #(= :molecule (:kind %)) entries)]
          (if (and (= :plus (:kind plus)) (close? (peek molecules) plus))
            (when (and (empty? between) (= :molecule (:kind next))
                       (close? plus next) (not (competing? next remaining)))
              (recur (conj molecules next) (conj pluses (:object plus)) remaining))
            {:molecules molecules :pluses pluses}))))))

(defn- read-arrow [step shafts entries unit & [separated?]]
  (when-let [{:keys [endpoints roles]} (some shafts (:arrows step))]
    (let [[along across length] (coordinates endpoints)
          [tail-role head-role] roles
          above-side (reactions/above-side (apply v/displacement endpoints))
          barriers (for [[id {[from to] :endpoints}] (sort-by key shafts)
                         :when (and (not (some #{id} (:arrows step)))
                                    (every? #(<= (abs (across %)) (* 1.3 unit)) [from to]))]
                     {:kind :arrow :object id :point (v/scale (v/translate from to) 0.5) :outline [from to]})
          entries (mapv #(projected % along across) (concat entries barriers))]
      {tail-role (read-side (side-entries entries 0 -1 unit) unit separated?)
       head-role (read-side (side-entries entries length 1 unit) unit separated?)
       :tail-role tail-role
       :above-side above-side
       :conditions (filter (fn [{:keys [kind along across]}]
                             (and (#{:caption :molecule} kind) (< 0 along length)
                                  (<= (* 0.45 unit) (abs across) (* 4.5 unit)))) entries)})))

(defn- arrow-shafts [document]
  (into {} (keep (fn [[id object]] (when-let [endpoints (shaft object)] [id endpoints]))) (:objects document)))

(defn curves-between-molecules [document scope arrows]
  (let [spans (keep (fn [id]
                      (when-let [span (curve-span (get-in document [:objects id]))] [id span]))
                    arrows)]
    (when (seq spans)
      (let [entries (vec (artwork document scope))
            shafts (arrow-shafts document)
            unit (:bond-length (drawing/style document {}))]
        (keep (fn [[id span]]
                (let [reading (read-arrow {:arrows [id]} (assoc shafts id span) entries unit)
                      ends (map #(first (get-in reading [% :molecules])) m/reaction-molecule-roles)]
                  ;; A lasso also catches mechanism and decorative curves. Require two nearby ends.
                  (when (and (every? #(and % (<= (:near %) (* 3 unit))) ends)
                             (apply not= (map :atoms ends)))
                    id)))
              spans)))))

(defn- molecule-entry [[atoms box]]
  (positioned {:kind :molecule :atoms (vec (sort atoms))} box))

(defn direct-context [document participant-boxes]
  (let [pluses (into {} (keep (fn [[id object]]
                                (when (reactions/plus-sign? object) [id (drawing/bounds document [] [id])])))
                    (:objects document))]
    {:unit (:bond-length (drawing/style document {})) :shafts (arrow-shafts document) :plus-boxes pluses
     :entries (into (mapv molecule-entry participant-boxes)
                    (map (fn [[id box]] (positioned {:kind :plus :object id} box)))
                    pluses)}))

(defn grouped-entries [entries groups]
  (if-let [members (seq (keys groups))]
    (into (filterv (fn [{:keys [atoms]}]
                     (not (and (seq atoms) (some #(every? % atoms) members))))
                   entries)
          (map molecule-entry) groups)
    entries))

(defn direct-roles [{:keys [shafts entries unit plus-boxes]} id roles fitted tail head & [previous]]
  ;; A clear lane can extend an explicit pick. It cannot replace the picked molecule.
  (let [reading (when (and (seq plus-boxes) fitted)
                  (read-arrow {:arrows [id]} (assoc shafts id (reaction-span fitted)) entries unit true))
        sides (for [[role atoms] (map vector roles [tail head])
                    :when (seq atoms)
                    :let [chosen (vec (sort atoms))
                          {:keys [molecules pluses]} (get reading role)]]
                (cond
                  (seq (get previous role)) [role (get previous role) []]
                  (= chosen (:atoms (first molecules)))
                  (let [ordered (if (= (first roles) role) reverse identity)]
                    [role (vec (ordered (map :atoms molecules))) (ordered pluses)])
                  :else [role [chosen] []]))]
    (reduce (fn [roles [role atoms pluses]] (-> roles (assoc role atoms) (update :pluses into pluses)))
            {:pluses (vec (:pluses previous))} sides)))

(defn separator-context [document boxes]
  (let [{:keys [entries] :as context} (direct-context document boxes)
        steps (mapcat val (:schemes document))
        uses (frequencies (mapcat :arrows steps))]
    (assoc (dissoc context :entries)
           :claimed (into #{} (mapcat m/step-atoms) steps)
           :steps (vec (for [[scheme steps] (:schemes document)
                             [index step] (map-indexed vector steps)
                             :let [arrow (reactions/single-participant-arrow document step)
                                   span (some-> (get-in document [:objects arrow]) reaction-span)]
                             :when (and span (= 1 (uses arrow)))
                             :let [step-boxes (geometry/step-participant-boxes document step boxes)
                                   groups (select-keys step-boxes (remove boxes (keys step-boxes)))]]
                         {:path [:schemes scheme index] :arrow arrow :step step :span span
                          :boxes step-boxes :entries (grouped-entries entries groups)})))))

(defn separator-link [{:keys [claimed steps plus-boxes unit shafts]} id box]
  (let [sign (positioned {:kind :plus :object id} box)
        [target other]
        (take 2
              (for [{:keys [path arrow step span boxes entries]} steps
                    ;; A linked bend leaves the participant lane between its endpoints intact.
                    :let [entries (cond->> entries (contains? plus-boxes id) (filterv #(not= id (:object %))))
                          reading (read-arrow step (assoc shafts arrow span) (conj entries sign) unit true)]
                    role m/reaction-molecule-roles
                    :let [{:keys [molecules pluses]} (get reading role)
                          prior (into #{} (map set) (step role))
                          drawn (mapv :atoms molecules)
                          additional (remove (comp prior set) drawn)
                          index (first (keep-indexed #(when (= id %2) %1) pluses))]
                    :when (and (some? index)
                               (= #{id} (set/difference (set pluses) (set (:pluses step))))
                               (set/subset? prior (into #{} (map set) drawn))
                               (<= (count additional) 1)
                               (not-any? claimed (first additional)))]
                {:path path :arrow arrow :role role :molecule (first additional)
                 :box (boxes (set (first additional)))
                 :gap (mapv (comp boxes set) (subvec drawn index (+ index 2)))}))]
    (when-not other target)))

(defn fit-separator [document id point mark box link]
  (if link
    (let [center (apply geometry/gap-center (:gap link))
          offset (if center (v/displacement (v/box-center box) center) [0 0])
          placed (update mark :pos v/translate offset)
          ink (geometry/separator-paint-regions document placed (v/offset-box box offset))
          moving (get-in document [:objects id])
          obstacles (drawing/foreground-artwork-contact document
                     (cons {:box (v/segment-box [point point] 0)} ink)
                     #(not (identical? moving %)))]
      (if (seq obstacles)
        {:mark placed :obstacles obstacles :error "Foreground artwork covers this reaction gap"}
        {:mark placed :link link}))
    {:mark mark}))

(defn plus-placement [document id mark context]
  (let [box (into [] cat (drawing/plus-corners mark))
        link (when context (separator-link context id box))]
    (fit-separator document id (:pos mark) mark box link)))

(defn attach-separator [document id mark {:keys [path role molecule] :as link}]
  (cond-> (assoc-in document [:objects id] mark)
    link (update-in (conj path :pluses) (fnil conj []) id)
    molecule (update-in (conj path role) conj molecule)))

(defn closest [distance unit matches]
  (let [[a b] (sort-by distance matches)]
    (when (and a (or (nil? b) (> (- (distance b) (distance a)) (* 0.55 unit)))) a)))

(defn participant-owners [readings unit]
  (into {}
        (for [[key claims] (group-by (juxt :role :atoms)
                                      (for [[index reading] (map-indexed vector readings)
                                            role m/reaction-molecule-roles
                                            entry (get-in reading [role :molecules])]
                                        (assoc entry :index index :role role)))]
          [key (:index (closest :cost unit claims))])))

(defn- entry-value [{:keys [atoms object]}]
  (if atoms {:atoms atoms} {:object object}))

(defn condition-owners [readings unit participants]
  (->> (for [[index {:keys [conditions above-side]}] (map-indexed vector readings)
             {:keys [entry across role distance] :as condition} conditions
             :let [value (or entry (entry-value condition))]
             :when (not (participants (:atoms value)))]
         (assoc condition :index index :value value :distance (or distance (abs across))
                :role (or role (if (pos? (* across above-side)) :above :below))))
       (group-by :value) vals (keep (partial closest :distance unit)) (group-by :index)))

(defn- selected-curve-spans [document steps]
  (into {} (keep (fn [{[id & other] :arrows}]
                   (when (and id (nil? other))
                     (when-let [span (curve-span (get-in document [:objects id]))] [id span]))))
        steps))

(defn- curve-condition-context [document entries]
  (let [scope (into #{} (map entry-value) entries)]
    (update (geometry/new-arrow-condition-context document (geometry/participant-boxes document))
            :conditions #(filter (comp scope :entry) %))))

(defn- read-step [document shafts curves entries unit context step]
  (let [id (first (:arrows step))]
    (if-let [span (curves id)]
      (let [reading (read-arrow step (assoc shafts id span) entries unit)
            roles (update-vals (select-keys reading m/reaction-molecule-roles) #(mapv :atoms (:molecules %)))]
        ;; Participant lanes follow the chord. Conditions follow the actual shaft.
        (assoc reading :conditions (geometry/new-arrow-conditions document @context (get-in document [:objects id]) roles id)))
      (read-arrow step shafts entries unit))))

(defn- proposed-roles [owners conditions index step reading]
  (let [missing (filterv #(empty? (get step %)) m/reaction-molecule-roles)
        assigned-atoms (set (m/step-atoms step))
        sides (for [role missing
                    :let [{:keys [molecules pluses]} (get reading role)
                          atoms (mapv :atoms molecules)]
                    :when (and (seq atoms) (every? #(= index (owners [role %])) atoms)
                               (not-any? assigned-atoms (mapcat identity atoms)))]
                [role (if (= role (:tail-role reading)) (vec (reverse atoms)) atoms) pluses])]
    (when (and (seq missing) (= (count missing) (count sides)))
      (let [roles (reduce (fn [result [role atoms pluses]]
                            (-> result (assoc role atoms) (update :pluses into pluses)))
                          {:pluses (vec (:pluses step))} sides)
            roles (update roles :pluses #(into [] (distinct) %))]
        ;; On an open step, suggest only the missing end and its separators.
        (if (m/step-participants? step)
          roles
          (reduce (fn [result {:keys [role value]}] (update result role conj value))
                  (assoc roles :above [] :below [])
                  (sort-by (juxt :along (fn [{:keys [value]}] (or (:atoms value) [(:object value)])))
                           (conditions index))))))))

(defn propose [document scope steps]
  (let [scope (m/expand-selection document scope)
        unit (:bond-length (drawing/style document {}))
        shafts (arrow-shafts document)
        entries (artwork document scope)
        curves (selected-curve-spans document steps)
        context (delay (curve-condition-context document entries))
        readings (mapv (partial read-step document shafts curves entries unit context) steps)
        owners (participant-owners readings unit)
        conditions (condition-owners readings unit (into #{} (map second) (keys owners)))]
    (mapv (partial proposed-roles owners conditions) (range) steps readings)))

(defn sequence-order [steps]
  (let [needs (mapv #(reactions/molecule-sets % :reactants) steps)
        makes (mapv #(reactions/molecule-sets % :products) steps)
        existing (keep-indexed #(when (:id %2) %1) steps)
        old (set existing)
        previous (zipmap (rest existing) existing)
        ;; Keep the order of authored steps even when it differs from chemical order.
        dependencies (fn [index remaining]
                       (or (remaining (previous index))
                           (some #(and (not= index %) (not (and (old index) (old %)))
                                       (seq (set/intersection (needs index) (makes %))))
                                 remaining)))]
    (loop [remaining (set (range (count steps))) ordered []]
      (if-let [ready (first (remove #(dependencies % remaining) (sort remaining)))]
        (recur (disj remaining ready) (conj ordered (steps ready)))
        (if (empty? remaining) ordered steps)))))
