(ns molsketch-cljs.model
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

;; Coordinates and drawing dimensions are points, as in the reference CDX.
(def reference-style
  {:bond-length 14.3984375 :line-width 0.907073974609375 :bold-width 2
   :bond-spacing 0.18 :margin 1.6015625 :hash-spacing 1.92755126953125
   :font "Helvetica" :font-size 10 :color "#000000"})

;; New artwork follows the supplied reference, independently of native presets.
(def default-style reference-style)

(defn relative-spacing? [value]
  ;; The native field stores tenths of a percent in a signed 16-bit integer.
  (and (number? value) (<= 0 value 32.767)))

(defn inherit-style [defaults overrides]
  (let [overrides (into {} (remove (comp nil? val)) overrides)
        relative? (relative-spacing? (:bond-spacing overrides))
        overrides (cond-> overrides (not relative?) (dissoc :bond-spacing))]
    (cond-> (merge defaults overrides)
      (and relative? (not (:bond-spacing-abs overrides))) (dissoc :bond-spacing-abs))))

(def drawing-colours
  [["Carbon" "#181919"] ["Vermilion" "#E54438"] ["Leaf" "#21773F"] ["Cobalt" "#355CAB"]
   ["Teal" "#3B7E88"] ["Gold" "#A86B00"] ["Plum" "#784F86"] ["Slate" "#536876"]])

(def blank {:nodes {} :bonds {} :objects {} :style default-style})

(defonce ^:private next-ids (js/WeakMap.))

(defn next-id [document]
  (if-not document 1
    (or (.get next-ids document)
        (let [id (inc (reduce max 0
                              (concat (keys (:nodes document)) (keys (:bonds document))
                                      (keys (:objects document)) (keys (:groups document)) (keys (:schemes document))
                                      (map :id (mapcat val (:schemes document))) [(:last-id document 0)])))]
          (.set next-ids document id)
          id))))

(defn- append-item [document kind item]
  (let [id (next-id document)
        result (assoc-in document [kind id] item)]
    ;; A fresh ID is the only addition. The previous drawing still has its own next ID.
    (.set next-ids result (inc id))
    [result id]))

(defn ends [bond]
  (or (:ends bond) (vec (sort (:nodes bond)))))

(defn reversed-wedge? [bond] (contains? #{:wedge-end :hash-end :hollow-end} (:display bond)))

(def opposite-wedge-end
  {:wedge :wedge-end :wedge-end :wedge
   :hash :hash-end :hash-end :hash
   :hollow :hollow-end :hollow-end :hollow})

(def opposite-wedge-face
  {:wedge :hash :hash :wedge :wedge-end :hash-end :hash-end :wedge-end
   :hollow :hash :hollow-end :hash-end})

(defn wedged-atom [bond]
  (when (= 1 (:order bond 1))
    (case (:display bond)
      (:wedge :hash :hollow) (first (ends bond))
      (:wedge-end :hash-end :hollow-end) (second (ends bond))
      nil)))

(defn crossed-double? [bond]
  (and (= 2 (:order bond)) (= :wavy (:display bond))))

(defn positionable-double? [bond]
  (and (= 2 (:order bond)) (not (crossed-double? bond))))

(defn bond-end-index [bond id]
  (first (keep-indexed (fn [index end] (when (= end id) index)) (ends bond))))

(defn bond-port [bond id]
  (when-some [index (bond-end-index bond id)]
    (get (:abbreviation-ports bond) index)))

(defn set-bond-port [bond id port]
  (let [ports (assoc (:abbreviation-ports bond [nil nil]) (bond-end-index bond id) port)]
    (if (some some? ports) (assoc bond :abbreviation-ports ports) (dissoc bond :abbreviation-ports))))

(defn plain-single-bond? [bond]
  (and (nil? (:query-order bond)) (= 1 (:order bond 1)) (#{:solid :bold} (:display bond :solid))))

(defn dative-bond? [bond]
  (contains? #{:dative :dative-end} (:display bond)))

(defn dative-ends [bond]
  (let [[a b] (ends bond)]
    (if (= :dative-end (:display bond)) [b a] [a b])))

(defn bond-valence [bond atom]
  (if (and (dative-bond? bond) (= atom (first (dative-ends bond))))
    0
    (:order bond 1)))

(defn- check-dative-order [bond]
  (when (and (dative-bond? bond) (not= 1 (:order bond 1)))
    (throw (ex-info "A coordinate bond has order one" {}))))

(defn abbreviation-port-point
  "Convert a coordinate in a multi-ended fragment's local frame into drawing coordinates."
  [{:keys [pos abbreviation-axis]} [x y]]
  (let [[dx dy] (v/displacement pos abbreviation-axis)]
    (v/translate pos [(- (* x dx) (* y dy)) (+ (* x dy) (* y dx))])))

(defn reflect-bond [bond]
  (let [display (opposite-wedge-face (:display bond))]
    (cond-> bond
      display (assoc :display display)
      (some? (:double-side bond)) (update :double-side -))))

(defonce ^:private incident-cache (js/WeakMap.))

(defn- bond-incidence [bonds]
  ;; Coordinate and view changes reuse the same immutable bond map.
  (or (.get incident-cache bonds)
      (let [index (reduce (fn [index bond]
                            (reduce #(update %1 %2 (fnil conj []) bond) index (set (:nodes bond))))
                          {} (vals bonds))]
        (.set incident-cache bonds index)
        index)))

(defn incident-bonds [document id]
  (when-let [bonds (:bonds document)]
    (get (bond-incidence bonds) id)))

(defn tetrahedral-order [document id]
  (let [{:keys [tetrahedral-order hydrogen-count] :as node} (get-in document [:nodes id])]
    (when (and (= 4 (count tetrahedral-order))
               (not (some node [:abbreviation :generic-nickname :element-list :attachment-point])))
      (let [ids (remove #{0} tetrahedral-order)
            bonds (map (:bonds document) ids)]
        (when (and (<= 3 (count ids) 4) (= 4 (count (distinct tetrahedral-order)))
                   (= (count ids) (count (incident-bonds document id)))
                   (or (nil? hydrogen-count) (= hydrogen-count (- 4 (count ids))))
                   (every? #(and % ((:nodes %) id) (= 1 (:order % 1))
                                 (not (dative-bond? %)) (not= :wavy (:display %))
                                 (not= id (wedged-atom %))) bonds))
          tetrahedral-order)))))

(defn retain-tetrahedral-orders
  ([document] (retain-tetrahedral-orders document (keys (:nodes document))))
  ([document ids]
   (reduce (fn [doc id]
             (if (and (get-in doc [:nodes id :tetrahedral-order]) (nil? (tetrahedral-order doc id)))
               (update-in doc [:nodes id] #(assoc (dissoc % :tetrahedral-order) :clear-source-stereo? true))
               doc)) document ids)))

(defn neighbours [document id]
  (into #{} (comp (mapcat :nodes) (remove #{id})) (incident-bonds document id)))

(defn ring-path [document a b]
  (let [adjacent #(disj (neighbours document %) (cond (= % a) b (= % b) a :else -1))]
    (loop [queue [[a]] seen #{a}]
      (when-let [path (first queue)]
        (let [id (peek path)]
          (if (= id b) path
            (let [next (remove seen (adjacent id))]
              (recur (into (subvec queue 1) (map #(conj path %) next)) (into seen next)))))))))

(defn component [document start]
  (loop [todo [start] visited #{}]
    (if-let [id (peek todo)]
      (if (visited id)
        (recur (pop todo) visited)
        (recur (into (pop todo) (neighbours document id)) (conj visited id)))
      visited)))

(defn components [document]
  (second
   (reduce (fn [[seen result :as state] id]
             (if (seen id) state
               (let [ids (component document id)]
                 [(into seen ids) (conj result ids)])))
           [#{} []] (sort (keys (:nodes document))))))

(defn drawing-record [document]
  (cond-> {:name (:name document) :properties (:properties document)
           :mol-chiral (:mol-chiral document 0) :nodes (set (keys (:nodes document)))}
    (:mol-version document) (assoc :mol-version (:mol-version document))
    (:mol-scale document) (assoc :mol-scale (:mol-scale document))))

(defn rescale-mol-units
  "Keep file units constant when normalizing the drawing's point scale on import."
  [document factor]
  (let [rescale #(cond-> % (:mol-scale %) (update :mol-scale * factor))]
    (cond-> (rescale document)
      (seq (:records document)) (update :records #(mapv rescale %)))))

(defn drawing-records [document]
  (if (contains? document :records)
    (:records document)
    ;; A single CTfile can supply its record directly from document metadata.
    (when (or (:mol-version document) (map? (:properties document)))
      [(drawing-record document)])))

(defn records-for-nodes [document ids]
  (into [] (keep (fn [record]
                   (let [included (set/intersection ids (:nodes record))]
                     (when (seq included) (assoc record :nodes included)))))
        (drawing-records document)))

(defn component-chiral-flag [document ids]
  (let [records (filter #(some ids (:nodes %)) (drawing-records document))]
    (if (seq records)
      (if (every? #(= 1 (:mol-chiral %)) records) 1 0)
      (:mol-chiral document 0))))

(defn stereo-groups [document]
  (reduce-kv (fn [groups id node]
               (if-let [group (:stereo-group node)]
                 (update groups group (fnil conj #{}) id)
                 groups))
             {} (:nodes document)))

(defn stereo-group-label [[kind number]]
  (case kind :absolute "abs" :or (str "or" number) :and (str "&" number) nil))

(defn correlated-stereo-groups [document]
  (keep (fn [[[kind] ids]] (when (#{:and :or} kind) ids)) (stereo-groups document)))

(defn coalesce-components [components memberships]
  (reduce (fn [parts nodes]
            (let [{joined true separate false} (group-by #(boolean (some nodes %)) parts)]
              (cond-> (vec separate) (seq joined) (conj (reduce set/union joined)))))
          components memberships))

(defn all-items [document]
  (into #{} (for [kind [:nodes :bonds :objects] id (keys (kind document))] [kind id])))

(defn attachment-point? [node]
  (and (contains? node :attachment-point) (not (:replace-source-atom? node))))

(def reaction-molecule-roles [:reactants :products])
(def reaction-object-roles [:arrows :pluses])
(def reaction-condition-roles [:above :below])
(def reaction-map-roles [:atom-map :manual-map :auto-map])

(defn step-participants? [step] (some #(seq (get step %)) reaction-molecule-roles))

(defn step-assigned? [step]
  (or (step-participants? step) (some #(seq (get step %)) reaction-condition-roles)))

(defn step-atoms [step]
  (concat (mapcat identity (mapcat step reaction-molecule-roles))
          (mapcat :atoms (mapcat step reaction-condition-roles))
          (mapcat identity (mapcat step reaction-map-roles))))

(defn step-objects [step]
  (concat (mapcat step reaction-object-roles) (keep :object (mapcat step reaction-condition-roles))))

(defn- step-connections [step]
  (into (set (map #(vector :arrow %) (:arrows step)))
        (comp (filter seq) (map #(vector :participant (set %))))
        (mapcat step reaction-molecule-roles)))

(defn- connected-reaction-steps [steps]
  (let [parts (reduce-kv
               (fn [parts index step]
                 (let [links (step-connections step)
                       {joined true separate false} (group-by #(boolean (some (:links %) links)) parts)]
                   (conj (vec separate)
                         {:links (into links cat (map :links joined))
                          :indexes (into [index] cat (map :indexes joined))})))
               [] steps)]
    (->> parts (map #(sort (:indexes %))) (sort-by first) (mapv #(mapv steps %)))))

(defn split-disconnected-schemes
  "Separate the surviving parts of a connected scheme after a step is removed."
  [document before]
  (reduce (fn [updated [id original]]
            (let [steps (get-in document [:schemes id])]
              (if (and (next steps)
                       (or (< (count steps) (count original))
                           (some (complement (set (map :id steps))) (keep :id original)))
                       (= 1 (count (connected-reaction-steps original))))
                (let [[first-part & other-parts] (connected-reaction-steps steps)]
                  (reduce (fn [doc part] (assoc-in doc [:schemes (next-id doc)] part))
                          (assoc-in updated [:schemes id] first-part) other-parts))
                updated)))
          document (sort-by key (:schemes before))))

(defn retain-detached-participant [document {:keys [detached-participant] :as step}]
  (if-let [{:keys [role atoms]} detached-participant]
    (if (and (some #{role} reaction-molecule-roles) (empty? (get step role))
             (step-participants? step) (vector? atoms) (seq atoms) (every? (:nodes document) atoms)
             (not-any? (set (step-atoms step)) atoms))
      step
      (dissoc step :detached-participant))
    step))

(defn map-scheme-steps [document f]
  (if-not (:schemes document) document
    (let [schemes (into {} (keep (fn [[id steps]]
                                  (when-let [steps (seq (keep f steps))] [id (vec steps)]))) (:schemes document))]
      (if (seq schemes) (assoc document :schemes schemes) (dissoc document :schemes)))))

(defn- step-present? [document step]
  (and (every? (:nodes document) (step-atoms step))
       (every? (:objects document) (step-objects step))))

(defn retain-schemes [document]
  (map-scheme-steps document #(when (step-present? document %) (retain-detached-participant document %))))

(defn- retain-selected-schemes [document omitted-edges copy?]
  (let [intact? (fn [atoms]
                  (let [members (set atoms)]
                    (not-any? #(every? members %) omitted-edges)))
        condition-present? (fn [{:keys [atoms object]}]
                             (if atoms
                               (and (every? (:nodes document) atoms) (intact? atoms))
                               (get-in document [:objects object])))]
    (map-scheme-steps
     document
     (fn [step]
       ;; An omitted condition or separator does not make the copied reaction incomplete.
       (let [step (if copy?
                    (reduce (fn [step role]
                              (cond-> step (contains? step role) (update role #(filterv condition-present? %))))
                            (cond-> step (contains? step :pluses) (update :pluses #(filterv (:objects document) %)))
                            reaction-condition-roles)
                    step)]
         (when (and (step-assigned? step) (step-present? document step)
                    (every? intact? (mapcat step reaction-molecule-roles))
                    (or copy? (every? condition-present? (mapcat step reaction-condition-roles))))
           (retain-detached-participant document step)))))))

(defn- component-membership [document]
  (into {} (for [component (components document) id component] [id component])))

(defn reconcile-schemes [document & [before]]
  (if-not (seq (:schemes document)) document
    (let [membership (component-membership document)
          old-membership (delay (when before (component-membership before)))
          participants (fn [atoms]
                         (let [parts (distinct (keep membership atoms))
                               old (when (next parts) (get @old-membership (first atoms)))]
                           (cond
                             ;; Keep imported multicomponent assignments. Split a formerly connected molecule at the cut.
                             (and old (every? old atoms)) (mapv #(vec (sort %)) parts)
                             (seq parts) [(vec (into (sorted-set) cat parts))]
                             :else [])))
          molecule-list (fn [molecules] (into [] (comp (mapcat participants) (distinct)) molecules))
          object-list (fn [ids] (filterv (:objects document) ids))
          condition-list (fn [items]
                           (into [] (mapcat (fn [{:keys [atoms object] :as item}]
                                             (if atoms (map #(hash-map :atoms %) (participants atoms))
                                               (when (get-in document [:objects object]) [item])))) items))
          roles [[reaction-molecule-roles molecule-list] [reaction-object-roles object-list]
                 [reaction-condition-roles condition-list]
                 [reaction-map-roles (fn [pairs] (filterv #(every? (:nodes document) %) pairs))]]]
      (map-scheme-steps
       document
       (fn [previous]
         (let [step (reduce (fn [step [roles f]] (reduce #(update %1 %2 f) step roles)) previous roles)
               left (set (mapcat identity (:reactants step)))
               right (set (mapcat identity (:products step)))]
           ;; An empty side is an open end that can be connected again.
           (when (and (seq (:arrows step)) (step-assigned? step)
                      (empty? (set/intersection left right)))
             (retain-detached-participant document step))))))))

(defn remap-step-items [step node object]
  (let [condition (fn [ref] (if (:atoms ref) (update ref :atoms #(mapv node %)) (update ref :object object)))]
    (reduce (fn [step [roles remap]]
              (reduce (fn [step role] (cond-> step (contains? step role) (update role #(mapv remap %)))) step roles))
            (cond-> step (:detached-participant step) (update-in [:detached-participant :atoms] #(mapv node %)))
            [[(concat reaction-molecule-roles reaction-map-roles) #(mapv node %)]
             [reaction-object-roles object] [reaction-condition-roles condition]])))

(defn remap-step [step ids]
  (remap-step-items (assoc step :id (get ids [:steps (:id step)]))
                    #(get ids [:nodes %]) #(get ids [:objects %])))

(def ^:private aromatic-atom-keys
  [:elem :charge :isotope :radical :hydrogen-count :valence :mass-difference :label
   :abbreviation :generic-nickname :element-list :attachment-point])

(defn- aromatic-order [bond]
  (if (dative-bond? bond) 9 (:order bond 1)))

(defn aromatic-signature [document ids]
  (when (every? (:nodes document) ids)
    (let [index (zipmap ids (range))]
      [(mapv #(select-keys (get-in document [:nodes %]) aromatic-atom-keys) ids)
       (vec (sort (for [[_ bond] (:bonds document) :when (some index (:nodes bond))]
                    [(vec (sort (map index (:nodes bond)))) (aromatic-order bond)])))])))

(defn- aromatic-snapshot [atoms [properties edges]]
  {:nodes (zipmap atoms properties)
   ;; A subset signature can describe a boundary bond without its exterior atom.
   :bonds (into {}
                (map-indexed (fn [i [pair order]]
                               [i {:nodes (into #{} (map #(if (some? %) (get atoms %) [:external i])) pair)
                                   :order order}]))
                edges)})

(declare hydrogens)

(defn- aromatic-site [document id]
  (let [atom (select-keys (get-in document [:nodes id]) aromatic-atom-keys)
        element (:elem atom :C)
        orders (map aromatic-order (incident-bonds document id))]
    (if (and (#{:C :N} element)
             (zero? (or (:charge atom) 0))
             (or (nil? (:label atom)) (= (name element) (:label atom)))
             (not-any? atom [:radical :valence :abbreviation :generic-nickname :element-list :attachment-point])
             (every? #{1 1.5 2} orders))
      ;; Replacing a hydrogen with a single attachment can leave the same pi system.
      [(dissoc atom :hydrogen-count :label) (+ (reduce + orders) (hydrogens document id))]
      [atom (frequencies orders)])))

(defn- aromatic-environment [document core]
  (let [{internal true outside false} (group-by #(every? core (:nodes %)) (vals (:bonds document)))
        {attachments true exterior false} (group-by #(boolean (some core (:nodes %))) outside)
        contacts (group-by #(first (remove core (:nodes %))) attachments)
        exterior-graph {:bonds (into {} (map-indexed vector) exterior)}
        ;; Retain exocyclic multiple bonds and paths back into the ring. A
        ;; substituent with a single attachment cannot create a new circuit.
        coupled (loop [pending (set (keys contacts)) result #{}]
                  (if-let [id (first pending)]
                    (let [part (component exterior-graph id)
                          links (into [] (mapcat contacts) part)]
                      (recur (set/difference pending part)
                             (if (and (= 1 (count links)) (= 1 (aromatic-order (first links))))
                               result (into result part))))
                    result))]
    [(into {} (map (fn [id] [id (aromatic-site document id)])) core)
     (into {} (map (fn [id] [id (select-keys (get-in document [:nodes id]) aromatic-atom-keys)])) coupled)
     (into #{} (map (juxt :nodes aromatic-order))
           (concat internal
                   (filter #(some coupled (:nodes %)) attachments)
                   (filter #(every? coupled (:nodes %)) exterior)))]))

(defn- current-aromatic-entry [document {:keys [atoms signature systems] :as entry}]
  (when (and (seq atoms) (seq signature) (seq systems))
    (let [valid? (fn [{:keys [boundary seams bonds]}]
                   (and (>= (count boundary) 3) (set? seams)
                        (every? (:nodes document) (into seams boundary))
                        (seq bonds) (every? (:bonds document) bonds)))]
      (if (and (= signature (aromatic-signature document atoms)) (every? valid? systems))
        [entry]
        (let [previous (aromatic-snapshot atoms signature)
              unchanged? (fn [{:keys [boundary seams] :as system}]
                           (let [core (into seams boundary)]
                             (and (valid? system) (every? (:nodes previous) core)
                                  (= (aromatic-environment previous core)
                                     (aromatic-environment document core)))))]
          (for [[ids retained] (group-by #(component document (first (:boundary %)))
                                        (filter unchanged? systems))
                :let [ids (vec (sort ids))]]
            (assoc entry :atoms ids :signature (aromatic-signature document ids) :systems retained)))))))

(defn aromatic-entries
  "Validated aromatic systems, including saved circle styles in bond-line mode."
  [document]
  (into [] (mapcat #(current-aromatic-entry document %)) (:aromatic document)))

(defn current-aromatic [document]
  (into [] (keep (fn [entry]
                   (when-let [visible (not-empty (filterv (complement :hidden?) (:systems entry)))]
                     (assoc entry :systems visible))))
        (aromatic-entries document)))

(defn retain-aromatic [document]
  (if-let [entries (not-empty (aromatic-entries document))]
    (assoc document :aromatic entries) (dissoc document :aromatic)))

(defn- drawing-colour [document]
  (or (get-in document [:style :color]) (:color reference-style)))

(defn aromatic-colour [document {:keys [bonds circle-style]}]
  (or (:color circle-style)
      (let [base (drawing-colour document)
            colours (into #{} (map #(or (get-in document [:bonds % :style :color]) base)) bonds)]
        (if (= 1 (count colours)) (first colours) base))))

(defn- with-aromatic-colour [document system colour]
  (if (= colour (aromatic-colour document system))
    system
    (assoc-in system [:circle-style :color] colour)))

(defn retain-warnings [document]
  (let [items (all-items document)
        cleared? (fn [{:keys [feature items]}]
                   (when-let [flag (case feature
                                     (:atom-type :atom-query) :replace-source-atom?
                                     (:implicit-stereo :ordered-stereo :enhanced-stereo) :clear-source-stereo?
                                     nil)]
                     (and (seq items) (every? #(get-in document (conj % flag)) items))))]
    (cond-> document
      (contains? document :warnings)
      (update :warnings #(filterv (fn [warning]
                                    (and (or (nil? (:items warning)) (seq (set/intersection items (:items warning))))
                                         (not (cleared? warning)))) %)))))

(defn native-aromatic-warnings [document]
  (distinct (keep #(when (= :native-aromatic-orders (:kind %)) (:message %)) (:warnings document))))

(defn selection-nodes [document selection]
  (reduce (fn [ids [kind id]]
            (case kind :nodes (conj ids id)
                  :bonds (into ids (get-in document [:bonds id :nodes])) ids))
          #{} selection))

(defn molecular-items [document ids]
  (into (set (map #(vector :nodes %) ids))
        (keep (fn [[id bond]] (when (every? ids (:nodes bond)) [:bonds id]))) (:bonds document)))

(defn bonds-in-selection [document selection]
  (let [atoms (into #{} (keep (fn [[kind id]] (when (= :nodes kind) id))) selection)
        bonds (into #{} (keep (fn [[kind id]] (when (= :bonds kind) id))) selection)]
    (if (< (count atoms) 2) bonds
      (into bonds (keep (fn [[id bond]] (when (every? atoms (:nodes bond)) id))) (:bonds document)))))

(defn alternative-definition [document title]
  (when title
    (some #(when (= title (:title %)) %) (:alternative-definitions document))))

(defn alternative-frames [document {:keys [title frames]}]
  (when-let [pos (:pos (get-in document title))]
    (mapv #(v/offset-box % pos) frames)))

(defn- alternative-items [document components items]
  (let [seeds (selection-nodes document items)
        atoms (into #{} cat (filter #(some seeds %) components))]
    (into (molecular-items document atoms) (filter #(get-in document %)) items)))

(defn expand-selection [document selection]
  (let [groups (:groups document)
        selection (groups/expand groups selection)
        selected (set selection)
        definitions (filter #(selected (:title %)) (:alternative-definitions document))]
    (if (seq definitions)
      (let [components (components document)]
        (groups/expand groups (into selection (mapcat #(alternative-items document components (:items %)) definitions))))
      selection)))

(defn layerable-artwork? [object]
  (contains? #{:shape :text :svg-artwork :raster-artwork :math-formula} (:kind object)))

(defn artwork-layer-items [document selection]
  (let [items (expand-selection document selection)]
    (when (and (seq items)
               (every? (fn [[kind :as item]]
                         (and (= :objects kind) (layerable-artwork? (get-in document item)))) items))
      items)))

(defn artwork-layers [document]
  (into {} (keep (fn [[id object]]
                   (when (and (layerable-artwork? object) (js/Number.isSafeInteger (:layer object)))
                     [id (:layer object)]))) (:objects document)))

(defn paint-bands
  "Assign imported paint bands to drawable items, including new bonds and atoms in banded molecules."
  [document]
  (let [explicit (fn [items kind]
                   (into {} (keep (fn [[id {:keys [paint-band]}]]
                                    (when (js/Number.isSafeInteger paint-band) [[kind id] paint-band]))) items))
        nodes (explicit (:nodes document) :nodes)
        objects (explicit (:objects document) :objects)]
    (if (seq nodes)
      (let [atom-bands (reduce (fn [layers atoms]
                                 ;; A newly drawn branch stays in its molecule's paint band.
                                 (if-let [bands (seq (keep #(nodes [:nodes %]) atoms))]
                                   (let [band (apply max bands)]
                                     (reduce #(assoc %1 [:nodes %2] band) layers atoms))
                                   layers)) {} (components document))]
        (into (merge atom-bands objects)
              (keep (fn [[id {:keys [nodes]}]]
                      (when-let [band (some #(atom-bands [:nodes %]) nodes)] [[:bonds id] band])))
              (:bonds document)))
      objects)))

(defn paint-position [layers bands [kind id :as item]]
  (let [band (bands item)
        layer (if (= :objects kind) (get layers id 0) 0)]
    ;; Manual front and back layers surround the imported bands and ordinary drawing ink.
    (cond
      (some? band) [0 band layer]
      (zero? layer) [0 js/Infinity 0]
      :else [(compare layer 0) 0 layer])))

(defn background-artwork? [document id]
  (let [item [:objects id]
        groups (:groups document)
        rear? (fn [item] (neg? (get-in document (conj item :layer) 0)))]
    (or (rear? item)
        (some (fn [group]
                (let [members (groups/leaves groups group)]
                  (and (every? #(= :objects (first %)) members) (some rear? members))))
              (groups/parent-chain (groups/parent-index groups) item)))))

(defn stereocentre-bonds [document id]
  (let [node (get-in document [:nodes id])]
    (when (and node (not-any? node [:abbreviation :generic-nickname]))
      (let [bonds (filter #(= id (wedged-atom (val %))) (:bonds document))]
        (when-not (some (comp :abbreviation-ports val) bonds) bonds)))))

(defn inversion-targets [document selection]
  (let [wedged (into #{} (keep (fn [bond] (when-not (:abbreviation-ports bond) (wedged-atom bond))))
                     (vals (:bonds document)))
        selected-atom (fn [[kind id]]
                        (case kind
                          :nodes id
                          :bonds (wedged-atom (get-in document [:bonds id]))
                          nil))
        eligible? (fn [id]
                    (let [node (get-in document [:nodes id])]
                      (and node (not-any? node [:abbreviation :generic-nickname])
                           (or (wedged id) (tetrahedral-order document id)))))]
    (into #{} (comp (keep selected-atom) (filter eligible?)) (expand-selection document selection))))

(defn stereo-targets [document selection]
  (let [wedged (into #{} (keep wedged-atom) (vals (:bonds document)))]
    (into #{}
          (filter (fn [id]
                    (let [{:keys [stereo-group abbreviation generic-nickname]} (get-in document [:nodes id])]
                      (or stereo-group (tetrahedral-order document id)
                          (and (wedged id) (not (or abbreviation generic-nickname)))))))
          (selection-nodes document (expand-selection document selection)))))

(defn restyle [entity properties]
  (let [run-properties (cond-> (select-keys properties [:font :color])
                         (:font-size properties) (assoc :size (:font-size properties)))
        result (cond-> (update entity :style merge properties)
                 (:stereo-label entity)
                 (update-in [:stereo-label :run]
                            (fn [run] (cond-> (merge run (select-keys properties [:font :color]))
                                        (:font-size properties) (dissoc :size)))))]
    (reduce (fn [entity key]
              (if (seq (get entity key)) (update entity key #(mapv (fn [run] (merge run run-properties)) %)) entity))
            (if (some properties [:font :font-size]) (dissoc result :label-pos :label-box) result)
            [:label-runs :runs])))

(defn- restyle-aromatic [before document selected colour]
  (let [bonds (into #{} (keep (fn [[kind id]] (when (= kind :bonds) id))) selected)
        paint (fn [system]
                (let [ring (:bonds system)]
                  (cond
                    (every? bonds ring)
                    (let [faces (into {} (keep (fn [[face style]]
                                                 (when-let [remaining (not-empty (dissoc style :color))]
                                                   [face remaining]))) (:face-styles system))]
                      (cond-> (with-aromatic-colour document (dissoc system :face-styles)
                                                   (or colour (drawing-colour document)))
                        (seq faces) (assoc :face-styles faces)))
                    (some bonds ring) (with-aromatic-colour document system (aromatic-colour before system))
                    :else system)))]
    (cond-> document
      (seq bonds) (update :aromatic #(mapv (fn [entry] (update entry :systems (partial mapv paint))) %)))))

(defn style-items [document selection properties]
  (let [styled (reduce #(update-in %1 %2 restyle properties) document selection)]
    (if (and (contains? properties :color) (seq (:aromatic document)))
      (restyle-aromatic document styled selection (:color properties))
      styled)))

(defn bond-length [document bond]
  (apply v/distance (map #(get-in document [:nodes % :pos]) (ends bond))))

(defn stroke-gap [style length]
  (or (:bond-spacing-abs style) (* length (:bond-spacing style))))

(defn match-bond-style [document id reference-id]
  (let [target (get-in document [:bonds id])
        reference (get-in document [:bonds reference-id])]
    (when-not (and target reference (not= id reference-id))
      (throw (ex-info "Choose another bond to sample its stroke settings" {})))
    (let [before (:style target)
          source (:style reference)
          fields [:color :line-width :bold-width :margin :hash-spacing]
          after (merge (apply dissoc before fields) (select-keys source fields))
          after (if (and (> (:order target 1) 1) (> (:order reference 1) 1))
                  (let [spacing [:bond-spacing :bond-spacing-abs]
                        sampled (inherit-style (inherit-style reference-style (:style document)) source)
                        length (bond-length document reference)]
                    (merge (apply dissoc after spacing)
                           (if (or (:bond-spacing-abs sampled)
                                   (< (abs (- length (bond-length document target))) 1e-8))
                             (select-keys source spacing)
                             {:bond-spacing-abs (stroke-gap sampled length)})))
                  after)]
      (if (= (not-empty before) (not-empty after))
        document
        (let [item [:bonds id]
              ;; Reuse the bond colour operation so partial ring recolouring
              ;; keeps the existing delocalisation circle colour.
              document (if (= (:color before) (:color after)) document
                           (style-items document [item] {:color (:color after)}))]
          (update-in document item #(if (seq after) (assoc % :style after) (dissoc % :style))))))))

(defn retain-groups [document]
  (let [groups (not-empty (groups/retain (:groups document) (all-items document)))
        opacity (not-empty (select-keys (:group-opacity document) (keys groups)))]
    (cond-> (dissoc document :groups :group-opacity)
      groups (assoc :groups groups)
      opacity (assoc :group-opacity opacity))))

(defn synchronize-groups [document]
  (if-not (seq (:groups document)) document
    (let [document (retain-groups document) parent (groups/parent-index (:groups document))]
      (reduce (fn [doc ids]
                (let [items (molecular-items document ids)
                      [owner & others] (set (keep parent items))]
                  (if (and owner (not others)) (update-in doc owner into items) doc)))
              document (components document)))))

(defn group-members
  "The outer items that would share a group, including any connected molecule."
  [document selection]
  (let [groups (:groups document)
        ;; Forming a new group nests any existing groups in the selection.
        selection (if (seq (groups/selected-members selection)) (with-meta selection nil) selection)
        expanded (loop [items (expand-selection document selection)]
                   (let [ids (selection-nodes document items)
                         molecules (filter #(some ids %) (components document))
                         enlarged (expand-selection document (into items (mapcat #(molecular-items document %) molecules)))]
                     (if (= items enlarged) items (recur enlarged))))]
    (groups/roots groups expanded)))

(defn group-items [document selection]
  (let [members (group-members document selection)]
    (when (< (count members) 2) (throw (ex-info "Select at least two items to group" {})))
    (let [id (next-id document)
          grouped (assoc-in document [:groups id] members)]
      [grouped (expand-selection grouped #{[:groups id]}) id])))

(defn ungroup-items [document selection]
  (let [outer (filter #(= :groups (first %)) (groups/roots (:groups document) selection))]
    (when-not (seq outer) (throw (ex-info "Select a group to ungroup" {})))
    [(retain-groups (update document :groups #(apply dissoc % (map second outer))))
     (expand-selection document selection)]))

(defn crossing-bonds [document atoms]
  (into (sorted-map)
        (keep (fn [[id bond]]
                (let [[inner :as inside] (filter atoms (ends bond))]
                  (when (= 1 (count inside)) [id inner]))))
        (:bonds document)))

(defn bracket-crossings [bracket]
  (or (:bracket-crossings bracket)
      (when-let [crossing (:bracket-crossing bracket)] [crossing])))

(defn repeat-links-current? [document members links]
  (let [atoms (into #{} (keep (fn [[kind id]] (when (= kind :nodes) id))) members)
        crossings (crossing-bonds document atoms)
        claimed (into {} (map (fn [[[_ bond] [_ inner]]] [bond inner])) links)]
    (and (= (count links) (count claimed))
         (= crossings claimed)
         (= members (into (molecular-items document atoms) (map (fn [id] [:bonds id])) (keys crossings))))))

(defn repeat-members-current? [document objects {:keys [bracket-members bracket-peers] :as bracket}]
  (or (empty? (bracket-crossings bracket))
      (repeat-links-current? document bracket-members (mapcat (comp bracket-crossings objects) bracket-peers))))

(defn retain-brackets [document]
  (update document :objects
          (fn [objects]
            (let [retained (into {} (filter (fn [[_ {:keys [bracket-members] :as object}]]
                                              (and (every? #(get-in document %) bracket-members)
                                                   (repeat-members-current? document objects object)))) objects)]
              (into {} (filter (fn [[_ {:keys [bracket-peers]}]] (every? retained bracket-peers))) retained)))))

(defn with-arrow-anchors [arrow anchors]
  (if (seq anchors) (assoc arrow :anchors anchors) (dissoc arrow :anchors)))

(defn map-arrow-anchors [arrow f]
  (if (contains? arrow :anchors)
    (with-arrow-anchors arrow
      (when (and (= :arrow (:kind arrow)) (map? (:anchors arrow)))
        (into {} (keep (fn [[end anchor]]
                         (when (#{:from :to} end)
                           (when-let [updated (f anchor)] [end updated]))))
              (:anchors arrow))))
    arrow))

(defn arrow-anchor? [document {:keys [item fraction pair-id electron-id fragment-site]}]
  (when (and (vector? item) (= 2 (count item)))
    (let [[kind] item
          entity (get-in document item)]
      (and (#{:nodes :bonds} kind) entity
           (or (nil? pair-id) (and (= :nodes kind) (symbols/pair-by-id entity pair-id)))
           (or (nil? electron-id) (and (= :nodes kind) (symbols/electron-by-id entity electron-id)))
           (or (= :nodes kind) (and (number? fraction) (<= 0 fraction 1)))
           (or (nil? fragment-site)
               (and (= :nodes kind) (nil? pair-id) (nil? electron-id) (nil? (:fragment-site fragment-site))
                    (arrow-anchor? (:abbreviation entity) fragment-site)))))))

(defn retain-arrow-anchors [document]
  (let [objects (:objects document)]
    (if (some #(contains? % :anchors) (vals objects))
      (update document :objects update-vals
              #(map-arrow-anchors % (fn [anchor] (when (arrow-anchor? document anchor) anchor))))
      document)))

(defn- with-alternative-definitions [document selection]
  (let [components (components document)
        definitions (mapv #(update % :items (partial alternative-items document components))
                          (:alternative-definitions document))]
    (loop [items (set selection)]
      (let [nodes (selection-nodes document items)
            active-query? #(and (nodes %) (not (get-in document [:nodes % :replace-source-atom?])))
            expanded (reduce (fn [items {:keys [queries query-bonds] members :items}]
                               (let [chosen (filter active-query? queries)]
                                 (cond-> items
                                   (or (seq chosen) (some items members)) (into members)
                                   (seq chosen) (into (comp (mapcat #(get query-bonds %))
                                                            (map #(vector :bonds %))
                                                            (filter #(get-in document %))) chosen))))
                             items definitions)]
        (if (= expanded items) items (recur expanded))))))

(defn- retain-alternative-definitions [document]
  (if-not (seq (:alternative-definitions document)) document
    (let [definitions (keep (fn [{:keys [items queries] :as definition}]
                              (when-let [items (not-empty (into #{} (filter #(get-in document %)) items))]
                                (let [queries (into #{} (filter #(when-let [node (get-in document [:nodes %])]
                                                                  (not (:replace-source-atom? node)))) queries)]
                                  (cond-> (assoc definition :items items :queries queries)
                                    (:query-bonds definition) (update :query-bonds select-keys queries)))))
                            (:alternative-definitions document))]
      (if (seq definitions) (assoc document :alternative-definitions (vec definitions))
        (dissoc document :alternative-definitions)))))

(defn mol-data-atoms [document {:keys [atoms bonds]}]
  (into (set atoms) (mapcat #(get-in document [:bonds % :nodes])) bonds))

(defn- caption-basis-in? [{:keys [atoms bonds anchor]} node? bond?]
  (and (or (seq atoms) (seq bonds)) (every? node? atoms) (every? bond? bonds)
       (or (nil? anchor) (some #{anchor} atoms))))

(defn- remap-caption-bases [object atom-id bond-id]
  (reduce (fn [object key]
            (if-let [{:keys [anchor bonds]} (key object)]
              (cond-> (update-in object [key :atoms] #(into #{} (map atom-id) %))
                anchor (update-in [key :anchor] atom-id)
                (seq bonds) (update-in [key :bonds] #(into #{} (map bond-id) %)))
              object)) object [:mol-data :analysis-basis]))

(defn- retain-caption-bases [document]
  (update document :objects update-vals
          (fn [object]
            (reduce (fn [object key]
                      (if-let [basis (key object)]
                        (if (caption-basis-in? basis (:nodes document) (:bonds document)) object (dissoc object key))
                        object)) object [:mol-data :analysis-basis]))))

(defn- selection-contents [document selection copy?]
  (let [ids (selection-nodes document selection)
        bonds (bonds-in-selection document selection)
        omitted-edges (when (seq (:schemes document))
                        (for [[id {:keys [nodes]}] (:bonds document)
                              :when (and (not (bonds id)) (every? ids nodes))]
                          nodes))]
    (-> document
        (assoc :nodes (select-keys (:nodes document) ids))
        (assoc :bonds (select-keys (:bonds document) bonds))
        (assoc :objects (select-keys (:objects document)
                                    (into (set (keep (fn [[k id]] (when (= k :objects) id)) selection))
                                          (keep (fn [[id object]]
                                                  (when (or (:bracket-members object)
                                                            (caption-basis-in? (:mol-data object) ids bonds)
                                                            (caption-basis-in? (:analysis-basis object) ids bonds))
                                                    id)))
                                          (:objects document))))
        (assoc :records (records-for-nodes document ids))
        (dissoc :source :mol-source)
        (cond-> (or (:cdx-source document) (seq (:cdx-imports document)))
          (assoc-in [:cdx-source :partial?] true))
        retain-tetrahedral-orders retain-alternative-definitions retain-arrow-anchors retain-brackets retain-caption-bases
        retain-groups retain-warnings
        retain-aromatic ring-fills/retain
        (retain-selected-schemes omitted-edges copy?))))

(defn selected-document [document selection]
  (if (seq selection) (selection-contents document selection false) document))

(defn copy-document [document selection]
  ;; Include the definitions needed by a query when the drawing leaves its
  ;; source. Selection geometry and edits continue to use the selected items.
  (if (seq selection)
    (let [items (if (seq (:alternative-definitions document))
                  (with-alternative-definitions document selection) selection)]
      (selection-contents document items true))
    document))

(defn delete-selection [document selection]
  (let [ids (into #{} (keep (fn [[k id]] (when (= k :nodes) id))) selection)
        selected (group-by first selection)]
    (-> document
        (update :nodes #(apply dissoc % ids))
        (update :bonds #(into {} (remove (fn [[id b]]
                                          (or (some ids (:nodes b))
                                              (contains? selection [:bonds id]))) %)))
        (update :objects #(apply dissoc % (map second (:objects selected))))
        (cond-> (and (seq ids) (drawing-records document))
          (assoc :records (records-for-nodes document (into #{} (remove ids) (keys (:nodes document))))))
        retain-tetrahedral-orders retain-alternative-definitions retain-arrow-anchors retain-brackets retain-caption-bases
        retain-groups retain-warnings retain-aromatic
        (ring-fills/reconcile document)
        (reconcile-schemes document)
        (split-disconnected-schemes document))))

(defn skeletal-carbon? [{:keys [elem charge radical label-visibility] :as node}]
  (and (= :C (or elem :C))
       (zero? (or charge 0))
       (zero? (or radical 0))
       (not= :show label-visibility)
       (not-any? #(contains? node %) [:label :mol-alias :label-runs :hydrogen-count :isotope :mass-difference
                                    :abbreviation :generic-nickname :atom-map :mol-parity :tetrahedral-order
                                    :stereo-group :stereo-label :valence :attachment-point :hydrogen-query])))

(defn erase-selection
  "Erase picked items, including any plain skeletal ends they leave disconnected."
  [document items]
  (let [picked-atoms (into #{} (keep #(when (= :nodes (first %)) (second %))) items)
        {removed true surviving false}
        (group-by (fn [[id bond]] (or (contains? items [:bonds id])
                                      (boolean (some picked-atoms (:nodes bond)))))
                  (:bonds document))
        endpoints (mapcat (comp :nodes val))
        connected (into #{} endpoints surviving)
        orphans (into #{} (comp endpoints (remove connected)
                                (filter #(skeletal-carbon? (get-in document [:nodes %])))
                                (map #(vector :nodes %))) removed)]
    (delete-selection document (into items orphans))))

(defn translation? [f]
  (let [origin (f [0 0])]
    (every? #(< (abs %) 1e-9)
            (concat (map - (v/displacement origin (f [1 0])) [1 0])
                    (map - (v/displacement origin (f [0 1])) [0 1])))))

(defn transform-node [node f]
  (let [position (:pos node)
        transformed (f position)
        local #(v/displacement transformed (f (v/translate position %)))
        node (cond-> (assoc node :pos transformed)
               (:abbreviation-axis node) (update :abbreviation-axis f)
               (seq (:chemical-symbols node))
               (update :chemical-symbols
                       (fn [marks]
                         (mapv #(cond-> %
                                  (:offset %) (update :offset local)
                                  (:separation %) (update :separation (fn [axis] (v/normalize (local axis) (v/len axis)))))
                               marks))))]
    (if (translation? f)
      (cond-> node
        (:label-pos node) (update :label-pos f)
        (:label-box node) (update :label-box (fn [[a b]] [(f a) (f b)])))
      ;; Labels stay upright. Recompute their bounds after rotation or scaling.
      (cond-> (dissoc node :label-pos :label-box)
        (:stereo-label node) (update :stereo-label dissoc :offset)
        (:abbreviation node) (assoc :replace-source-atom? true)))))

(defn plus-mark [document position]
  (let [span (* 0.49 (get-in document [:style :bond-length]))]
    {:kind :plus :pos position :span [span span]}))

(defn- reflect-arrow-heads [arrow]
  (let [opposite {:half-left :half-right :half-right :half-left}
        equilibrium? (= :equilibrium (:arrow-type arrow))
        default-head (when (or equilibrium? (= :fishhook (:arrow-type arrow))) :half-left)
        head (opposite (or (:head arrow) default-head))
        tail (opposite (or (:tail arrow) (when equilibrium? :half-left)))]
    (cond-> arrow
      head (assoc :head head)
      tail (assoc :tail tail)
      (and equilibrium? (:reflected-shafts? arrow)) (dissoc :reflected-shafts?)
      (and equilibrium? (not (:reflected-shafts? arrow))) (assoc :reflected-shafts? true))))

(defn transform-object [object f]
  (let [result (reduce (fn [o k] (if (get o k) (update o k f) o)) object
                       [:pos :from :to :control :control2 :center :major :minor :annotation-pos])
        origin (f [0 0]) [ax ay] (v/displacement origin (f [1 0]))
        [bx by] (v/displacement origin (f [0 1]))
        reflection? (neg? (- (* ax by) (* ay bx)))]
    (cond-> result
      (:span object) (update :span #(mapv * % [(v/len [ax ay]) (v/len [bx by])]))
      (:lip object) (update :lip #(v/displacement origin (f %)))
      (:beziers object) (update :beziers #(mapv (fn [segment] (mapv f segment)) %))
      (:outer-controls object) (update :outer-controls update-vals f)
      (:arc object) (update :arc (fn [arc]
                                  (cond-> (reduce #(update %1 %2 f) arc [:center :major :minor])
                                    reflection? (update :angle -))))
      (and reflection? (= :arrow (:kind object))) reflect-arrow-heads)))

(defn anchor-atoms [document {[kind id] :item}]
  (case kind
    :nodes [id]
    :bonds (when-let [bond (get-in document [:bonds id])] (ends bond))
    nil))

(defn- moved-bond-endpoint [before after [a b] fraction point]
  (let [position #(get-in %1 [:nodes %2 :pos])
        old-start (position before a) new-start (position after a)
        old-axis (v/displacement old-start (position before b))
        new-axis (v/displacement new-start (position after b))
        old-site (v/translate old-start (v/scale old-axis fraction))
        new-site (v/translate new-start (v/scale new-axis fraction))
        offset (v/displacement old-site point)]
    ;; A one-atom drag can rotate the bond. Keep the offset from its ink in points.
    (v/translate new-site (if (and (> (v/len-squared old-axis) 1e-12) (> (v/len-squared new-axis) 1e-12))
                            ((v/xform-from-to (v/normalize old-axis 1) (v/normalize new-axis 1)) offset)
                            offset))))

(defn fit-arrow-ends
  "Rotate and scale a path to fit new endpoints, preserving its shape."
  [{:keys [from to] :as arrow} [start end]]
  (let [old-axis (v/displacement from to)
        new-axis (v/displacement start end)]
    (cond
      (and (= from start) (= to end)) arrow
      (and (> (v/len-squared old-axis) 1e-12) (> (v/len-squared new-axis) 1e-12))
      (let [fit (v/xform-from-to old-axis new-axis)]
        (assoc (transform-object arrow #(v/translate start (fit (v/displacement from %)))) :from start :to end))
      :else (assoc (dissoc arrow :arc :beziers :control :control2 :outer-controls) :from start :to end))))

(defn- moved-anchor-endpoint [before after [a b] fraction point]
  (if b
    (moved-bond-endpoint before after [a b] fraction point)
    (v/translate point (v/displacement (get-in before [:nodes a :pos]) (get-in after [:nodes a :pos])))))

(defn reposition-anchored-arrows
  "Refit attached arrows after a geometry edit that retains atom and bond IDs."
  [before after]
  (reduce-kv
   (fn [drawing id {:keys [anchors] :as arrow}]
     (let [item [:objects id]]
       (if (and (seq anchors) (= arrow (get-in after item)))
         (let [ends (mapv (fn [end]
                            (let [anchor (get anchors end)
                                  atoms (anchor-atoms before anchor)
                                  point (arrow end)]
                              (if (some #(not= (get-in before [:nodes % :pos]) (get-in after [:nodes % :pos])) atoms)
                                (moved-anchor-endpoint before after atoms (:fraction anchor) point)
                                point)))
                          [:from :to])]
           (assoc-in drawing item (fit-arrow-ends arrow ends)))
         drawing)))
   after (:objects before)))

(defn- follow-arrow-anchors [before after moved-atoms selection f]
  (reduce-kv
   (fn [document id {:keys [anchors] :as arrow}]
     (if (seq anchors)
       (let [attached (update-vals anchors #(anchor-atoms before %))
             carried (into #{} (keep (fn [[end atoms]]
                                       (when (and (seq atoms) (every? moved-atoms atoms)) end))) attached)]
         (cond
           (selection [:objects id])
           (if (= arrow (get-in document [:objects id])) document
             (update-in document [:objects id] with-arrow-anchors (select-keys anchors carried)))
           (= carried #{:from :to})
           (assoc-in document [:objects id] (transform-object arrow f))
           (some #(some moved-atoms %) (vals attached))
           (assoc-in document [:objects id]
                     (fit-arrow-ends arrow
                       (mapv (fn [end]
                               (let [atoms (attached end) point (arrow end)]
                                 (cond (carried end) (f point)
                                       (some moved-atoms atoms) (moved-anchor-endpoint before after atoms (get-in anchors [end :fraction]) point)
                                       :else point))) [:from :to])))
           :else document))
       document)) after (:objects before)))

(defn attached-object-items [document atom-ids]
  (into #{} (keep (fn [[id {:keys [bracket-members mol-data analysis-basis]}]]
                    (when (or (atom-ids (:anchor mol-data))
                              (and (seq (:atoms analysis-basis)) (not (:page-fixed? analysis-basis))
                                   (every? atom-ids (:atoms analysis-basis)))
                              (and (seq bracket-members)
                                   (every? atom-ids (selection-nodes document bracket-members))))
                      [:objects id])))
        (:objects document)))

(defn preserve-multiple-bond-spacing
  "Keep the stroke gap of surviving multiple bonds when their axes change length."
  [before after ids]
  (let [defaults (inherit-style reference-style (:style before))]
    (reduce-kv (fn [doc id bond]
                 (let [style (when (and (> (:order bond 1) 1) (some ids (:nodes bond)))
                               (inherit-style defaults (:style bond)))]
                   (if (and style (nil? (:bond-spacing-abs style)))
                     (let [previous (bond-length before bond)
                           current (bond-length after bond)]
                       (if (< (abs (- previous current)) 1e-8) doc
                         (let [gap (stroke-gap style previous)
                               relative (when (> current 1e-8) (/ gap current))]
                           ;; Keep the existing gap in points. A bond-level percentage
                           ;; also gives ChemDraw the same gap at the new bond length.
                           (if (relative-spacing? relative)
                             (assoc-in doc [:bonds id :style :bond-spacing] relative)
                             (assoc-in doc [:bonds id :style :bond-spacing-abs] gap)))))
                     doc))) after (:bonds before))))

(defn- transform-alternative-frames [document selection f]
  (if (and (seq (:alternative-definitions document)) (not (translation? f)))
    (let [origin (f [0 0])
          local #(v/displacement origin (f %))]
      (update document :alternative-definitions
              (fn [definitions]
                (mapv (fn [{:keys [title frames] :as definition}]
                        (cond-> definition
                          (and (selection title) (seq frames))
                          (update :frames #(mapv (fn [box] (v/points-box (map local (v/box-corners box)))) %))))
                      definitions))))
    document))

(defn transform-selection
  ([document selection f] (transform-selection document selection f true))
  ([document selection f preserve-spacing?]
   (let [selection (if (seq selection) selection (all-items document))
         ids (selection-nodes document selection)
         selection (into (set selection) (attached-object-items document ids))
         transformed (-> document
                         (update :nodes #(reduce (fn [nodes id] (update nodes id transform-node f)) % ids))
                         (update :objects #(reduce (fn [objects [kind id]]
                                                     (if (= kind :objects) (update objects id transform-object f) objects))
                                                   % selection)))
         transformed (-> (follow-arrow-anchors document transformed ids selection f)
                         (transform-alternative-frames selection f))]
     (if (and preserve-spacing? (seq ids)) (preserve-multiple-bond-spacing document transformed ids)
       transformed))))

(defn median-bond-length [document]
  (v/median (filter #(> % 1e-6) (map #(bond-length document %) (vals (:bonds document))))))

(defn normalize-bonds [document length]
  (if-let [actual (median-bond-length document)]
    (let [factor (/ length actual)]
      (-> (transform-selection document #{} #(v/scale % factor) false)
          (assoc-in [:style :bond-length] length))) document))

(defn add-atom [document pos & [properties]]
  (append-item document :nodes (merge {:pos pos} properties)))

(defn edit-atom [document id node]
  (let [original (get-in document [:nodes id])
        chemical-keys [:abbreviation :elem :charge :isotope :radical :hydrogen-count]]
    (when (and (get-in original [:abbreviation :ports])
               (not= (select-keys original chemical-keys) (select-keys node chemical-keys)))
      (throw (ex-info "Expand the abbreviation before editing its atoms. Use Text to change its name." {:atom id})))
    (let [node (if (and (:tetrahedral-order node) (not= (:elem original :C) (:elem node :C)))
                 (assoc (dissoc node :tetrahedral-order) :clear-source-stereo? true) node)
          node (if-let [marks (seq (symbols/marks node))]
                 (assoc node :chemical-symbols (vec marks))
                 (dissoc node :chemical-symbols))]
      (retain-tetrahedral-orders (assoc-in document [:nodes id] node) [id]))))

(defn nearest-free-port [document id other]
  (let [node (get-in document [:nodes id])
        ports (get-in node [:abbreviation :ports])]
    (when (seq ports)
      (let [used (into #{} (keep #(bond-port % id)) (vals (:bonds document)))
            target (v/normalize (v/displacement (:pos node) (get-in document [:nodes other :pos])) 1)
            distance (fn [[index {:keys [pos]}]]
                       [(v/distance target (v/normalize (v/displacement (:pos node) (abbreviation-port-point node pos)) 1))
                        index])]
        (ffirst (sort-by distance (remove (comp used first) (map-indexed vector ports))))))))

(defn- one-ended-abbreviation? [document id]
  (when-let [group (get-in document [:nodes id :abbreviation])]
    (nil? (:ports group))))

(def bond-topologies #{:ring :chain :ring-or-chain})
(def bond-order-queries #{:single-or-double :single-or-aromatic :double-or-aromatic :any})
(def query-bond-displays #{:solid :bold :dash})
(def marked-reacting-centres #{:centre :made-or-broken :order-changed :made-or-changed})
(def reacting-centres (into marked-reacting-centres [:not-centre :unchanged :unmapped]))

(defn- query-bond-appearance [bond]
  (if (:query-order bond)
    (-> bond (assoc :order 1)
        (update :display #(if (query-bond-displays %) % :solid))
        (dissoc :display2 :double-side :mol-stereo))
    (dissoc bond :query-order)))

(defn connect [document a b & [properties]]
  (if (or (= a b) (let [pair #{a b}]
                    (some (fn [bond] (= pair (set (:nodes bond)))) (vals (:bonds document)))))
    document
    (let [ports [(nearest-free-port document a b) (nearest-free-port document b a)]
          bond (query-bond-appearance
                (merge (cond-> {:nodes #{a b} :ends [a b] :order 1}
                         (some some? ports) (assoc :abbreviation-ports ports))
                       (if (nil? (:topology properties)) (dissoc properties :topology) properties)))]
      (check-dative-order bond)
      (when (or (and (nil? (first ports)) (get-in document [:nodes a :abbreviation :ports]))
                (and (nil? (second ports)) (get-in document [:nodes b :abbreviation :ports]))
                (some #(and (one-ended-abbreviation? document %) (seq (incident-bonds document %))) [a b]))
        (throw (ex-info "Expand the abbreviation to add another attachment bond" {})))
      (when (or (and (:abbreviation-ports bond) (not (plain-single-bond? bond)))
                (and (not= 1 (:order bond)) (some #(one-ended-abbreviation? document %) [a b])))
        (throw (ex-info "Expand the abbreviation to draw this attachment bond type" {})))
      (retain-tetrahedral-orders (first (append-item document :bonds bond)) [a b]))))

(defn edit-bond [document id properties]
  (let [before (get-in document [:bonds id])
        bond (query-bond-appearance
              (cond-> (merge before properties)
                (and (contains? properties :order) (not (contains? properties :query-order)))
                (dissoc :query-order)))
        stereo (fn [bond]
                 (-> (select-keys bond [:order :display :query-order])
                     (update :display #(if (#{nil :solid :bold} %) :solid %))))
        bond (cond-> bond
               (and (contains? properties :reaction-center) (nil? (:reaction-center bond)))
               (dissoc :reaction-center :reaction-center-hidden? :reaction-center-explicit?)
               (and (not= (:reaction-center before) (:reaction-center bond))
                    (not (contains? properties :reaction-center-explicit?)))
               (dissoc :reaction-center-explicit?)
               (not= (stereo before) (stereo bond)) (dissoc :mol-stereo)
               (and (contains? properties :double-side) (nil? (:double-side properties))) (dissoc :double-side)
               (and (contains? properties :topology) (nil? (:topology properties))) (dissoc :topology)
               (and (contains? properties :display2) (nil? (:display2 properties))) (dissoc :display2))]
    (check-dative-order bond)
    (when (or (and (:abbreviation-ports bond) (not (plain-single-bond? bond)))
              (and (not= (:order before 1) (:order bond 1)) (not= 1 (:order bond 1))
                   (some #(one-ended-abbreviation? document %) (:nodes bond))))
      (throw (ex-info "Expand the abbreviation to change this attachment bond type" {:bond id})))
    (retain-tetrahedral-orders (assoc-in document [:bonds id] bond) (set/union (:nodes before) (:nodes bond)))))

(defn merge-atom-pairs [document atoms shared-bonds]
  (let [replace #(get atoms % %)
        ordered (sort-by (fn [[id bond]] [(if (some atoms (:nodes bond)) 1 0) id]) (:bonds document))
        bonds (:bonds
               (reduce (fn [{:keys [seen] :as result} [id bond]]
                         (let [es (mapv replace (ends bond))
                               key (set es)]
                           (if (or (= 1 (count key)) (seen key)) result
                             (-> result (update :seen conj key)
                                 (assoc-in [:bonds id] (assoc bond :nodes key :ends es))))))
                       {:seen #{} :bonds {}} ordered))
        move-anchor (fn [{[kind id] :item :as anchor}]
                      (case kind
                        :nodes (when-not (and (:electron-id anchor) (contains? atoms id))
                                 (assoc anchor :item [:nodes (replace id)]))
                        :bonds (if-let [target (shared-bonds id)]
                                 (cond-> (assoc anchor :item [:bonds target])
                                   (not= (mapv replace (ends (get-in document [:bonds id])))
                                         (ends (bonds target))) (update :fraction #(- 1 %)))
                                 anchor)
                        anchor))]
    (-> document
        (update :nodes #(apply dissoc % (keys atoms)))
        (assoc :bonds bonds)
        (cond-> (some :anchors (vals (:objects document)))
          (update :objects update-vals #(map-arrow-anchors % move-anchor))
          (some #(or (:mol-data %) (:analysis-basis %)) (vals (:objects document)))
          (update :objects update-vals #(remap-caption-bases % replace (fn [id] (get shared-bonds id id))))
          (drawing-records document)
          (assoc :records (mapv (fn [record] (update record :nodes #(into #{} (map replace) %)))
                                (drawing-records document)))
          (seq (:ring-fills document)) (update :ring-fills ring-fills/remap replace))
        (map-scheme-steps #(remap-step-items % replace identity))
        retain-tetrahedral-orders retain-arrow-anchors retain-brackets retain-caption-bases synchronize-groups retain-warnings retain-aromatic ring-fills/retain reconcile-schemes)))

(defn join-atoms [document from to]
  (if (= from to) document (merge-atom-pairs document {from to} {})))

(defn bond-order [document id]
  (reduce + 0 (map #(bond-valence % id) (incident-bonds document id))))

(defn aromatic-bond-count [document id]
  (count (filter #(= 1.5 (:order %)) (incident-bonds document id))))

(defn covalent-bond-order
  "Valence at a heteroatom whose lone pair contributes to an aromatic ring."
  ([document id] (covalent-bond-order document id (get-in document [:nodes id])))
  ([document id {:keys [elem charge hydrogen-count] :or {charge 0}}]
   (let [order (bond-order document id)
         donor? (or (= elem :O)
                    (and (= elem :N)
                         (or (= charge -1)
                             (and (zero? charge) (or (pos? (or hydrogen-count 0)) (> order 3))))))]
     (if (and donor? (= 2 (aromatic-bond-count document id)))
       (dec order)
       order))))

(def valences {:C [4] :N [3] :O [2] :S [2 4 6] :P [3 5]
               :F [1] :Cl [1] :Br [1] :I [1] :B [3] :Si [4]})

(def charged-valences
  {[:B -1] [4] [:B 1] [2] [:C -1] [3] [:C 1] [3]
   [:N -1] [2] [:N 1] [4] [:O -1] [1] [:O 1] [3]
   [:F -1] [0] [:Cl -1] [0] [:Br -1] [0] [:I -1] [0]
   [:S -1] [1 3 5] [:S 1] [3 5] [:P 1] [4 6]})

(defn allowed-valences [{:keys [elem charge valence] :or {elem :C charge 0}}]
  (or (when (some? valence) [valence])
      (get charged-valences [elem charge])
      (get valences elem)))

(defn radical-valence [{:keys [valence radical]}]
  (if (some? valence) 0 (get {1 2 2 1 3 2} radical 0)))

(defn hydrogens [document id]
  (let [{:keys [hydrogen-count] :as node} (get-in document [:nodes id])
        order (bond-order document id)
        targets (allowed-valences node)]
    (or hydrogen-count
        (max 0 (- (or (first (filter #(>= % order) targets)) order)
                  order (radical-valence node))))))

(defn linear-continuation? [existing added]
  (or (= 3 existing) (= 3 added) (and (= 2 existing) (= 2 added))))

(defn sprout-positions
  "Preferred endpoints for a new bond. A terminal atom can offer two continuations."
  [document id order]
  (let [position (get-in document [:nodes id :pos])
        length (get-in document [:style :bond-length] (:bond-length default-style))
        incident (for [bond (incident-bonds document id)
                       :let [other (first (disj (:nodes bond) id))
                             offset (v/displacement position (get-in document [:nodes other :pos]))]
                       :when (> (v/len offset) 1e-8)]
                   {:angle (mod (v/angle offset) 360) :order (:order bond 1)})
        angles (sort (map :angle incident))
        degree (count angles)
        candidates (case degree
                     0 [[360 -30]]
                     1 (let [angle (first angles) existing (:order (first incident))]
                         ;; Try a counterclockwise turn first when both continuations fit equally well.
                         (if (linear-continuation? existing order) [[360 (+ angle 180)]]
                           [[240 (- angle 120)] [240 (+ angle 120)]]))
                     (map (fn [a b] [(- b a) (/ (+ a b) 2)]) angles
                          (concat (rest angles) [(+ (first angles) 360)])))
        away (vals (apply dissoc (:nodes document) id (neighbours document id)))
        endpoint #(v/translate position (v/rotate-degrees [length 0] %))
        rank (fn [[gap angle]]
               (let [[dx dy] (v/rotate-degrees [1 0] angle)
                     end (endpoint angle)
                     clearance (reduce min (* length length)
                                       (map #(v/distance-squared end (:pos %)) away))]
                 (cond-> [(- (js/Math.round (* 1000 gap))) (- clearance)
                          (js/Math.round (* 1000 (abs dy)))]
                   (not= 1 degree) (conj (- dx) dy))))]
    (mapv (comp endpoint second) (take (if (= 1 degree) 2 1) (sort-by rank candidates)))))

(defn sprout-position [document id order]
  (first (sprout-positions document id order)))

(defn sprout [document id]
  (let [[document new-id] (add-atom document (sprout-position document id 1))]
    (connect document id new-id)))

(defn insert-fragment [document fragment pos]
  (let [offset (next-id document)
        mapping (into {} (map-indexed (fn [i id] [id (+ i offset)]) (sort (keys (:nodes fragment)))))
        document (reduce (fn [doc [id node]]
                           (assoc-in doc [:nodes (mapping id)] (transform-node node #(v/translate % pos))))
                         document (:nodes fragment))
        document (reduce (fn [doc [_ bond]]
                           (connect doc (mapping (first (ends bond))) (mapping (second (ends bond)))
                                    (dissoc bond :nodes :ends :source))) document (:bonds fragment))]
    [document (into #{} (map (fn [id] [:nodes id]) (vals mapping)))]))

(defn import-style-mode [fragment] (::import-style-mode (meta fragment)))

(defn with-import-style-mode [fragment mode]
  ;; Import policy belongs to the transient fragment, not its saved drawing data.
  (vary-meta fragment assoc ::import-style-mode mode))

(defn import-notices [fragment] (::import-notices (meta fragment)))

(defn import-notice [fragment]
  (when-let [notices (seq (import-notices fragment))]
    (str/join " · " notices)))

(defn with-import-notices [fragment notices]
  (let [messages (into [] (comp (remove str/blank?) (distinct)) (concat (import-notices fragment) notices))]
    (cond-> fragment (seq messages) (vary-meta assoc ::import-notices messages))))

(defn with-import-notice [fragment notice]
  (with-import-notices fragment [notice]))

(defn copied-entity [fragment kind id ids offset]
  (if (= kind :groups)
    (into #{} (map (fn [[kind _ :as item]] [kind (ids item)])) (get-in fragment [kind id]))
    (let [entity (cond-> (dissoc (get-in fragment [kind id]) :cdx-path)
                   (not (import-style-mode fragment))
                   (update :style #(inherit-style (inherit-style reference-style (:style fragment)) %)))
          translate #(v/translate % offset)]
      (case kind
        :nodes (cond-> (transform-node entity translate)
                 (:tetrahedral-order entity) (update :tetrahedral-order #(mapv (fn [id] (if (zero? id) 0 (ids [:bonds id]))) %)))
        :objects (cond-> (transform-object entity translate)
                   (or (:mol-data entity) (:analysis-basis entity))
                   (remap-caption-bases #(ids [:nodes %]) #(ids [:bonds %]))
                   (:anchors entity)
                   (map-arrow-anchors (fn [{[kind :as item] :item :as anchor}]
                                        (when-let [id (ids item)] (assoc anchor :item [kind id]))))
                   (:bracket-members entity) (update :bracket-members #(into #{} (keep (fn [[kind :as item]]
                                                                                       (when-let [id (ids item)] [kind id]))) %))
                   (seq (bracket-crossings entity))
                   (-> (dissoc :bracket-crossing)
                       (assoc :bracket-crossings
                              (mapv (fn [crossing] (mapv (fn [[kind :as item]] [kind (ids item)]) crossing))
                                    (bracket-crossings entity))))
                   (:repeat-head-bonds entity) (update :repeat-head-bonds #(mapv (fn [id] (ids [:bonds id])) %))
                   (:repeat-bond-pairs entity) (update :repeat-bond-pairs #(mapv (fn [pair] (mapv (fn [id] (ids [:bonds id])) pair)) %))
                   (:bracket-peers entity) (update :bracket-peers #(into #{} (keep (fn [id] (ids [:objects id]))) %)))
        :bonds (assoc entity :nodes (set (map #(ids [:nodes %]) (:nodes entity)))
                            :ends (mapv #(ids [:nodes %]) (ends entity)))))))

(defn stereo-group-keys [document]
  (letfn [(groups [node]
            (concat (when-let [group (:stereo-group node)] [group])
                    (mapcat groups (vals (get-in node [:abbreviation :nodes])))))]
    (into #{} (mapcat groups) (vals (:nodes document)))))

(defn remap-atom-stereo [node mapping]
  (cond-> node
    (mapping (:stereo-group node)) (update :stereo-group mapping)
    (:abbreviation node) (update-in [:abbreviation :nodes] update-vals #(remap-atom-stereo % mapping))))

(defn separate-stereo-groups [document fragment]
  (let [existing (stereo-group-keys document)
        incoming (stereo-group-keys fragment)
        used (set/union existing incoming)
        duplicates (set/intersection existing incoming)
        mapping (into {} (mapcat (fn [kind]
                                   (let [groups (sort (filter #(= kind (first %)) duplicates))
                                         free (remove used (map #(vector kind %) (iterate inc 1)))]
                                     (map vector groups free)))
                                 [:or :and]))]
    (cond-> fragment
      (seq mapping) (update :nodes update-vals #(remap-atom-stereo % mapping)))))

(defn- remap-aromatic-system [system node-id bond-id]
  (let [bond-ids #(into #{} (map bond-id) %)]
    (cond-> (-> system (update :boundary #(mapv node-id %))
                (update :seams #(into #{} (map node-id) %))
                (update :bonds bond-ids))
      (:face-styles system)
      (update :face-styles #(into {} (map (fn [[face style]] [(bond-ids face) style])) %)))))

(defn remap-aromatic [entries node-id bond-id]
  (mapv (fn [entry]
          (-> entry (update :atoms #(mapv node-id %))
              (update :systems #(mapv (fn [system] (remap-aromatic-system system node-id bond-id)) %))))
        entries))

(defn- copy-aromatic-system [source document ids system]
  (let [copied (remap-aromatic-system system #(ids [:nodes %]) #(ids [:bonds %]))]
    (if (import-style-mode source)
      copied
      (with-aromatic-colour document copied (aromatic-colour source system)))))

(defn append-document
  "Copy a drawing at an offset, reusing any explicitly matched nodes and bonds.
  Return the drawing, new selection and item ID map."
  [document fragment offset & [shared {:keys [keep-drawing-style?]}]]
  (let [fragment (separate-stereo-groups document fragment)
        start (next-id document)
        entities (for [kind [:nodes :bonds :objects :groups] id (sort (keys (kind fragment)))
                       :let [item [kind id]] :when (not (contains? shared item))] item)
        scheme-items (mapcat (fn [[id steps]] (cons [:schemes id] (map #(vector :steps (:id %)) steps)))
                             (sort-by key (:schemes fragment)))
        ids (into (or shared {}) (map-indexed (fn [i item] [item (+ start i)]) (concat entities scheme-items)))
        node-id #(ids [:nodes %])
        reused (into #{} (map (fn [[[kind _] id]] [kind id])) shared)
        result (cond-> (reduce (fn [doc [kind id :as item]]
                                 (let [entity (copied-entity fragment kind id ids offset)]
                                   (assoc-in doc [kind (ids item)] (if (= kind :groups) (set/difference entity reused) entity))))
                               document entities)
                 (and (not keep-drawing-style?) (not (import-style-mode fragment)) (empty? (all-items document)))
                 (assoc :style (:style fragment)))
        aromatic (mapv (fn [entry]
                         (-> entry (update :atoms #(mapv node-id %))
                             (update :systems #(mapv (partial copy-aromatic-system fragment result ids) %))))
                       (aromatic-entries fragment))
        fills (ring-fills/remap (:ring-fills fragment) node-id)
        item-id (fn [[kind :as item]] (when-let [id (ids item)] [kind id]))
        definitions (mapv (fn [definition]
                            (cond-> (-> definition
                                        (update :items #(into #{} (keep item-id) %))
                                        (update :queries #(into #{} (keep node-id) %))
                                        (update :title item-id))
                              (:query-bonds definition)
                              (update :query-bonds
                                      (fn [orders]
                                        (into {} (keep (fn [[id bonds]]
                                                         (when-let [query (node-id id)]
                                                           [query (mapv #(ids [:bonds %]) bonds)]))) orders)))))
                          (:alternative-definitions fragment))
        schemes (into {} (map (fn [[id steps]] [(ids [:schemes id]) (mapv #(remap-step % ids) steps)])) (:schemes fragment))
        opacity (into {} (keep (fn [[id opacity]]
                                 (when-let [copied (ids [:groups id])] [copied opacity]))) (:group-opacity fragment))
        records (or (drawing-records fragment) [(drawing-record fragment)])]
    [(-> result
         (cond-> (seq aromatic) (update :aromatic (fnil into []) aromatic))
         (cond-> (seq fills) (update :ring-fills merge fills))
         (cond-> (seq definitions) (update :alternative-definitions (fnil into []) definitions))
         (cond-> (seq schemes) (update :schemes merge schemes))
         (cond-> (seq opacity) (update :group-opacity merge opacity))
         (cond-> (or (:cdx-source fragment) (seq (:cdx-imports fragment)))
           (update :cdx-imports (fnil conj []) (cond-> {:document fragment :ids ids :offset offset}
                                                (import-style-mode fragment) (assoc :inherit-drawing-style? true)
                                                (seq shared) (assoc :shared shared))))
         (cond-> (empty? (:nodes document)) (assoc :mol-chiral (:mol-chiral fragment 0)))
         (assoc :records (into (vec (drawing-records document))
                               (map #(update % :nodes (fn [nodes] (into #{} (keep node-id) nodes)))) records))
         (update :warnings (fnil into [])
                 (map (fn [warning]
                        (cond-> warning (:items warning)
                          (update :items #(set (keep (fn [[kind id]] (when-let [new-id (ids [kind id])] [kind new-id])) %)))))
                      (:warnings fragment))))
     (into #{} (keep (fn [[kind :as item]] (when (#{:nodes :bonds :objects} kind) [kind (ids item)]))) entities)
     ids]))
