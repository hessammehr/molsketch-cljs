(ns molsketch-cljs.formats.cdx-groups
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]))

(def ^:private prefix "/molsketch/reaction-artwork-group/1/")
(def ^:private prefix-bytes (text/utf8 prefix))

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [data] (= prefix-bytes (vec (take (count prefix-bytes) data))))

(defn- marker? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- marker [id size ordinal]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str prefix id "/" size "/" ordinal))
                0xd00 [3 0] 0xd04 [1]}})

(defn- membership [object]
  (when (marker? object)
    (let [payload (drop (count prefix-bytes) (get-in object [:properties 0x8]))]
      (when (<= (count payload) 32)
        (when-let [[_ group size ordinal]
                   (re-matches #"([1-9][0-9]{0,9})/([1-9][0-9]{0,9})/(0|[1-9][0-9]{0,9})"
                               (apply str (map char payload)))]
          (let [[group size ordinal] (map js/Number [group size ordinal])]
            (when (and (<= group 0xffffffff) (<= 2 size) (< ordinal size))
              [group size ordinal])))))))

(defn read-groups [tree document]
  (reduce (fn [groups [item path]]
            (loop [groups groups child item path path]
              (if (seq path)
                (let [path (subvec path 0 (- (count path) 2))
                      {:keys [tag id]} (get-in tree path)]
                  (if (and (= tag 0x8002) (pos? id))
                    (recur (update groups id (fnil conj #{}) child) [:groups id] path)
                    (recur groups child path))) groups)))
          {} (for [kind [:nodes :bonds :objects] [id entity] (kind document)] [[kind id] (:cdx-path entity)])))

(defn- page-at [tree path]
  (loop [length 2]
    (when (<= length (count path))
      (let [parent (subvec path 0 length)]
        (if (= 0x8001 (:tag (get-in tree parent))) parent
          (recur (+ length 2)))))))

(defn restore [tree document]
  ;; Read the canonical visible objects. ChemDraw can copy an arrow's tags to
  ;; the legacy graphic that shadows it in the file.
  (let [tagged (for [item (m/all-items document)
                     :let [path (:cdx-path (get-in document item))]
                     tag (:children (get-in tree path))
                     :let [[id size ordinal] (membership tag)
                           page (when id (page-at tree path))]
                     :when page]
                 {:group [page id] :size size :ordinal ordinal :item item})
        cohorts (group-by :group tagged)
        complete (keep (fn [[[page id] members]]
                         (let [size (:size (first members))
                               items (into #{} (map :item) members)]
                           (when (and (= size (count members) (count items)
                                         (count (into #{} (map :ordinal) members)))
                                      (every? #(= size (:size %)) members))
                             {:page page :id id :items items})))
                       cohorts)
        occupied (when (seq complete) (into #{} (map :id) (source/objects tree)))
        [document changed?]
        (reduce (fn [[doc changed?] {:keys [id items]}]
                  (let [layout (:groups doc)
                        members (groups/roots layout items)]
                    ;; A later native edit can delete, duplicate, or regroup artwork.
                    ;; Recover only a full group whose current roots match exactly.
                    (cond
                      (not= items (groups/expand layout members)) [doc true]
                      (= 1 (count members)) [doc changed?]
                      :else (let [id (if (or (occupied id) (contains? layout id)) (m/next-id doc) id)]
                              [(-> doc (assoc-in [:groups id] members) (update :last-id max id)) changed?]))))
                [document (not= (count complete) (count cohorts))]
                (sort-by (juxt (comp count :items) :page :id) complete))]
    (cond-> document
      changed? (update :warnings (fnil conj [])
                       {:kind :changed-reaction-artwork-group
                        :message "Some reaction artwork groups could not be restored after their members changed in ChemDraw."}))))

(defn- item-of [object present]
  (let [kind (or (source/visible-kind object) (when (= 0x8002 (:tag object)) :objects))
        item [kind (:id object)]]
    (present item)))

(defn visible-items [object present]
  (if-let [item (item-of object present)] [item]
    (when-not (source/visible-kind object)
      (mapcat #(visible-items % present) (:children object)))))

(defn page-contents [page known]
  (letfn [(collect [contents object lineage]
            (let [id (:id object)]
              (if (and (= 0x8002 (:tag object)) (known id))
                (reduce #(collect %1 %2 (conj lineage id)) (assoc-in contents [:existing id] [object (peek lineage)])
                        (:children object))
                (update contents :objects conj {:object object :lineage lineage}))))]
    (reduce #(collect %1 %2 []) {:existing {} :objects []} (:children page))))

(defn arrange-page [page group-ids parent known present used]
  (let [{:keys [existing objects]} (page-contents page known)
        parent-id #(second (parent [:groups %]))
        ancestry #(take-while some? (iterate parent-id %))
        entries (mapv (fn [order {:keys [object lineage]}]
                        (let [owners (set (map (comp second parent) (visible-items object present)))
                              owner (if (seq owners) (first owners) (last (filter group-ids lineage)))]
                          (when (> (count owners) 1)
                            (throw (ex-info "A group divides a ChemDraw fragment. Keep the complete fragment in one group."
                                            {:fragment (:id object)})))
                          {:order order :owner owner :object (cond-> object (not= owner (peek lineage)) (dissoc :xml-index))}))
                      (range) objects)
        group-order (reduce (fn [positions {:keys [order owner]}]
                              (reduce #(update %1 %2 (fnil min order) order) positions (ancestry owner))) {} entries)
        by-owner (group-by :owner entries)
        child-groups (group-by parent-id (keys group-order))]
    (when (some @used (keys group-order))
      (throw (ex-info "A ChemDraw group must fit on one page" {})))
    (swap! used into (keys group-order))
    (letfn [(children [owner]
              (mapv :object (sort-by :order
                 (into (get by-owner owner [])
                       (map (fn [id]
                              (let [[template old-owner] (existing id)
                                    group (or template {:tag 0x8002 :id id :properties {}})]
                                {:order (group-order id)
                                 :object (-> group (assoc :children (children id))
                                             (update :properties dissoc 0x204)
                                             (cond-> (not= old-owner owner) (dissoc :xml-index)))}))) (get child-groups owner)))))]
      (assoc page :children (children nil)))))

(defn write-groups [tree before groups present]
  (if (= (or before {}) (or groups {})) tree
    (let [group-ids (set (keys groups))
          known (into group-ids (keys before))
          removed (remove group-ids (keys before))
          parent (groups/parent-index groups)
          used (atom #{})]
      (when (some (set removed) (mapcat source/references (source/objects tree)))
        (throw (ex-info "ChemDraw metadata refers to a removed group. Keep the referenced group for this export." {})))
      (letfn [(visit [object]
                (if (= 0x8001 (:tag object)) (arrange-page object group-ids parent known present used)
                  (update object :children #(mapv visit %))))]
        (let [result (visit tree)]
          (when (some #(not (@used %)) group-ids)
            (throw (ex-info "A group contains artwork outside a ChemDraw page" {})))
          result)))))

(defn- reaction-group-chains [document]
  (when (seq (:groups document))
    (let [parents (groups/parent-index (:groups document))]
      (for [step (mapcat val (:schemes document))
            :let [roles (reactions/atom-roles step)
                  atoms (map #(vector :nodes %) (apply set/union roles))]
            :when (every? seq roles)
            arrow (:arrows step)
            :let [group (groups/common-parent parents (cons [:objects arrow] atoms))]
            :when group]
        (map second (cons group (groups/parent-chain parents group)))))))

(defn reaction-group-ids [document]
  (into #{} cat (reaction-group-chains document)))

(defn projected-group-ids [tree]
  (into #{} (keep (comp first membership)) (source/objects tree)))

(defn- plain-group? [{:keys [properties xml children]}]
  (and (every? #{0x204} (keys properties))
       (every? #{"id" "BoundingBox"} (keys (:attrs xml)))
       (every? #(or (and (string? %) (str/blank? %)) (and (map? %) (contains? % :object))) (:children xml))
       (not-any? #(= 0x8011 (:tag %)) children)))

(defn- promote [object children projected]
  ;; Preserve the position of imported wrappers among XML-only siblings.
  (let [slots (into {} (keep (fn [child]
                              (when (and (= 0x8002 (:tag child)) (projected (:id child)))
                                (when-let [index (:xml-index child)]
                                  [index (mapv #(vector index %) (range (count (:children child))))])))) children)]
    (cond-> (assoc object :children
                   (into [] (mapcat (fn [child]
                                     (if (and (= 0x8002 (:tag child)) (projected (:id child)))
                                       (if-let [indices (slots (:xml-index child))]
                                         (map #(assoc %1 :xml-index %2) (:children child) indices)
                                         (map #(dissoc % :xml-index) (:children child)))
                                       [child]))) children))
      (seq slots)
      (update-in [:xml :children]
                 #(into [] (mapcat (fn [entry]
                                    (if-let [indices (slots (:object entry))]
                                      (map (fn [index] {:object index}) indices)
                                      [entry]))) %)))))

(defn project
  "Expose reaction participants to ChemDraw while retaining Molsketch's groups."
  [tree document]
  (let [layout (:groups document)
        chains (seq (reaction-group-chains document))]
    (if (or (identical? tree (get-in document [:cdx-source :tree]))
            (and (empty? chains) (not-any? marker? (source/objects tree))))
      tree
      (let [objects (source/objects tree)
            wrappers (into {} (keep (fn [{:keys [tag id] :as obj}]
                                      (when (and (= tag 0x8002) (contains? layout id)) [id obj]))) objects)
            references (into #{} (mapcat source/references) objects)
            present (m/all-items document)
            carriers (frequencies (keep #(item-of % present) objects))
            leaves (into {} (map (fn [id] [id (vec (sort (groups/leaves layout [:groups id])))]))
                         (into #{} cat chains))
            safe? (fn [id]
                    (and (not (references id))
                         (if-let [wrapper (wrappers id)] (plain-group? wrapper) true)
                         (<= 2 (count (layout id)))
                         (every? #(= 1 (carriers %)) (leaves id))))
            projected (into #{} cat (filter #(every? safe? %) chains))
            by-item (reduce (fn [tags id]
                              (reduce-kv #(update %1 %3 (fnil conj []) (marker id (count (leaves id)) %2))
                                         tags (leaves id)))
                            {} (sort projected))
            returning (set/difference (set/intersection (set (keys layout)) (projected-group-ids tree))
                                      (set (keys wrappers)) projected)
            ;; If the chemistry is unlinked, an ordinary native group is safe again.
            tree (if (seq returning)
                   (let [before (select-keys layout (keys wrappers))]
                     (write-groups tree before (merge before (select-keys layout returning)) present))
                   tree)]
        (letfn [(visit [object]
                  (let [children (into [] (comp (remove marker?) (map visit)) (:children object))]
                    (-> (promote object children projected)
                        (update :children into (by-item (item-of object present))))))]
          (let [result (visit tree)]
            (if (= tree result) tree result)))))))
