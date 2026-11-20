(ns molsketch-cljs.formats.cdx-groups
  (:require [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.groups :as groups]))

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

(defn visible-items [object present]
  (let [kind (source/visible-kind object)
        item [kind (:id object)]]
    (cond
      kind (when (present item) [item])
      (and (= 0x8002 (:tag object)) (present [:objects (:id object)])) [[:objects (:id object)]]
      :else (mapcat #(visible-items % present) (:children object)))))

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
