(ns molsketch-cljs.formats.cdx-stereo
  "Translate enhanced stereo between document-wide groups and native connection tables."
  (:require [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.model :as m]))

(def codes {:absolute 1 :or 2 :and 3})

(defn native-group [atom]
  (let [type (cdx/integer (get-in atom [:properties 0x446] [0]) false)
        number (cdx/integer (get-in atom [:properties 0x447] [0]) false)]
    (case type
      1 [:absolute]
      2 (when (pos? number) [:or number])
      3 (when (pos? number) [:and number])
      nil)))

(defn fragments [tree]
  (filter #(= 0x8003 (:tag %)) (source/objects tree)))

(defn atom-children [fragment]
  (filter #(= 0x8004 (:tag %)) (:children fragment)))

(defn unique-groups [preferences reserved]
  (let [preferred (into reserved (map second) preferences)]
    (first
     (reduce (fn [[result used] [key [type number :as group]]]
               (let [assigned (cond
                                (= type :absolute) group
                                (and (pos? number) (not (used group))) group
                                :else (first (remove #(or (used %) (preferred %))
                                                     (map #(vector type %) (iterate inc 1)))))]
                 [(assoc result key assigned) (conj used assigned)]))
             [{} reserved] preferences))))

(defn read-memberships [tree supported?]
  (let [entries (for [[index fragment] (map-indexed vector (fragments tree))
                      [group atoms] (sort-by key (dissoc (group-by native-group (atom-children fragment)) nil))
                      :let [members (if (= [:absolute] group) (filter supported? atoms)
                                        (when (every? supported? atoms) atoms))]
                      :when (seq members)]
                  [[index group] members])
        assignments (unique-groups (mapv (fn [[[_ group :as key] _]] [key group]) entries) #{})]
    (into {} (for [[key members] entries atom members] [(:id atom) (assignments key)]))))

(defn write-fragment [fragment groups]
  (let [atoms (atom-children fragment)
        modeled (filter #(groups (:id %)) atoms)]
    (if (empty? modeled) fragment
      (let [reserved (into #{} (keep native-group) (remove #(groups (:id %)) atoms))
            entries (sort-by key (group-by #(groups (:id %)) modeled))
            preferences (mapv (fn [[[type number :as group] members]]
                                (let [old (some (fn [atom]
                                                  (let [original (native-group atom)]
                                                    (when (= type (first original)) original))) members)]
                                  [group (cond
                                           old old
                                           (= type :absolute) group
                                           :else [type (if (<= 1 number 65535) number 0)])]))
                              entries)
            assignments (unique-groups preferences reserved)]
        (update fragment :children
                (fn [children]
                  (mapv (fn [atom]
                          (if-let [[type number] (and (= 0x8004 (:tag atom)) (assignments (groups (:id atom))))]
                            (do
                              (when (and number (> number 65535))
                                (throw (ex-info "Too many enhanced stereo groups in one ChemDraw fragment" {})))
                              (update atom :properties
                                      #(cond-> (assoc (dissoc % 0x447) 0x446 [(codes type)])
                                         number (assoc 0x447 (cdx/bytes number 2)))))
                            atom)) children)))))))

(defn write-memberships [tree document]
  (if (empty? (m/stereo-group-keys document)) tree
    (let [groups (into {} (keep (fn [[id node]] (when-let [group (:stereo-group node)] [id group]))) (:nodes document))
          scopes (into {} (for [[index fragment] (map-indexed vector (fragments tree))
                                atom (atom-children fragment)] [(:id atom) index]))
          locations (reduce-kv (fn [locations id node]
                                 (let [visible (cond-> locations (:stereo-group node)
                                                 (update (:stereo-group node) (fnil conj #{}) (scopes id)))]
                                   (reduce (fn [result group] (update result group (fnil conj #{}) [:abbreviation id]))
                                           visible (m/stereo-group-keys (:abbreviation node)))))
                               {} (:nodes document))
          split? (some (fn [[[type] scopes]] (and (#{:or :and} type) (or (contains? scopes nil) (> (count scopes) 1))))
                       locations)]
      (letfn [(visit [object]
                (cond-> (update object :children #(mapv visit %))
                  (= 0x8003 (:tag object)) (write-fragment groups)))]
        (cond-> (visit tree) split? (assoc :split-stereo-groups true))))))
