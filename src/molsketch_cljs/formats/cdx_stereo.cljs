(ns molsketch-cljs.formats.cdx-stereo
  "Translate enhanced stereo between document-wide groups and native connection tables."
  (:require [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]))

(def codes {:absolute 2 :or 3 :and 4})
(def xml-names {0 "Unspecified" 1 "None" 2 "Absolute" 3 "Or" 4 "And"})
(def marker-name (text/utf8 "enhancedstereo"))
(def descriptor-name (text/utf8 "stereo"))
(def atom-descriptors {0 "U" 1 "N" 2 "R" 3 "S" 4 "r" 5 "s" 6 "u"})
(def bond-descriptors {0 "U" 1 "N" 2 "E" 3 "Z"})
(def ^:private legacy-marker-name (into [0 0] marker-name))

(defn marker? [object]
  (and (= 0x8011 (:tag object))
       (#{marker-name legacy-marker-name} (get-in object [:properties 0x8]))))

(defn descriptor? [object]
  (and (= 0x8011 (:tag object))
       (= descriptor-name (get-in object [:properties 0x8]))))

(defn- type-code [atom]
  (cdx/integer (get-in atom [:properties 0x446] [0]) false))

(defn- group-number [atom]
  (cdx/integer (get-in atom [:properties 0x447] [0]) false))

(defn native-group [atom]
  (let [number (group-number atom)]
    (case (type-code atom)
      2 [:absolute]
      3 (when (pos? number) [:or number])
      4 (when (pos? number) [:and number])
      nil)))

(defn fragments [tree]
  (filter #(= 0x8003 (:tag %)) (source/objects tree)))

(defn atom-children [fragment]
  (filter #(= 0x8004 (:tag %)) (:children fragment)))

(defn- legacy-binary-atom? [atom]
  (let [code (type-code atom)
        number (group-number atom)
        old-label (m/stereo-group-label (case code
                                        1 [:absolute]
                                        2 [:or number]
                                        3 [:and number]
                                        nil))]
    (or (and (= 2 code) (pos? number))
        (and old-label
             (some (fn [tag]
                     (and (= legacy-marker-name (get-in tag [:properties 0x8]))
                          (some (fn [child]
                                  (let [data (get-in child [:properties 0x700])
                                        label (text/utf8 old-label)]
                                    (and (<= (count label) (count data))
                                         (= label (subvec data (- (count data) (count label)))))))
                                (:children tag))))
                   (:children atom))))))

(defn- update-stereo-property [object tag value]
  (cond-> (assoc-in object [:properties tag] value)
    (= (get-in object [:properties tag]) (get-in object [:xml :properties tag]))
    (assoc-in [:xml :properties tag] value)))

(defn normalize-tree [tree]
  ;; Older Molsketch files used shifted values and styled marker names.
  ;; A named CDXML attribute or an old binary marker identifies the old encoding.
  (letfn [(visit [object legacy?]
            (let [legacy? (if (= 0x8003 (:tag object))
                            (some #(and (nil? (:xml %)) (legacy-binary-atom? %)) (atom-children object))
                            legacy?)
                  named-type (get-in object [:xml :attrs "EnhancedStereoType"])
                  code (type-code object)
                  object (cond
                           (and (= 0x8004 (:tag object)) (<= 1 code 3)
                                (or legacy? (= named-type (xml-names (inc code)))))
                           (update-stereo-property object 0x446 [(inc code)])
                           (and (marker? object) (= legacy-marker-name (get-in object [:properties 0x8])))
                           (update-stereo-property object 0x8 marker-name)
                           :else object)
                  children (mapv #(visit % legacy?) (:children object))]
              (if (= children (:children object)) object (assoc object :children children))))]
    (when tree (visit tree false))))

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
