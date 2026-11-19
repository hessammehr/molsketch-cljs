(ns molsketch-cljs.formats.cdx-reactions
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]))

(def role-tags
  {:reactants 0xc01 :products 0xc02 :pluses 0xc03 :arrows 0xc04
   :above 0xc05 :below 0xc06 :atom-map 0xc00 :manual-map 0xc07 :auto-map 0xc08})

(def separator-tag-prefix "/molsketch/reaction-separator/")
(def separator-tag-bytes (text/utf8 separator-tag-prefix))

(defn separator-tag-name? [name]
  (str/starts-with? name separator-tag-prefix))

(defn separator-tag-bytes? [data]
  (= separator-tag-bytes (vec (take (count separator-tag-bytes) data))))

(defn- separator-tag [object]
  (when (= 0x8011 (:tag object))
    (let [data (get-in object [:properties 0x8])]
      (when (separator-tag-bytes? data)
        (when-let [[_ step position] (re-matches #"([1-9][0-9]{0,9})(?:/([0-9]{1,10}))?"
                                                (apply str (map char (drop (count separator-tag-bytes) data))))]
          {:step step :position (when position (js/Number position))})))))

(defn- separator-tag-tree [suffix]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str separator-tag-prefix suffix)) 0xd00 [3 0] 0xd04 [1]}})

(defn- write-separator-tags [tree schemes]
  (let [tags (reduce (fn [tags {:keys [id arrows pluses]}]
                       (if (seq pluses)
                         (reduce (fn [tags [target suffix]] (update tags target (fnil conj []) suffix))
                                 tags (concat (map #(vector % (str id)) arrows)
                                              (map-indexed #(vector %2 (str id "/" %1)) pluses)))
                         tags)) {} (mapcat val (sort-by key schemes)))]
    (letfn [(visit [{:keys [id tag] :as object}]
              (update object :children (fn [children]
                                         (cond-> (into [] (comp (remove separator-tag) (map visit)) children)
                                           (#{0x8006 0x8007 0x8008 0x8021 0x8027} tag)
                                           (into (map separator-tag-tree) (distinct (tags id)))))))]
      (visit tree))))

(defn project [tree document]
  (let [entries (for [page (source/objects tree) :when (= 0x8001 (:tag page))
                      object (source/objects page)]
                  [object (:id page)])]
    {:pages (into {} (map (fn [[object page]] [(:id object) page])) entries)
     :molecules (into {} (keep (fn [[{:keys [tag id] :as object} _]]
                                 (when (#{0x8002 0x8003} tag)
                                   (let [atoms (into [] (comp (map :id) (filter (:nodes document))) (source/objects object))]
                                     (when (seq atoms) [id {:tag tag :atoms (vec (sort atoms))}]))))) entries)
     :objects (into {} (keep (fn [[{:keys [id properties]} _]]
                               (let [rendered (if-let [superseded (get properties 0x13)] (cdx/integer superseded false) id)]
                                 (when (get-in document [:objects rendered]) [id rendered])))) entries)
     :nodes (:nodes document)}))

(defn native-ids [step role]
  (mapv #(cdx/integer (vec %) false) (partition 4 (get-in step [:properties (role-tags role)]))))

(defn read-step [index step]
  (let [{:keys [molecules objects nodes]} index
        condition (fn [id] (if-let [atoms (get-in molecules [id :atoms])] {:atoms atoms}
                              (when-let [object (objects id)] {:object object})))
        readers [[m/reaction-molecule-roles #(get-in molecules [% :atoms])]
                 [m/reaction-object-roles objects] [m/reaction-condition-roles condition]]
        annotations (for [role m/reaction-map-roles :let [ids (native-ids step role)]]
                      [role (when (and (even? (count ids)) (every? nodes ids)) (mapv vec (partition 2 ids)))])
        model (into {:id (:id step)} (concat (for [[roles reader] readers role roles]
                                               [role (mapv reader (native-ids step role))]) annotations))]
    (when (and (seq (:arrows model)) (or (seq (:reactants model)) (seq (:products model)))
               (every? some? (vals model)) (every? #(every? some? %) (vals (dissoc model :id))))
      model)))

(defn- restore-separators [tree document index schemes]
  (let [marks (for [{:keys [id children]} (source/objects tree)
                    :let [rendered (get-in index [:objects id])
                          object (get-in document [:objects rendered])]
                    :when (or (= :arrow (:kind object)) (reactions/plus-sign? object))
                    child children :let [{:keys [step position] :as tag} (separator-tag child)]
                    :when (and tag (= (some? position) (reactions/plus-sign? object)))]
                (assoc tag :object rendered :key [(get-in index [:pages id]) step]))
        arrow-marks (group-by :object (remove :position marks))
        pluses (group-by :key (filter :position marks))
        claims (distinct (for [{:keys [id arrows]} (mapcat val schemes)
                               arrow arrows marker (get arrow-marks arrow)]
                           [(:key marker) id]))
        owners (group-by first claims)
        assignments (group-by second (keep #(when (= 1 (count %)) (first %)) (vals owners)))]
    (:schemes
     (m/map-scheme-steps (assoc document :schemes schemes)
                         (fn [{:keys [id] :as step}]
                           (let [[assignment] (assignments id)
                                 matches (distinct (map (juxt :position :object) (pluses (first assignment))))]
                             ;; An explicit entry wins. Duplicate native artwork can copy a tag;
                             ;; only restore a relationship that identifies one step and one sign per slot.
                             (cond-> step
                               (and (empty? (:pluses step)) (= 1 (count (assignments id)))
                                    (seq matches) (apply distinct? (map first matches))
                                    (apply distinct? (map second matches)))
                               (assoc :pluses (mapv second (sort-by first matches))))))))))

(defn read-schemes [tree document]
  (when-let [schemes (seq (filter #(= 0x800d (:tag %)) (source/objects tree)))]
    (let [index (project tree document)]
      (restore-separators tree document index
                          (into {} (keep (fn [{:keys [id children]}]
                                           (let [steps (mapv #(when (= 0x800e (:tag %)) (read-step index %)) children)]
                                             (when (and (seq steps) (every? some? steps)) [id steps])))) schemes)))))

(defn participant-ids [index atoms]
  (let [molecules (:molecules index)
        exact (sort-by (fn [[id {:keys [tag]}]] [(if (= tag 0x8003) 0 1) id])
                       (filter (fn [[_ molecule]] (= atoms (:atoms molecule))) molecules))]
    (if-let [[id _] (first exact)] [id]
      (let [wanted (set atoms)
            fragments (sort (keep (fn [[id {:keys [tag atoms]}]]
                                    (when (and (= tag 0x8003) (every? wanted atoms)) id)) molecules))
            represented (mapcat #(get-in molecules [% :atoms]) fragments)]
        (if (and (= (count atoms) (count represented)) (= wanted (set represented))) fragments
          (throw (ex-info "A reaction participant does not match a complete ChemDraw fragment" {:atoms atoms})))))))

(defn step-tree [index step original]
  (if (and original (= step (read-step index original))) original
    (let [participant #(participant-ids index %)
          condition #(if-let [atoms (:atoms %)] (participant atoms) [(:object %)])
          writers [[m/reaction-molecule-roles #(mapcat participant %)]
                   [m/reaction-object-roles identity] [m/reaction-condition-roles #(mapcat condition %)]
                   [m/reaction-map-roles #(mapcat identity %)]]
          properties (into {} (for [[roles encode] writers role roles :let [ids (seq (encode (get step role)))] :when ids]
                                [(role-tags role) (vec (mapcat #(cdx/bytes % 4) ids))]))]
      (update (or original {:tag 0x800e :id (:id step) :children []}) :properties
              #(merge (apply dissoc % (vals role-tags)) properties)))))

(defn write-schemes [tree document old-schemes arrange]
  (let [schemes (:schemes (m/retain-schemes document))]
    (if-not (or (seq schemes) (seq old-schemes)) (arrange tree)
      (let [originals (into {} (keep #(when (and (= 0x800d (:tag %)) (contains? old-schemes (:id %))) [(:id %) %]))
                            (source/objects tree))
            templates (into {} (map (juxt :id identity)) (mapcat :children (vals originals)))
            without-schemes (fn without-schemes [object]
                              (update object :children #(into [] (comp (remove (fn [child] (originals (:id child))))
                                                                            (map without-schemes)) %)))
            arranged (arrange (without-schemes tree))
            index (project arranged document)
            output (for [[id steps] (sort-by key schemes)
                         :let [original (originals id)
                               slots (vec (sort (keep :xml-index (:children original))))
                               children (mapv (fn [i step]
                                                (let [child (dissoc (step-tree index step (templates (:id step))) :xml-index)]
                                                  (if-let [slot (get slots i)] (assoc child :xml-index slot) child)))
                                              (range) steps)
                               pages (set (map (:pages index) (mapcat source/references children)))]]
                     (do
                       (when-not (and (= 1 (count pages)) (some? (first pages)))
                         (throw (ex-info "A reaction scheme must fit on one ChemDraw page" {:scheme id})))
                       [(first pages)
                        (-> (or original {:tag 0x800d :id id :properties {}})
                            (assoc :children children) (dissoc :xml-index))]))
            by-page (group-by first output)]
        (letfn [(visit [object]
                  (if (= 0x8001 (:tag object))
                    (update object :children into (map second (by-page (:id object))))
                    (update object :children #(mapv visit %))))]
          (write-separator-tags (visit arranged) schemes))))))
