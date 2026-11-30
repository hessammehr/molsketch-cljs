(ns molsketch-cljs.formats.cdx-literal-labels
  "Carry a literal label and its explicitly assigned atom as a native nickname."
  (:require [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]))

(def ^:private tag-name "/molsketch/literal-atom-label")
(def ^:private tag-bytes (text/utf8 tag-name))
(defn tag-name? [name] (= tag-name name))
(defn tag-bytes? [bytes] (= tag-bytes bytes))

(defn- marker? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(def ^:private atom-chemistry [0x402 0x420 0x421 0x422 0x42b])
(def ^:private other-chemistry [0x403 0x404 0x424 0x425 0x426 0x429 0x42e 0x42f
                                0x431 0x432 0x435 0x436 0x441 0x446])

(defn- property [object code default]
  (if-let [bytes (get-in object [:properties code])] (cdx/integer bytes false) default))

(defn- visit-tree [object edit]
  (edit (cond-> object (seq (:children object)) (update :children #(mapv (fn [child] (visit-tree child edit)) %)))))

(defn candidates [document]
  (into #{} (keep (fn [[id node]] (when (atoms/literal-label-runs node) id))) (:nodes document)))

(defn- projectable? [object node attachments]
  (let [type (property object 0x400 nil)
        props (:properties object)]
    ;; An unspecified imported label does not acquire a carbon identity.
    (and (or (= type 1) (and (nil? type) (contains? props 0x402)))
         (atoms/element-set (:elem node))
         (not-any? node [:tetrahedral-order :stereo-group :attachment-point
                         :ring-bond-count :unsaturation :substitution-count :hydrogen-query])
         (not-any? props other-chemistry)
         (every? #(not= 0x8003 (:tag %)) (:children object))
         (<= (count attachments) 4)
         (every? (comp m/plain-single-bond? val) attachments))))

(defn- project-atom [document object attachments fresh-id]
  (let [{:keys [id properties]} object
        atom (fresh-id)
        [stubs connectors] (reduce (fn [[stubs connectors] [_ bond]]
                                     (let [peer (first (disj (:nodes bond) id))
                                           port (fresh-id)]
                                       [(conj stubs {:id port :tag 0x8004 :children []
                                                     :properties {0x400 (cdx/bytes 12 2)
                                                                  0x200 (cdx/point (get-in document [:nodes peer :pos]))}})
                                        (conj connectors {:id (fresh-id) :tag 0x8005 :children []
                                                          :properties {0x600 (cdx/bytes 1 2)
                                                                       0x604 (cdx/bytes port 4)
                                                                       0x605 (cdx/bytes atom 4)}})]))
                                   [[] []] attachments)
        encode-ids #(vec (mapcat (fn [id] (cdx/bytes id 4)) %))
        ;; ChemDraw pairs outer bonds with inner ports in these two lists.
        multi? (< 1 (count stubs))
        fragment {:id (fresh-id) :tag 0x8003
                  :properties (if multi? {0x505 (encode-ids (map :id stubs))} {})
                  :children (into [{:id atom :tag 0x8004 :children []
                                    :properties (merge {0x402 (cdx/bytes 6 2) 0x200 (properties 0x200)}
                                                       (select-keys properties atom-chemistry))}]
                                  (concat stubs connectors))}
        marker {:id 0 :tag 0x8011 :children [] :properties {0x8 tag-bytes 0xd00 [3 0] 0xd04 [1]}}]
    (-> object
        (update :properties (fn [props]
                              (cond-> (assoc (apply dissoc props atom-chemistry) 0x400 (cdx/bytes 4 2))
                                multi? (assoc 0x431 (encode-ids (map key attachments))))))
        (update :children into [fragment marker]))))

(defn project [tree document]
  (let [ids (candidates document)]
    (if (empty? ids) tree
      (let [last-id (volatile! (source/maximum-id tree))
            projected (volatile! #{})
            fresh-id #(vswap! last-id inc)
            updated (visit-tree tree (fn [{:keys [id tag] :as object}]
                                       (if (and (= 0x8004 tag) (ids id))
                                         (let [attachments (abbreviations/external-bonds document id)]
                                           (if (projectable? object (get-in document [:nodes id]) attachments)
                                             (do (vswap! projected conj id)
                                                 (project-atom document object attachments fresh-id))
                                             object))
                                         object)))]
        (if (seq @projected) (assoc updated :literal-label-nicknames @projected) tree)))))

(defn- recoverable-nickname [{:keys [tag children] :as object}]
  ;; A native edit can turn a tagged label into a real expanded group.
  (when (and (= 0x8004 tag) (= 4 (property object 0x400 0)) (= 1 (count (filter marker? children))))
    (let [[fragment & others] (filter #(= 0x8003 (:tag %)) children)
          {nodes 0x8004 bonds 0x8005} (group-by :tag (:children fragment))
          {stubs true atoms false} (group-by #(= 12 (property % 0x400 0)) nodes)
          [atom] atoms
          root (:id atom)
          stub-ids (set (map :id stubs))]
      (when (and fragment (empty? others) (= 1 (count atoms)) (pos? root)
                 (#{0 1} (property atom 0x400 0)) (get atoms/elements (property atom 0x402 6))
                 (not-any? (:properties atom) (conj other-chemistry 0x439))
                 (every? #(= 0x8006 (:tag %)) (:children atom))
                 (every? #(empty? (:children %)) (concat stubs bonds))
                 (= (count (:children fragment)) (+ (count nodes) (count bonds)))
                 (= (count bonds) (count stub-ids))
                 (every? (fn [bond]
                           (let [ends (set [(property bond 0x604 0) (property bond 0x605 0)])]
                             (and (= 1 (property bond 0x600 1)) (ends root) (some stub-ids ends))))
                         bonds)
                 (= stub-ids (into #{} (comp (mapcat source/references) (filter stub-ids)) bonds)))
        {:atom atom :fragment (:id fragment) :owned (into #{} (keep #(when (pos? (:id %)) (:id %))) (source/objects fragment))}))))

(defn restore [tree]
  (let [objects (source/objects tree)
        nicknames (into {} (keep (fn [object] (when-let [data (recoverable-nickname object)] [(:id object) data]))) objects)]
    (if (empty? nicknames) tree
      (let [hidden (into #{} (mapcat :owned) (vals nicknames))
            external-refs (into #{} (mapcat source/references) (remove #(hidden (:id %)) objects))
            eligible (into {} (remove (fn [[_ {:keys [atom owned]}]] (some external-refs (disj owned (:id atom))))) nicknames)
            restored (visit-tree tree (fn [object]
                                        (if-let [{:keys [atom fragment]} (eligible (:id object))]
                                          (-> object
                                              (update :properties #(merge (apply dissoc % 0x400 0x431 atom-chemistry)
                                                                           {0x402 (cdx/bytes 6 2)}
                                                                           (select-keys (:properties atom) atom-chemistry)))
                                              (update :children #(into [] (remove (fn [child] (or (= fragment (:id child)) (marker? child)))) %)))
                                          object)))]
        (if (empty? eligible) tree
          (reduce-kv (fn [result id {:keys [atom]}]
                       (if (external-refs (:id atom)) (source/replace-reference result (:id atom) id) result))
                     restored eligible))))))

(defn warnings [document tree]
  (let [ids (candidates document)
        protected (:literal-label-nicknames tree)]
    (cond-> []
      (seq protected)
      (conj "Custom atom labels use editable ChemDraw nicknames. ChemDraw may reposition the text. Editable SVG keeps the original layout.")
      (some #(not (contains? protected %)) ids)
      (conj "ChemDraw can discard an atom's identity behind a custom label and move its text. Editable SVG keeps the atom and label."))))
