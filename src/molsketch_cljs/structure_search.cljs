(ns molsketch-cljs.structure-search
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.generic-substituents :as generic-substituents]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.util :as v]))

(defn- expanded-component [document atoms]
  (let [items (m/molecular-items document atoms)
        visible (m/selected-document document items)]
    (reduce (fn [{:keys [graph] :as prepared} id]
              (let [[graph members] (abbreviations/expand-with-members graph id)]
                (-> prepared (assoc :graph graph)
                    (update :owners into (map #(vector % id)) members))))
            {:graph visible :owners {} :visible-bonds (:bonds visible)}
            (abbreviations/expandable-ids document items))))

(def ^:private match-limit 1000)
(def ^:private generic-error "Find Structure cannot match these generic groups: ")

(defn- match-options [substituents]
  ;; A symmetric scaffold can have different substituent predicates at its ends.
  (js/JSON.stringify #js {:useChirality true :useEnhancedStereo true :maxMatches (inc match-limit)
                         :uniquify (empty? substituents)}))

(defn- formal-charges [molecule]
  (mapv #(:chg % 0) (chemistry/molecule-atoms molecule)))

(defn- query-graph? [graph]
  (boolean (or (some (some-fn :query-order :topology) (vals (:bonds graph)))
               (some (some-fn :element-list :ring-bond-count :unsaturation :substitution-count :hydrogen-query)
                     (vals (:nodes graph))))))

(defn- molecule-json [^js molecule]
  (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true))

(defn- query-extension [data]
  (first (keep-indexed #(when (= "rdkitQueries" (:name %2)) %1)
                       (get-in data [:molecules 0 :extensions]))))

(defn- query-atom-data [^js toolkit pattern]
  (let [^js predicate (.get_qmol toolkit pattern)]
    (try
      (let [data (molecule-json predicate)]
        (get-in data [:molecules 0 :extensions (query-extension data) :atomQueries 0]))
      (finally (.delete predicate)))))

(defn- flatten-atom-lists [predicate]
  ;; RDKit can write a long CTfile element list as nested binary disjunctions
  ;; that its JSON reader rejects. Flatten only equivalent disjunctions.
  (walk/postwalk (fn [part]
                   (if (= "AtomOr" (:descr part))
                     (update part :children
                             (fn [children]
                               (into []
                                     (mapcat #(if (and (= "AtomOr" (:descr %)) (not (:negated %)))
                                                (:children %)
                                                [%]))
                                     children)))
                     part))
                 predicate))

(defn- search-charges [graph query]
  (let [charges (formal-charges query)]
    (if graph
      (mapv (fn [[_ node] charge]
              (if (:element-list node) (:charge node) charge))
            (sort-by key (:nodes graph)) charges)
      charges)))

(defn- substitution-predicate [toolkit document id {:keys [exact maximum minimum as-drawn]}]
  (let [exact (if as-drawn (atom-query/heavy-degree document id) exact)
        constraints (cond-> []
                      (some? exact) (conj (str "D" exact))
                      (some? maximum) (conj (str "D{-" maximum "}"))
                      minimum (conj (str "D{" minimum "-}")))
        predicate (query-atom-data toolkit (str "[" (str/join "&" constraints) "]"))]
    (walk/postwalk (fn [part]
                     (if (string? (:descr part))
                       ;; Count non-hydrogen neighbours even if an isotope remains explicit in the target graph.
                       (update part :descr str/replace "AtomExplicitDegree" "AtomHeavyAtomDegree")
                       part)) predicate)))

(defn- use-search-query [toolkit graph input f]
  (let [atoms (keep-indexed (fn [index [id node]]
                              (let [spiro? (= :four-or-more (:ring-bond-count node))
                                    saturated? (= :saturated (:unsaturation node))
                                    substitution (:substitution-count node)
                                    hydrogen-query (:hydrogen-query node)]
                                (when (or spiro? saturated? substitution hydrogen-query)
                                  {:index index :id id :spiro? spiro? :saturated? saturated?
                                   :substitution substitution :hydrogen-query hydrogen-query})))
                            (sort-by key (:nodes graph)))]
    (rdkit/use-molecule toolkit input
      (fn [query]
        (if (seq atoms)
          (let [data (update-in (molecule-json query) [:molecules 0] dissoc :conformers)
                minimum (when (some :spiro? atoms) (query-atom-data toolkit "[x{4-}]"))
                path [:molecules 0 :extensions (query-extension data) :atomQueries]
                data (reduce (fn [data {:keys [index spiro? saturated? id substitution hydrogen-query]}]
                               (let [substitution (when substitution (substitution-predicate toolkit graph id substitution))
                                     drawn-hydrogens (when hydrogen-query
                                                       (- (count (m/neighbours graph id)) (atom-query/heavy-degree graph id)))]
                                 (update-in data (conj path index)
                                          (fn [predicate]
                                            (walk/postwalk
                                             (fn [part]
                                               (cond
                                                 ;; RDKit reads MDL's r4 code as exactly four.
                                                 (and spiro? (= "AtomRingBondCount" (:descr part)) (= 4 (:val part))) minimum
                                                 (and saturated? (= "AtomUnsaturated" (:descr part))) (assoc part :negated true)
                                                 (and substitution (= "AtomExplicitDegree" (:descr part))) substitution
                                                 ;; Include explicit target hydrogens, then account for those already drawn in the query.
                                                 (and hydrogen-query (#{"AtomImplicitHCount" "less_AtomImplicitHCount"} (:descr part)))
                                                 (-> part (update :descr str/replace "ImplicitHCount" "HCount")
                                                     (update :val + drawn-hydrogens))
                                                 :else part))
                                             predicate)))))
                             (update-in data path #(mapv flatten-atom-lists %))
                             atoms)]
            (rdkit/use-molecule toolkit (js/JSON.stringify (clj->js data)) f))
          (f query))))))

(defn- substituent-queries [graph classes]
  (into []
        (keep-indexed
         (fn [index [id node]]
           (let [{:keys [elements generic-names exclude?] :as query} (:element-list node)
                 labels (filterv generic-substituents/labels generic-names)]
             (when (seq labels)
               (when (> (count (m/neighbours graph id)) 1)
                 (throw (ex-info "Place each generic substituent at the end of the query fragment" {:atom id})))
               (let [atom-names (remove generic-substituents/labels generic-names)]
                 (when (some (complement classes) atom-names)
                   (chemistry/expand-generic-atom-list classes generic-error (assoc query :generic-names atom-names)))
                 {:id id :index index :labels labels :exclude? exclude?
                  :elements (into #{} (map atoms/atomic-numbers) (into elements (mapcat classes) atom-names))})))))
        (sort-by key (:nodes graph))))

(defn- query-input [graph mode classes substituents]
  (let [graph (chemistry/check-expanded-graph graph mode)
        whole-groups (into #{} (map :id) substituents)
        expand-list (partial chemistry/expand-generic-atom-list classes generic-error)]
    ;; The temporary MOL supplies predicates that can be replaced in RDKit's query tree.
    (let [all-elements (atoms/element-list (rest atoms/elements) false)
          atom (fn [[id node]]
                 (let [list (cond (whole-groups id) all-elements
                                  (atoms/generic-atom-list? node) (expand-list (:element-list node)))]
                   [id (cond-> node
                         list (assoc :element-list list)
                         (= :saturated (:unsaturation node)) (assoc :unsaturation :unsaturated)
                         (:substitution-count node) (assoc :substitution-count {:exact 1}))]))]
      (molfile/write (assoc (dissoc graph :mol-source) :nodes (into {} (map atom) (:nodes graph)))))))

(defn- expand-substituent-match [target {:keys [atoms bonds]} substituents]
  (let [matched (set atoms)]
    (reduce (fn [result {:keys [index elements labels exclude?]}]
              (let [root (atoms index)
                    empty-part {:atoms #{} :bonds #{}}
                    found (if (elements (get-in target [:elements root])) empty-part
                            (some #(generic-substituents/match target root matched %) labels))]
                (if-let [part (if exclude? (when-not found empty-part) found)]
                  (merge-with into result part)
                  (reduced nil))))
            {:atoms matched :bonds (set bonds)} substituents)))

(defn- match-component [toolkit document component query query-charges substituents options]
  (try
    (let [{:keys [graph owners visible-bonds]} (expanded-component document component)]
      (when-not (query-graph? graph)
        (let [graph (chemistry/check-expanded-graph graph :search)
              atom-ids (vec (sort (keys (:nodes graph))))
              bond-ids (vec (sort (keys (:bonds graph))))
              ;; Terminal R groups keep their bond so neighbouring valence is unchanged.
              unknown (into #{} (filter #(= :* (:elem (get-in graph [:nodes %])))) atom-ids)]
          (rdkit/use-molecule toolkit (molfile/write graph)
            (fn [^js target]
              (let [raw (js/JSON.parse (.get_substruct_matches target query options))
                    matches (when (array? raw) (js->clj raw :keywordize-keys true))
                    charges (formal-charges target)
                    target-graph (when (and (seq matches) (seq substituents))
                                   (generic-substituents/target (molecule-json target)))
                    items (fn [{:keys [atoms] :as hit}]
                            (let [ids (mapv atom-ids atoms)]
                              (when (and (not-any? unknown ids)
                                         (every? true? (map #(or (nil? %1) (= %1 (charges %2))) query-charges atoms)))
                                (when-let [{:keys [atoms bonds]} (if target-graph (expand-substituent-match target-graph hit substituents) hit)]
                                  (into (into #{} (map #(let [id (atom-ids %)] [:nodes (get owners id id)])) atoms)
                                        (comp (map bond-ids) (filter visible-bonds) (map #(vector :bonds %))) bonds)))))]
                {:matches (into [] (keep items) (take match-limit matches))
                 :limited? (> (count matches) match-limit)}))))))
    (catch cljs.core/ExceptionInfo _
      {:skipped 1})))

(defn- ordered-matches [document matches]
  (let [length (get-in document [:style :bond-length] (:bond-length m/default-style))]
    (->> matches distinct
         (map (fn [items]
                (let [bounds (drawing/bounds document (m/selection-nodes document items) [])]
                  {:items items :bounds bounds})))
         (sort-by (fn [{:keys [bounds items]}]
                    (let [[x y] (v/box-center bounds)]
                      [(js/Math.round (/ y length)) x y (sort items)])))
         vec)))

(defn find-matches
  "Find connected substructure occurrences by SMILES or drawn selection."
  [document selection text]
  (let [text (str/trim (or text ""))
        atoms (m/selection-nodes document selection)]
    (.then (rdkit/ready!)
           (fn [toolkit]
             (let [graph (when (str/blank? text)
                           (when-not (seq atoms)
                             (throw (ex-info "Select a molecular fragment or enter SMILES" {})))
                           (:graph (expanded-component document atoms)))
                   drawn-query? (query-graph? graph)
                   classes (when (some atoms/generic-atom-list? (vals (:nodes graph)))
                             (chemistry/generic-atom-classes toolkit))
                   substituents (substituent-queries graph classes)
                   options (match-options substituents)
                   input (if graph
                           (query-input graph (if drawn-query? :ctfile :chemical) classes substituents)
                           text)]
               (use-search-query toolkit graph input
                 (fn [^js query]
                   (let [smiles (.get_smiles query)
                         charges (search-charges graph query)]
                     (when (or (empty? charges) (str/includes? smiles "."))
                       (throw (ex-info "Search for one connected molecular fragment at a time" {})))
                     (let [parts (mapv #(match-component toolkit document % query charges substituents options) (m/components document))]
                       {:matches (ordered-matches document (mapcat :matches parts))
                        :skipped (reduce + (keep :skipped parts))
                        :limited? (boolean (some :limited? parts))
                        :smiles (when-not drawn-query? smiles)
                        :drawn-query? drawn-query?})))))))))
