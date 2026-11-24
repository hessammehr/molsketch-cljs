(ns molsketch-cljs.structure-search
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.molfile :as molfile]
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
(def ^:private match-options
  (js/JSON.stringify #js {:useChirality true :useEnhancedStereo true :maxMatches (inc match-limit)}))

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

(def ^:private generic-atom-probe
  (delay (molfile/write-v2000
          (assoc m/blank :nodes (into {} (map-indexed (fn [index label]
                                                        [(inc index) {:elem (keyword label) :pos [0 0]}])
                                                      atoms/ctfile-generic-atoms))))))

(defn- query-elements [{:keys [descr negated val children]}]
  (let [listed (case descr
                 "AtomAtomicNum" (if-let [element (get atoms/elements val)] #{element} #{})
                 "AtomOr" (into #{} (mapcat query-elements) children)
                 (throw (ex-info "Could not read the toolkit's generic atom definition" {:predicate descr})))]
    (if negated (set/difference atoms/element-set listed) listed)))

(defn- generic-atom-classes [toolkit]
  (rdkit/use-molecule toolkit @generic-atom-probe
    (fn [query]
      (let [data (molecule-json query)
            predicates (get-in data [:molecules 0 :extensions (query-extension data) :atomQueries])]
        (zipmap atoms/ctfile-generic-atoms (map query-elements predicates))))))

(defn- expand-generic-atom-list [classes {:keys [elements generic-names exclude?]}]
  (when-let [unsupported (seq (remove classes generic-names))]
    (throw (ex-info (str "Find Structure cannot match these generic groups: " (str/join ", " unsupported)
                         ". Use A, M, Q or X, or list the elements explicitly.")
                    {:kind :generic-atom-list :names (vec unsupported)})))
  (let [listed (into (set elements) (mapcat classes) generic-names)
        complement (set/difference atoms/element-set listed)
        ;; Keep the smaller side of the same set, but CTfiles need at least one element.
        invert? (and (seq complement) (< (count complement) (count listed)))
        selected (if invert? complement listed)]
    (atoms/element-list (filterv selected atoms/elements) (if invert? (not exclude?) exclude?))))

(defn- search-charges [graph query]
  (let [charges (formal-charges query)]
    (if graph
      (mapv (fn [[_ node] charge]
              (if (atoms/generic-atom-list? node) (:charge node) charge))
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
                             data atoms)]
            (rdkit/use-molecule toolkit (js/JSON.stringify (clj->js data)) f))
          (f query))))))

(defn- query-input [toolkit graph mode]
  (let [graph (chemistry/check-expanded-graph graph mode)
        generic-nodes (filter atoms/generic-atom-list? (vals (:nodes graph)))
        classes (when (seq generic-nodes) (generic-atom-classes toolkit))
        ;; V3000 keeps charge and isotope outside the negated element predicate.
        write (if (some #(or (contains? % :charge) (:isotope %)) generic-nodes)
                molfile/write-v3000 molfile/write)]
    ;; The temporary MOL supplies predicates that can be replaced in RDKit's query tree.
    (write (update (dissoc graph :mol-source) :nodes update-vals
                   #(cond-> % (atoms/generic-atom-list? %) (update :element-list (partial expand-generic-atom-list classes))
                              (= :saturated (:unsaturation %)) (assoc :unsaturation :unsaturated)
                              (:substitution-count %) (assoc :substitution-count {:exact 1}))))))

(defn- match-component [toolkit document component query query-charges]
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
              (let [raw (js/JSON.parse (.get_substruct_matches target query match-options))
                    matches (when (array? raw) (js->clj raw :keywordize-keys true))
                    charges (formal-charges target)
                    items (fn [{:keys [atoms bonds]}]
                            (let [ids (mapv atom-ids atoms)]
                              (when (and (not-any? unknown ids)
                                         (every? true? (map #(or (nil? %1) (= %1 (charges %2))) query-charges atoms)))
                                (into (into #{} (map #(vector :nodes (get owners % %))) ids)
                                      (comp (map bond-ids) (filter visible-bonds) (map #(vector :bonds %))) bonds))))]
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
                   input (if graph
                           (query-input toolkit graph (if drawn-query? :ctfile :chemical))
                           text)]
               (use-search-query toolkit graph input
                 (fn [^js query]
                   (let [smiles (.get_smiles query)
                         charges (search-charges graph query)]
                     (when (or (empty? charges) (str/includes? smiles "."))
                       (throw (ex-info "Search for one connected molecular fragment at a time" {})))
                     (let [parts (mapv #(match-component toolkit document % query charges) (m/components document))]
                       {:matches (ordered-matches document (mapcat :matches parts))
                        :skipped (reduce + (keep :skipped parts))
                        :limited? (boolean (some :limited? parts))
                        :smiles (when-not drawn-query? smiles)
                        :drawn-query? drawn-query?})))))))))
