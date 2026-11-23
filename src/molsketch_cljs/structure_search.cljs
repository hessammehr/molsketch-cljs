(ns molsketch-cljs.structure-search
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [molsketch-cljs.abbreviations :as abbreviations]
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
               (some (some-fn :element-list :ring-bond-count :unsaturation) (vals (:nodes graph))))))

(defn- molecule-json [^js molecule]
  (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true))

(defn- query-extension [data]
  (first (keep-indexed #(when (= "rdkitQueries" (:name %2)) %1)
                       (get-in data [:molecules 0 :extensions]))))

(defn- minimum-ring-bonds [^js toolkit]
  (let [^js predicate (.get_qmol toolkit "[x{4-}]")]
    (try
      (let [data (molecule-json predicate)]
        (get-in data [:molecules 0 :extensions (query-extension data) :atomQueries 0]))
      (finally (.delete predicate)))))

(defn- use-search-query [toolkit graph input f]
  (let [atoms (keep-indexed (fn [index [_ node]]
                              (let [spiro? (= :four-or-more (:ring-bond-count node))
                                    saturated? (= :saturated (:unsaturation node))]
                                (when (or spiro? saturated?) [index spiro? saturated?])))
                            (sort-by key (:nodes graph)))]
    (rdkit/use-molecule toolkit input
      (fn [query]
        (if (seq atoms)
          (let [data (update-in (molecule-json query) [:molecules 0] dissoc :conformers)
                minimum (when (some second atoms) (minimum-ring-bonds toolkit))
                path [:molecules 0 :extensions (query-extension data) :atomQueries]
                data (reduce (fn [data [index spiro? saturated?]]
                               (update-in data (conj path index)
                                          (fn [predicate]
                                            (walk/postwalk
                                             (fn [part]
                                               (cond
                                                 ;; RDKit reads MDL's r4 code as exactly four.
                                                 (and spiro? (= "AtomRingBondCount" (:descr part)) (= 4 (:val part))) minimum
                                                 (and saturated? (= "AtomUnsaturated" (:descr part))) (assoc part :negated true)
                                                 :else part))
                                             predicate))))
                             data atoms)]
            (rdkit/use-molecule toolkit (js/JSON.stringify (clj->js data)) f))
          (f query))))))

(defn- query-input [graph mode]
  (let [graph (chemistry/check-expanded-graph graph mode)]
    ;; The MOL query is temporary. Negate the native unsaturation predicate
    ;; before handing the query to RDKit's matcher.
    (molfile/write (update graph :nodes update-vals
                           #(cond-> % (= :saturated (:unsaturation %)) (assoc :unsaturation :unsaturated))))))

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
                              (when (and (not-any? unknown ids) (= query-charges (mapv charges atoms)))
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
                           (query-input graph (if drawn-query? :ctfile :chemical))
                           text)]
               (use-search-query toolkit graph input
                 (fn [^js query]
                   (let [smiles (.get_smiles query)
                         charges (formal-charges query)]
                     (when (or (empty? charges) (str/includes? smiles "."))
                       (throw (ex-info "Search for one connected molecular fragment at a time" {})))
                     (let [parts (mapv #(match-component toolkit document % query charges) (m/components document))]
                       {:matches (ordered-matches document (mapcat :matches parts))
                        :skipped (reduce + (keep :skipped parts))
                        :limited? (boolean (some :limited? parts))
                        :smiles (when-not drawn-query? smiles)
                        :drawn-query? drawn-query?})))))))))
