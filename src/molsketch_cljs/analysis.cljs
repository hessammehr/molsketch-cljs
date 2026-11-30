(ns molsketch-cljs.analysis
  "Refresh the visible values of live ChemDraw analysis captions."
  (:require [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.util :as v]))

(def fields [:formula :exact-mass :average-mass])
(def field-codes (zipmap fields [2 3 4]))
(def ^:private code-fields (zipmap [2 3 4] fields))
(def default-prefixes
  {2 "Chemical Formula: " 3 "Exact Mass: " 4 "Molecular Weight: "})

(defn native-prefixes [tree]
  (reduce-kv (fn [prefixes code default]
               (let [bytes (get-in tree [:properties (+ 0xbb3 code)])]
                 (assoc prefixes code
                        (if (and (>= (count bytes) 2) (= [0 0] (subvec bytes 0 2)))
                          (try (text/decode (subvec bytes 2) 65001)
                               (catch :default _ (text/decode (subvec bytes 2) 10000)))
                          default)))) {} default-prefixes))

(defn- value-ranges [runs rows]
  (let [lines (str/split (captions/text runs) #"\n" -1)]
    (when (= (count rows) (count lines))
      (loop [offset 0 remaining (seq (map vector rows lines)) ranges []]
        (if-let [[[field prefix] line] (first remaining)]
          (let [end (+ offset (count line))]
            (when (str/starts-with? line prefix)
              (let [value (subs line (count prefix))
                    mass (when (not= :formula field) (re-matches #"\d+(?:([.,])(\d{1,12}))?" value))]
                (when (if (= :formula field) (re-matches #"\S+" value) mass)
                  (recur (inc end) (next remaining)
                         (conj ranges {:field field :range [(+ offset (count prefix)) end]
                                       :value value :decimal (second mass) :places (count (nth mass 2 nil))}))))))
          (seq ranges))))))

(defn caption-rows [caption codes prefixes]
  (when (and (seq codes) (every? code-fields codes) (apply distinct? codes))
    (let [rows (mapv (fn [code] [(code-fields code) (prefixes code)]) codes)]
      (when (value-ranges (captions/editing-runs caption) rows) rows))))

(defn- display-mass [mass places decimal]
  ;; A sum such as 45.085 can reach us one binary unit below the decimal tie.
  (cond-> (.toFixed (+ mass (* mass js/Number.EPSILON)) places)
    (= "," decimal) (str/replace "." ",")))

(defn- value-runs [runs {:keys [field range decimal places]} properties]
  (let [old (captions/selected-runs runs range)
        script? #(pos? (bit-and (:face % 0) 96))
        base (-> (or (first (remove script? old)) (first old))
                 (update :face #(bit-and (or % 0) 31)))
        formula? (= :formula field)
        value (if formula? (:formula properties) (display-mass (get properties field) places decimal))
        replacement (cond-> [(assoc base :text value)] formula? captions/expand-script-characters)
        shape #(captions/compact (map (fn [run] {:text (:text run) :face (bit-and (:face run 0) 96)}) %))]
    (if (= (shape old) (shape replacement)) old replacement)))

(def ^:private composition-fields
  [:elem :label :abbreviation :charge :isotope :mass-difference :radical :valence :hydrogen-count
   :hydrogen-query :element-list :generic-nickname :mol-alias :attachment-point :replace-source-atom?
   :ring-bond-count :unsaturation :substitution-count])

(defn- basis-chemistry [document {:keys [atoms]}]
  (let [atom (fn [id] (some-> (get-in document [:nodes id]) (select-keys composition-fields)))
        bonds (into #{} (mapcat #(m/incident-bonds document %)) atoms)]
    [(mapv atom atoms)
     (into #{} (map (fn [bond]
                       (cond-> (select-keys bond [:nodes :order :query-order :topology :abbreviation-ports])
                         (m/dative-bond? bond) (assoc :dative-ends (m/dative-ends bond))))) bonds)
     (into #{} (keep (fn [{:keys [bracket-members]}]
                       (when (some atoms (m/selection-nodes document bracket-members)) bracket-members)))
           (vals (:objects document)))]))

(defn complete-selection [document {:keys [atoms bonds]}]
  (let [selection (m/molecular-items document atoms)]
    (when (and (seq atoms) (every? (:nodes document) atoms)
               (= selection (into (set (map #(vector :nodes %) atoms)) (map #(vector :bonds %) bonds)))
               (every? (fn [atom] (every? #(every? atoms (:nodes %)) (m/incident-bonds document atom))) atoms))
      selection)))

(defn- measured-basis [document selection]
  (let [atoms (into #{} cat (chemistry/property-components document selection))
        items (m/molecular-items document atoms)]
    {:atoms atoms :bonds (into #{} (keep (fn [[kind id]] (when (= :bonds kind) id))) items)}))

(defn add-caption
  "Place measured values at a baseline or in clear space below their molecules."
  [document selection properties {:keys [show pos viewport] :or {show fields}}]
  (when-not (and (seq show) (every? field-codes show) (apply distinct? show))
    (throw (ex-info "Choose at least one distinct formula or mass field" {})))
  (let [{:keys [atoms] :as basis} (measured-basis document selection)
        items (m/molecular-items document atoms)
        _ (when (empty? atoms) (throw (ex-info "Select or draw a molecular structure first" {})))
        prefixes (native-prefixes (get-in document [:cdx-source :tree]))
        rows (mapv #(vector % (prefixes (field-codes %))) (filter (set show) fields))
        row-runs (fn [[field prefix]]
                   (let [value (get properties field)]
                     (into [{:text prefix}]
                           (if (= field :formula) (captions/expand-script-characters [{:text value}])
                             [{:text (display-mass value 2 ".")}]))))
        runs (captions/compact (mapcat identity (interpose [{:text "\n"}] (map row-runs rows))))
        caption {:kind :text :pos [0 0] :text-anchor "middle" :text (captions/text runs) :runs runs
                 :analysis-basis (assoc basis :rows rows :authored? true :whole? true)}
        id (m/next-id document)
        fragment (assoc m/blank :style (:style document) :objects {id caption})
        box (drawing/bounds fragment)
        placement (when-not pos
                    (let [[left _ right bottom] (arrange/bounds document items)
                          gap (/ (get-in document [:style :bond-length]) 2)
                          aim [(/ (+ left right) 2) (+ bottom gap (/ (- (box 3) (box 1)) 2))]]
                      (arrange/nearby-insertion document fragment aim
                                                 (or viewport [-1e12 -1e12 1e12 1e12]))))
        pos (or pos (v/displacement (v/box-center box) (:position placement)))]
    {:document (assoc-in document [:objects id] (assoc caption :pos pos))
     :id id :reveal (:reveal placement)}))

(defn- update-caption [document toolkit {:keys [analysis-basis] :as caption}]
  (let [runs (captions/editing-runs caption)
        ranges (value-ranges runs (:rows analysis-basis))]
    (if-let [selection (and ranges (complete-selection document analysis-basis))]
      (if toolkit
        (try
          (let [properties (chemistry/measure-properties toolkit document selection)
                edited (reduce (fn [runs {:keys [range] :as row}]
                                 (captions/replace-range runs range (value-runs runs row properties)))
                               runs (reverse ranges))]
            (cond-> (dissoc caption :analysis-refresh)
              (not= edited runs) (assoc :text (captions/text edited) :runs edited)
              (not= edited runs) (dissoc :wrap-breaks)))
          (catch :default _ (assoc caption :analysis-refresh :stale)))
        (assoc caption :analysis-refresh :pending))
      (assoc caption :analysis-refresh :stale))))

(defonce ^:private marked (js/WeakMap.))

(defn marked-ids [document]
  (or (.get marked document)
      (let [ids (into [] (keep (fn [[id caption]] (when (get-in caption [:analysis-basis :rows]) id))) (:objects document))]
        (.set marked document ids)
        ids)))

(defn status [document]
  (let [states (into #{} (keep :analysis-refresh) (vals (:objects document)))]
    (cond (states :stale) "Some analysis captions show saved values"
          (states :pending) "Updating analysis captions…")))

(defn warnings [document]
  (when-let [note (status document)] [(str note (when-not (str/ends-with? note "…") "."))]))

(defn pending? [document]
  (some #(= :pending (get-in document [:objects % :analysis-refresh])) (marked-ids document)))

(defn refresh-pending [document]
  (if-let [toolkit (rdkit/loaded)]
    (reduce (fn [doc id]
              (let [caption (get-in document [:objects id])]
                (if (= :pending (:analysis-refresh caption))
                  (assoc-in doc [:objects id] (update-caption document toolkit caption)) doc)))
            document (marked-ids document))
    document))

(defn fail-pending [document]
  (reduce (fn [doc id]
            (if (= :pending (get-in doc [:objects id :analysis-refresh]))
              (assoc-in doc [:objects id :analysis-refresh] :stale) doc))
          document (marked-ids document)))

(defn await-pending [document]
  (if (pending? document)
    (.then (rdkit/ready!) (fn [_] (refresh-pending document)) (fn [_] (fail-pending document)))
    (js/Promise.resolve document)))

(defn- rebind-caption [document original caption]
  (let [old (:analysis-basis original)
        current (:analysis-basis caption)
        seeds (into #{} (comp (filter (:nodes document)) (map #(vector :nodes %))) (:atoms (or current old)))]
    (if (empty? seeds) (dissoc caption :analysis-basis)
      (let [members (measured-basis document seeds)]
        (cond-> (assoc caption :analysis-basis (merge (or current old) members))
          (not= members (select-keys old [:atoms :bonds])) (assoc-in [:analysis-basis :basis-edited?] true))))))

(defn reconcile-captions [before document ids]
  (let [toolkit (rdkit/loaded)]
    (reduce (fn [doc id]
              (let [original (get-in before [:objects id])
                    caption (get-in document [:objects id])
                    basis (:analysis-basis original)
                    current (:analysis-basis caption)]
                (cond
                  (nil? caption) doc
                  (and current (not (:rows current))) doc
                  (and (nil? current) (not= (:text caption) (:text original))) doc
                  (or (not= basis current)
                      (not= (basis-chemistry before basis) (basis-chemistry document basis)))
                  (let [caption (if (:whole? basis) (rebind-caption document original caption) caption)]
                    (assoc-in doc [:objects id] (update-caption document toolkit caption)))
                  :else doc)))
            document ids)))

(defn reconcile [before document]
  (reconcile-captions before document (marked-ids before)))
