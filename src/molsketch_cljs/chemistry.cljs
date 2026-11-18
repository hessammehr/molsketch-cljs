(ns molsketch-cljs.chemistry
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.formats.molfile :as molfile]))

(defonce toolkit-promise (atom nil))

(defn ready!
  "Load the same RDKit build in the browser or Node. The browser needs no service."
  []
  (or @toolkit-promise
      (let [promise
            (try
              (if (exists? js/window)
                (if (exists? js/initRDKitModule)
                  (js/initRDKitModule #js {:locateFile (fn [filename]
                                                       (str (js/URL. (str "vendor/" filename) (.-baseURI js/document))))})
                  (js/Promise.reject (js/Error. "The chemistry toolkit has not loaded. Refresh the page and try again.")))
                ((js/require "@rdkit/rdkit")))
              (catch :default error (js/Promise.reject error)))]
        (reset! toolkit-promise (.catch promise (fn [error] (reset! toolkit-promise nil) (throw error)))))))

(defn with-molecule [input f]
  (.then (ready!)
         (fn [^js rdkit]
           (let [^js molecule (.get_mol rdkit input (js/JSON.stringify #js {:removeHs false}))]
             (when-not molecule (throw (ex-info "The chemical structure could not be parsed" {})))
             (try (f molecule) (finally (.delete molecule)))))))

(defn normalize-display [document length]
  (if-let [actual (m/median-bond-length document)]
    (-> (m/normalize-bonds document length)
        (assoc :mol-scale (* (molfile/scale-factor document) (/ length actual)))) document))

(defn read-mol [text]
  (normalize-display (molfile/read text) (:bond-length m/default-style)))

(def ring-parallel-tolerance 0.15)

(defn hexagon-upright-rotation [document ring]
  (when (= 6 (count ring))
    (let [points (mapv #(get-in document [:nodes % :pos]) ring)
          tilts (mapv (fn [[a b]]
                        (let [angle (v/angle (v/displacement a b))]
                          (- (if (neg? angle) -90 90) angle)))
                      (partition 2 1 (conj points (first points))))]
      (some (fn [[a b]]
              (when (and (<= (abs a) 8) (<= (abs b) 8) (<= (abs (- a b)) ring-parallel-tolerance))
                (/ (+ a b) 2)))
            (map vector (take 3 tilts) (drop 3 tilts))))))

(defn orient-generated-rings [document rings]
  (let [corrections (keep (fn [ring]
                            (when-let [angle (hexagon-upright-rotation document ring)]
                              [(first ring) angle])) rings)]
    (if (seq corrections)
      (reduce (fn [doc ids]
                (let [angles (keep (fn [[id angle]] (when (ids id) angle)) corrections)]
                  ;; Conflicting ring axes provide no single upright orientation.
                  (if (and (seq angles) (<= (- (apply max angles) (apply min angles)) ring-parallel-tolerance))
                    (let [rotation (/ (reduce + angles) (count angles))
                          center (v/scale (reduce v/translate [0 0] (map #(get-in doc [:nodes % :pos]) (sort ids)))
                                          (/ 1 (count ids)))]
                      (if (> (abs rotation) 1e-8)
                        (m/transform-selection doc (set (map #(vector :nodes %) ids))
                                               #(v/transform-with-origin (fn [p] (v/rotate-degrees p rotation)) % center))
                        doc))
                    doc)))
              document (m/components document))
      document)))

(defn generated-document [^js molecule length]
  (.set_new_coords molecule true)
  (let [document (normalize-display (molfile/read (.get_molblock molecule)) length)
        data (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true)
        rings (some :atomRings (get-in data [:molecules 0 :extensions]))]
    ;; RDKit indexes the connection table from zero. MOL files start at one.
    (orient-generated-rings document (map #(mapv inc %) rings))))

(defn read-smiles [text]
  (with-molecule (str/trim text)
    (fn [^js molecule]
      (cond-> (generated-document molecule (:bond-length m/default-style))
        (str/includes? text "@") (assoc :mol-chiral 1)))))

(defn simple-label? [{:keys [label elem] :or {elem :C}}]
  (atoms/simple-label? {:label label :elem elem}))

(defn require-chemical-graph [document]
  (let [document (abbreviations/expand-all document)
        unexpanded (keep (fn [[id node]] (when-not (simple-label? node) [id (:label node)])) (:nodes document))]
    (when (some #(= :unsupported-mol (:kind %)) (:warnings document))
      (throw (ex-info "Resolve the unsupported MOL annotations before chemical conversion" {:warnings (:warnings document)})))
    (when (seq unexpanded)
      (throw (ex-info (str "Expand these labels before chemical export: " (str/join ", " (distinct (map second unexpanded))))
                      {:kind :unexpanded-labels :atoms (mapv first unexpanded)})))
    (when-let [warning (first (filter #(or (= :unsupported-chemistry (:kind %)) (:chemical? %)) (:warnings document)))]
      (throw (ex-info (str "Chemical conversion would discard unsupported source chemistry. " (:message warning))
                      {:kind :unsupported-chemistry :warning warning})))
    (when (empty? (:nodes document)) (throw (ex-info "Select or draw a molecular structure first" {})))
    (molfile/validate document)))

(defn smiles-of [^js molecule] (.get_smiles molecule))

(defn smiles-warnings [document]
  (when (some #(#{1 3} (:radical %)) (abbreviations/chemical-nodes document))
    ["SMILES retains radical electron counts but does not distinguish singlet and triplet spin states."]))

(defn write-smiles [document]
  (with-molecule (molfile/write (require-chemical-graph document)) smiles-of))

(defn canonical-smiles [text] (with-molecule text smiles-of))

(defn validate-molecule [document]
  (with-molecule (molfile/write (require-chemical-graph document))
    (fn [^js molecule] {:smiles (.get_smiles molecule) :atoms (.get_num_atoms molecule) :bonds (.get_num_bonds molecule)})))

(defn aromatic-component [document ids]
  (let [part (m/selected-document document (into #{} (map #(vector :nodes %)) ids))
        graph (require-chemical-graph part)
        atoms (vec (sort (keys (:nodes graph))))
        bonds (vec (sort (keys (:bonds graph))))
        bond-ids (into {} (map (fn [[id bond]] [(:nodes bond) id])) (:bonds graph))]
    (with-molecule (molfile/write graph)
      (fn [^js molecule]
        (let [data (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true)
              perception (some #(when (= "rdkitRepresentation" (:name %)) %) (get-in data [:molecules 0 :extensions]))
              systems (aromatic/systems (mapv #(mapv atoms %) (:atomRings perception))
                                        (set (map atoms (:aromaticAtoms perception)))
                                        (set (map bonds (:aromaticBonds perception))) bond-ids)
              visible (filterv #(and (every? ids (:boundary %)) (every? (:bonds part) (:bonds %))) systems)
              ids (vec (sort ids))]
          (when (seq visible) {:atoms ids :signature (m/aromatic-signature document ids) :systems visible}))))))

(defn aromatic-depiction [document selection mode]
  (let [selected (m/selection-nodes document selection)
        targets (filterv #(or (empty? selection) (some selected %)) (m/components document))
        touched (into #{} cat targets)
        [prior untouched] ((juxt filter remove) #(some touched (:atoms %)) (m/current-aromatic document))
        mode (if (= mode :toggle) (if (seq prior) :bonds :circle) mode)]
    (-> (if (= mode :circle)
          (js/Promise.all (into-array (for [ids targets]
                                       (-> (js/Promise.resolve nil) (.then #(aromatic-component document ids))
                                           (.catch (constantly :unverified))))))
          (js/Promise.resolve #js []))
        (.then (fn [values]
                 (let [results (array-seq values)
                       verified (filter map? results)
                       entries (vec (concat untouched verified))]
                   {:document (cond-> (dissoc document :aromatic) (seq entries) (assoc :aromatic entries))
                    :mode mode :systems (reduce + (map #(count (:systems %)) (if (= mode :circle) verified prior)))
                    :unverified (count (filter #{:unverified} results))}))))))

(defn clean-up [document]
  (when (some :abbreviation (vals (:nodes document)))
    (throw (ex-info "Expand abbreviations before cleaning their geometry" {})))
  (with-molecule (molfile/write (require-chemical-graph document))
    (fn [^js molecule]
      (let [arranged (generated-document molecule (get-in document [:style :bond-length]))
            old-ids (vec (sort (keys (:nodes document))))
            id-map (into {} (map-indexed (fn [i id] [(inc i) id]) old-ids))
            old-center (v/scale (reduce v/translate [0 0] (map :pos (vals (:nodes document)))) (/ 1 (count old-ids)))
            new-center (v/scale (reduce v/translate [0 0] (map :pos (vals (:nodes arranged)))) (/ 1 (count old-ids)))
            delta (v/displacement new-center old-center)
            stereo (into {} (for [[_ b] (:bonds arranged)] [(set (map id-map (:nodes b))) b]))]
        (when-not (= (count old-ids) (count (:nodes arranged)))
          (throw (ex-info "Cleanup would change the number of atoms" {})))
        (-> document
            (update :nodes
                    (fn [nodes]
                      (reduce (fn [nodes [id node]]
                                (update nodes (id-map id)
                                        #(-> % (assoc :pos (v/translate (:pos node) delta))
                                             (dissoc :label-pos :label-box :label-anchor :label-reverse? :label-alignment)))) nodes (:nodes arranged))))
            (update :bonds
                    (fn [bonds]
                      (into {} (for [[id b] bonds :let [new (get stereo (set (:nodes b)))]]
                                 [id (if new (assoc b :display (:display new) :ends (mapv id-map (m/ends new))
                                                   :mol-stereo (:mol-stereo new)) b)])))))))))

(defn combine-records [documents]
  (if (= 1 (count documents))
    (first documents)
    (first
     (reduce (fn [[canvas x] document]
               (let [positions (map :pos (vals (:nodes document)))
                     left (reduce min 0 (map first positions))
                     right (reduce max 0 (map first positions))
                     top (reduce min 0 (map second positions))
                     [canvas _] (m/append-document canvas document [(- x left) (- top)])]
                 [canvas (+ x (- right left) (* 2 (get-in canvas [:style :bond-length])))]))
             [m/blank 0] documents))))

(defn sdf-documents [document]
  (mapv (fn [ids]
          (let [record (some #(when (set/subset? ids (:nodes %)) %) (:records document))]
            (cond-> (-> (m/selected-document document (set (map (fn [id] [:nodes id]) ids)))
                        (assoc :objects {}))
              record (assoc :name (or (:name record) "molsketch") :properties (:properties record)
                            :mol-chiral (:mol-chiral record 0)))))
        (m/components document)))

(defn write-mol [document]
  (molfile/write (require-chemical-graph document)))

(defn write-sdf [document]
  (molfile/write-sdf (sdf-documents (require-chemical-graph document))))
