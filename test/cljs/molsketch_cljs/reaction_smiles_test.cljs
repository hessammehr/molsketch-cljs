(ns molsketch-cljs.reaction-smiles-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as smiles]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.visual-fixtures :as fixtures]))

(def oxidation
  "[13CH3:1001][C@@H:2]([OH:3])[CH2:4][CH3:5].[Cl-:93]>CC(=O)O>[13CH3:1001][C:2](=[O:3])[CH2:4][CH3:5]")

(deftest reads-molecule-and-reaction-record-grammar
  (is (nil? (smiles/sections "N->[Cu] named molecule")))
  (is (nil? (smiles/sections "CC ethanol > water")))
  (is (= ["CCO" "" "CC=O"] (smiles/sections " CCO>>CC=O example ")))
  (is (= ["CCO" "O" "CC=O"] (smiles/sections " CCO > O > CC=O example ")))
  (is (= ["" "O" "CC=O"] (smiles/sections ">O>CC=O")))
  (is (thrown-with-msg? js/Error #"needs two separators" (smiles/sections "CCO>CC=O")))
  (is (thrown-with-msg? js/Error #"needs at least one" (smiles/sections ">O>")))
  (is (thrown-with-msg? js/Error #"Reaction CXSMILES" (smiles/sections "CC>>CCC |a:1|"))))

(deftest reaction-record-round-trips-molecules-agents-and-wide-maps
  (async done
    (-> (transfer/read-text oxidation "isotope.smi" (assoc m/default-style :bond-length 19))
        (.then (fn [document]
                 (let [[step] (smiles/steps document)
                       [scheme-id] (keys (:schemes document))
                       numbers (mapv #(mapv (fn [id] (get-in document [:nodes id :atom-map])) %) (:atom-map step))
                       isotope (some (fn [[_ node]] (when (= 1001 (:atom-map node)) (:isotope node))) (:nodes document))]
                   (is (= 19 (get-in document [:style :bond-length])))
                   (is (= [5 1] (mapv count (:reactants step))))
                   (is (= [5] (mapv count (:products step))))
                   (is (= 1 (count (:above step)) (count (:pluses step)) (count (:arrows step))))
                   (is (= [[2 2] [3 3] [4 4] [5 5] [1001 1001]] numbers))
                   (is (= 13 isotope))
                   (is (= (:atom-map step) (get-in (cdxml/read (cdxml/write document)) [:schemes scheme-id 0 :atom-map])))
                   (smiles/write document))))
        (.then (fn [export]
                 (is (str/includes? export ":1001]"))
                 (is (str/includes? export ":93]"))
                 (is (str/includes? export "@"))
                 (is (= "CC(=O)O" (second (smiles/sections export))))
                 (-> (transfer/read-text export) (.then smiles/write)
                     (.then (fn [reopened] (is (= export reopened)))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest shared-classes-and-removed-pairs-keep-their-meaning
  (async done
    (-> (transfer/read-text "[Na+:7].[Na+:7]>>[Na+:7].[Na+:7]")
        (.then (fn [document]
                 (let [[id [step]] (first (:schemes document))
                       removed (assoc-in document [:schemes id 0 :atom-map] [])
                       incomplete (update-in document [:schemes id 0 :atom-map] pop)]
                   (is (= 4 (count (:atom-map step))))
                   (is (thrown-with-msg? js/Error #"cannot share SMILES map classes"
                                         (smiles/write-step incomplete (first (smiles/steps incomplete)))))
                   (-> (smiles/write removed) (.then transfer/read-text)
                       (.then (fn [result]
                                (is (empty? (:atom-map (first (smiles/steps result)))))
                                (is (= 2 (count (set (map :atom-map (vals (:nodes result)))))))))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest arrow-selection-and-multistep-transfer
  (async done
    (-> (fixtures/load-document (first (filter #(= "linked-reaction-scheme" (:id %)) (fixtures/cases))))
        (.then (fn [document]
                 (let [[a b] (smiles/steps document)
                       selected (smiles/selection-document document #{[:objects (first (:arrows a))]})
                       molecule (smiles/selection-document document (set (map #(vector :nodes %) (first (:reactants a)))))]
                   (is (= [a] (vec (smiles/steps selected))))
                   (is (empty? (smiles/steps molecule)))
                   (is (= (:products a) (:reactants b)))
                   (js/Promise.all #js [(smiles/write selected) (smiles/write document)]))))
        (.then (fn [[selected full]]
                 (is (= selected (first (str/split-lines full))))
                 (is (= 2 (count (str/split-lines full))))
                 (transfer/read-text full "scheme.smi")))
        (.then (fn [document]
                 (let [[a b] (smiles/steps document)
                       step-box (fn [step] (arrange/bounds document (into (set (map #(vector :nodes %) (m/step-atoms step)))
                                                                         (map #(vector :objects %)) (m/step-objects step))))]
                   (is (= 2 (count (:schemes document))))
                   (is (not= (:products a) (:reactants b)))
                   (is (< (nth (step-box a) 3) (second (step-box b))))
                   (is (= [1 1] (mapv (comp count :atom-map) [a b]))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))
