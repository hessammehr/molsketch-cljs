(ns molsketch-cljs.reaction-smiles-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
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

(def route-records
  (str "[CH3:1001][CH2:2]Br>O>[CH3:1001][CH2:2]O\n"
       "O[CH2:2][CH3:1001].CC(=O)O>O=S(=O)(O)O>CC(=O)O[CH2:2][CH3:1001]"))

(defn linked-records [text]
  (transfer/read-text text "route.smi" nil {:link-steps? true}))

(deftest link-mapped-intermediates-with-different-input-atom-order
  (async done
    (let [text (str route-records "\nc1ccccc1")]
      (-> (js/Promise.all #js [(linked-records text) (transfer/read-text text "route.smi")])
          (.then
           (fn [[linked separate]]
             (let [files [linked (cdxml/read (cdxml/write linked))
                          (chemdraw/read (cdx/read (chemdraw/write-binary linked)))]]
               (is (= 2 (count (:schemes separate))))
               (is (= 31 (count (:nodes separate))))
               (doseq [document files
                       :let [[a b] (smiles/steps document)
                             shared (set (first (:products a)))
                             free (remove (set (mapcat m/step-atoms [a b])) (keys (:nodes document)))
                             pairs (mapv (comp set :atom-map) [a b])]]
                 (is (= 1 (count (:schemes document))))
                 (is (= 28 (count (:nodes document))))
                 (is (= 6 (count free)))
                 (is (some #(= shared (set %)) (:reactants b)))
                 (is (= (set (map second (:atom-map a))) (set (map first (:atom-map b)))))
                 (is (= (mapv (comp set :atom-map) (smiles/steps linked)) pairs))
                 (is (every? :follow-participants? [a b]))
                 (is (= [0 1] (mapv (comp count :pluses) [a b])))
                 (is (= [1 1] (mapv (comp count :above) [a b]))))
               (is (= #{2 1001} (set (keep :atom-map (vals (:nodes linked))))))
               (let [[_ step] (smiles/steps linked)
                     boxes (sort (for [atoms (:reactants step)]
                                   (arrange/bounds linked (into #{} (map #(vector :nodes %)) atoms))))
                     [[_ _ left] [right]] boxes
                     [pl _ pr] (arrange/bounds linked #{[:objects (first (:pluses step))]})]
                 (is (> (- pl left) 8))
                 (is (> (- right pr) 8)))
               (js/Promise.all (into-array (map smiles/write [linked separate]))))))
          (.then (fn [results] (is (apply = results)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest link-branches-joins-loops-and-shared-separators
  (async done
    (let [inputs [["CCBr>>CCO\nCCO>>CC=O\nOCC>>CCCl" 4 3]
                  ["CCBr>>CCO\nCCCl>>OCC\nCCO>>CC=O" 4 3]
                  ["CCO>>CC=O\nCC=O>>OCC" 2 2]
                  ["CCBr>>CCO.O\nCCO.O>>CC=O" 4 2]
                  ["CCBr>>CCO.O.N\nCCO.O.N>>CC=O" 5 2]]]
      (-> (js/Promise.all
           (into-array
            (for [[input molecules length] inputs]
              (-> (linked-records input)
                  (.then (fn [document]
                           (let [steps (vec (smiles/steps document))]
                             (is (= 1 (count (:schemes document))) input)
                             (is (= length (count steps)) input)
                             (is (= molecules (count (m/components document))) input)
                             (when (re-find #"\." input)
                               (is (seq (:pluses (first steps))))
                               (is (= (:pluses (first steps)) (:pluses (peek steps))))))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest link-option-keeps-distinct-and-ambiguous-records-separate
  (async done
    (let [inputs ["CCBr>>CCO.CCO\nCCO>>CC=O"
                  "C>>F[C@H](Cl)Br\nF[C@@H](Cl)Br>>N"
                  "CCBr>>[CH3:1][CH2:2]O\n[CH3:3][CH2:4]O>>CC=O"
                  "CCBr>>[CH3:1][CH2:1]O\nO[CH2:1][CH3:1]>>CC=O"]]
      (-> (js/Promise.all
           (into-array
            (for [input inputs]
              (-> (js/Promise.all #js [(linked-records input) (transfer/read-text input "separate.smi")])
                  (.then (fn [[proposed original]]
                           (is (= 2 (count (:schemes proposed))) input)
                           (is (= (dissoc original :warnings) (dissoc proposed :warnings)) input)
                           (is (str/includes? (-> proposed :warnings first :message) "No unambiguous") input)))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
