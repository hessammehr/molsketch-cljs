(ns molsketch-cljs.reaction-smiles-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as smiles]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.visual-fixtures :as fixtures]
            ["fs" :as fs]))

(def oxidation
  "[13CH3:1001][C@@H:2]([OH:3])[CH2:4][CH3:5].[Cl-:93]>CC(=O)O>[13CH3:1001][C:2](=[O:3])[CH2:4][CH3:5]")

(def mapped-stereo-reaction
  "CO[C@H:10](Cl)[C@H:11](C)O.[Na+]>N[C@@H:29](F)C>O=C[C@@H:11](C)O |&1:2,4,o1:9,a:14|")

(defn stereo-by-role [document]
  (let [[step] (smiles/steps document)]
    (mapv (fn [ids]
            (into #{} (keep (fn [id]
                              (let [{:keys [atom-map stereo-group]} (get-in document [:nodes id])]
                                (when stereo-group [atom-map stereo-group])))) ids))
          [(mapcat identity (:reactants step)) (mapcat :atoms (:above step)) (mapcat identity (:products step))])))

(deftest reads-molecule-and-reaction-record-grammar
  (is (nil? (smiles/sections "N->[Cu] named molecule")))
  (is (nil? (smiles/sections "CC ethanol > water")))
  (is (= ["CCO" "" "CC=O"] (smiles/sections " CCO>>CC=O example ")))
  (is (= ["CCO" "O" "CC=O"] (smiles/sections " CCO > O > CC=O example ")))
  (is (= ["" "O" "CC=O"] (smiles/sections ">O>CC=O")))
  (is (thrown-with-msg? js/Error #"needs two separators" (smiles/sections "CCO>CC=O")))
  (is (thrown-with-msg? js/Error #"needs at least one" (smiles/sections ">O>")))
  (is (= ["CC" "" "CCC"] (smiles/sections "CC>>CCC |a:1| named reaction")))
  (is (thrown-with-msg? js/Error #"closing" (smiles/sections "CC>>CCC |a:1")))
  (is (= ["CC" "" "CCC.O"] (smiles/sections "CC>>CCC.O |f:1.2|")))
  (is (thrown-with-msg? js/Error #"fragment index" (smiles/sections "CC.O>>CCC |f:0.1,0.1|")))
  (is (thrown-with-msg? js/Error #"stereo groups" (smiles/sections "CC>>CCC |LN:1:1.5|")))
  (is (thrown-with-msg? js/Error #"repeated stereocentre" (smiles/sections "CC>>CCC |&1:0,a:0|"))))

(def grouped-fragments-identity
  "O.[CH3:7][O-:8].[Na+]>CC.[Br-].[K+]>[CH3:7][OH:8].[Cl-].[Na+] |f:1.2,4.5,7.8|")

(defn fragment-roles [document]
  (let [[step] (smiles/steps document)
        constituents (fn [group] (sort (map #(get-in document [:nodes % :elem] :C) group)))]
    (mapv #(set (map constituents %))
          [(:reactants step) (keep :atoms (concat (:above step) (:below step))) (:products step)])))

(deftest grouped-participants-keep-their-fragments-in-cxsmiles-and-connection-tables
  (async done
    (let [source (fs/readFileSync "test/fixtures/transfer/grouped-reaction-fragments.smi" "utf8")
          expected [#{[:C :Na :O] [:O]} #{[:Br :K] [:C :C]} #{[:Cl :Na] [:C :O]}]
          check (fn [document]
                  (let [[step] (smiles/steps document)]
                    (is (= expected (fragment-roles document)))
                    (is (= 9 (count (m/components document))))
                    (is (= 2 (count (:atom-map step)) (count (:pluses step))))))]
      (-> (transfer/read-text source "grouped.smi")
          (.then (fn [document]
                   (doseq [reopened [document (cdxml/read (cdxml/write document))
                                     (chemdraw/read (cdx/read (chemdraw/write-binary document)))
                                     (svg/read (svg/write document))]]
                     (check reopened))
                   (js/Promise.all #js [(smiles/write document) (rxn/write document)])))
          (.then (fn [[text saved]]
                   (is (= grouped-fragments-identity text))
                   (is (= "  2  2  2" (nth (str/split-lines (:text saved)) 4)))
                   ;; RXN carries grouped tables, map numbers and roles.
                   (check (rxn/read (:text saved) nil))
                   (transfer/read-text text)))
          (.then (fn [document] (check document) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest fragment-and-atom-annotations-use-separate-indices
  (async done
    (-> (transfer/read-text "[Cl-].CC.C[C@H:7]([NH3+])O>>C |f:0.2,o2:4|")
        (.then (fn [document]
                 (is (= [#{[:C :C] [:C :C :Cl :N :O]} #{} #{[:C]}] (fragment-roles document)))
                 (is (= [#{[7 [:or 2]]} #{} #{}] (stereo-by-role document)))
                 (smiles/write document)))
        (.then (fn [text]
                 (is (str/ends-with? text " |o1:3,f:1.2|"))
                 (transfer/read-text text)))
        (.then (fn [document] (is (= [#{[7 [:or 1]]} #{} #{}] (stereo-by-role document))) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest chem-draw-resave-keeps-grouped-reactant-reagent-and-product
  (async done
    (let [file "test/fixtures/native/grouped-reaction-fragments-resave.cdx"
          document (chemdraw/read (cdx/read (fs/readFileSync file)))
          [step] (smiles/steps document)]
      (is (= [#{[:C :Na :O] [:O]} #{[:Br :K] [:C :C]} #{[:Cl :Na] [:C :O]}] (fragment-roles document)))
      (is (= [2] (mapv (comp count :atoms) (:above step)) (mapv (comp count :atoms) (:below step))))
      (is (= 2 (count (:pluses step)) (count (:atom-map step))))
      (-> (smiles/write document)
          (.then (fn [text]
                   (is (= (-> grouped-fragments-identity (str/replace ":7" ":1") (str/replace ":8" ":2")) text))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest rejects-illegal-fragment-groups
  (async done
    (-> (js/Promise.all
         (into-array (for [[text message] [["C.O>>C |f:0.9|" #"outside the reaction"]
                                         ["C.O>>C |f:0.2|" #"within one role"]]]
                       (.then (transfer/read-text text)
                              (fn [_] (is false text))
                              (fn [error] (is (re-find message (.-message error))))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest reaction-cxsmiles-reindexes-stereo-after-canonicalizing-each-role
  (async done
    (let [groups [#{[10 [:and 1]] [11 [:and 1]]} #{[29 [:or 1]]} #{[11 [:absolute]]}]
          expected "CO[C@H:10](Cl)[C@H:11](C)O.[Na+]>C[C@@H:29](N)F>C[C@@H:11](O)C=O |a:13,o1:9,&1:2,4|"]
      (-> (transfer/read-text mapped-stereo-reaction "mapped-stereo.smi")
          (.then (fn [document]
                   (let [[step] (smiles/steps document)]
                     (is (= groups (stereo-by-role document)))
                     (is (= 1 (count (:atom-map step))))
                     (is (= [11 11] (mapv #(get-in document [:nodes % :atom-map]) (first (:atom-map step)))))
                     (is (= [7 1] (mapv count (:reactants step))))
                     (is (= [4] (mapv (comp count :atoms) (:above step))))
                     (smiles/write document))))
          (.then (fn [text]
                   (is (= expected text))
                   (transfer/read-text text)))
          (.then (fn [document]
                   (is (= groups (stereo-by-role document)))
                   (smiles/write document)))
          (.then (fn [reopened] (is (= expected reopened)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest reaction-cxsmiles-keeps-one-group-across-other-molecules
  (async done
    (let [text "F[C@H:1010](Br)OC.O[C@@H:11](C)Cl>[2H]O[C@@H:29](F)C>O[C@@H:1010](F)Br |&7:1,6,15,o5:11|"
          signature (fn [document]
                      (into {} (map (fn [[[kind] ids]]
                                      [kind (set (map #(get-in document [:nodes % :atom-map]) ids))]))
                            (m/stereo-groups document)))]
      (-> (transfer/read-text text)
          (.then (fn [document]
                   (is (= {:and #{1010 11} :or #{29}} (signature document)))
                   (is (= [3 1] (sort > (map count (vals (m/stereo-groups document))))))
                   (smiles/write document)))
          (.then transfer/read-text)
          (.then (fn [document]
                   (is (= {:and #{1010 11} :or #{29}} (signature document)))
                   (is (= [3 1] (sort > (map count (vals (m/stereo-groups document))))))
                   (is (= #{2} (set (keep :isotope (vals (:nodes document))))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resave-keeps-stereo-groups-and-map-pair-from-a-cxsmiles-reaction
  (async done
    (let [path "test/fixtures/native/mapped-stereo-reaction-resave.cdx"
          document (chemdraw/read (cdx/read (fs/readFileSync path)))
          [[pair] :as maps] (mapv :atom-map (smiles/steps document))]
      (is (= 1 (count maps) (count (first maps))))
      (is (every? #(= :C (get-in document [:nodes % :elem])) pair))
      (is (= [1 1 2] (sort (map count (vals (m/stereo-groups document))))))
      (-> (smiles/write document)
          (.then (fn [text]
                   (is (= "CO[C@H](Cl)[C@H:1](C)O.[Na+]>C[C@@H](N)F>C[C@@H:1](O)C=O |a:13,&1:2,4,&2:9|" text))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest independent-legacy-mixtures-get-distinct-reaction-groups
  (async done
    (let [source (fs/readFileSync "test/fixtures/transfer/legacy-stereo.sdf" "utf8")
          mixture (chemistry/display-mol (second (molfile/sdf-records source)))
          reaction (smiles/reaction-drawing [mixture nil mixture] nil)]
      (is (empty? (m/stereo-groups reaction)))
      (-> (smiles/write reaction)
          (.then transfer/read-text)
          (.then (fn [document]
                   (let [[left _ right] (stereo-by-role document)]
                     (is (= #{[nil [:and 1]]} left))
                     (is (= #{[nil [:and 2]]} right))
                     (is (= [2 2] (map count (vals (m/stereo-groups document))))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest rejects-missing-or-unassigned-reaction-cxsmiles-indices
  (async done
    (-> (js/Promise.all
         #js [(-> (transfer/read-text "CC>>CCC |o1:5|")
                  (.then (fn [_] (is false "Accepted an out-of-range index"))
                         (fn [error] (is (re-find #"outside the reaction" (.-message error))))))
              (-> (transfer/read-text "CC>>CCC |a:1|")
                  (.then (fn [_] (is false "Accepted an unspecified atom"))
                         (fn [error] (is (re-find #"without tetrahedral" (.-message error))))))])
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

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
                   (is (thrown-with-msg? js/Error #"cannot share map numbers"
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

(deftest matches-a-grouped-intermediate-as-one-participant
  (async done
    (let [before "C>>[Na+].[CH3:7][O-:8] |f:1.2|"
          after "[CH3:7][O-:8].[Na+]>O>[CH3:7][OH:8]"
          route (str before "\n" after)]
      (-> (js/Promise.all #js [(linked-records (str route " |f:0.1|")) (linked-records route)])
          (.then (fn [[linked separate]]
                   (let [[a b] (smiles/steps linked)]
                     (is (= 1 (count (:schemes linked))))
                     (is (= [3] (mapv count (:products a))))
                     (is (= (:products a) (:reactants b)))
                     (is (= 2 (count (:schemes separate)))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest links-only-self-contained-matching-stereo-intermediates
  (async done
    (let [standalone "C>>CO[C@H:10](Cl)[C@H:11](C)O |&1:3,5|"
          correlated "C>>CO[C@H:10](Cl)[C@H:11](C)O.N[C@@H:29](F)C |&1:3,5,9|"
          next-step "CO[C@H:10](Cl)[C@H:11](C)O>>O |&9:2,4|"]
      (-> (js/Promise.all #js [(linked-records (str standalone "\n" next-step))
                              (linked-records (str correlated "\n" next-step))
                              (linked-records (str standalone "\n" (str/replace next-step "&9:" "o9:")))])
          (.then (fn [[linked separate different]]
                   (let [[a b] (smiles/steps linked)]
                     (is (= 1 (count (:schemes linked))))
                     (is (= (:products a) (:reactants b)))
                     (is (= [2] (map count (vals (m/stereo-groups linked)))))
                     (is (= 2 (count (:schemes separate)) (count (:schemes different))))
                     (is (= [2 3] (sort (map count (vals (m/stereo-groups separate)))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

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
