(ns molsketch-cljs.structure-search-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.structure-search :as search]))

(deftest drawn-unsaturation-queries-distinguish-aromatic-and-aliphatic-carbons
  (async done
    (-> (chemistry/read-smiles "CC.C=C.C#C.c1ccccc1")
        (.then (fn [document]
                 (let [[document id] (m/add-atom document [160 45] {:elem :* :element-list {:elements [:C]}})
                       matches (fn [mode]
                                 (search/find-matches (assoc-in document [:nodes id :unsaturation] mode) #{[:nodes id]} ""))]
                   (-> (matches :unsaturated)
                       (.then (fn [result]
                                (is (:drawn-query? result))
                                (is (= 10 (count (:matches result))))
                                (matches :saturated)))
                       (.then (fn [result]
                                (is (:drawn-query? result))
                                (is (= 2 (count (:matches result))))))))))
        (.catch (fn [error] (is false (str error))))
        (.finally done))))

(deftest drawn-substitution-queries-count-heavy-neighbours-and-follow-connectivity
  (async done
    (-> (chemistry/read-smiles "C.CC.[2H]CC.CCC.CC(C)C.CO.CCO.[P-](F)(F)(F)(F)(F)F.[P-](F)(F)(F)F")
        (.then (fn [document]
                 (let [[carbon-query carbon] (m/add-atom document [100 190] {:elem :* :element-list {:elements [:C]}})
                       count-matches (fn [doc id query]
                                       (search/find-matches (assoc-in doc [:nodes id :substitution-count] query)
                                                            #{[:nodes id]} ""))
                       [phosphorus-query phosphorus] (m/add-atom document [100 180] {:elem :P :charge -1})
                       [drawn c] (m/add-atom document [100 180] {:elem :C :substitution-count {:as-drawn true}})
                       [drawn o] (m/add-atom drawn [115 180] {:elem :O})
                       drawn (m/connect drawn c o)]
                   (js/Promise.all
                    #js [(count-matches carbon-query carbon {:exact 2})
                         (count-matches carbon-query carbon {:maximum 1})
                         (count-matches carbon-query carbon {:exact 2 :maximum 1})
                         (count-matches phosphorus-query phosphorus {:minimum 6})
                         (search/find-matches drawn #{[:nodes c] [:nodes o]} "")]))))
        (.then (fn [results]
                 (is (every? :drawn-query? (array-seq results)))
                 (is (every? (comp zero? :skipped) (array-seq results)))
                 (is (= [2 12 0 1 1] (mapv (comp count :matches) (array-seq results))))))
        (.catch (fn [error] (is false (str error))))
        (.finally done))))

(deftest drawn-hydrogen-counts-include-isotopes-and-account-for-drawn-hydrogens
  (async done
    (-> (chemistry/read-smiles "C.CC.CCC.CC(C)(C)C.[2H]C(F)(F)F.[2H]C(F)F.c1ccccc1")
        (.then (fn [document]
                 (let [[document id] (m/add-atom document [120 180] {:elem :* :element-list {:elements [:C :N]}})
                       [with-deuterium isotope] (m/add-atom document [135 180] {:elem :H :isotope 2})
                       with-deuterium (m/connect with-deuterium id isotope)
                       find (fn [target selection n]
                              (search/find-matches (assoc-in target [:nodes id :hydrogen-query] n) selection ""))]
                   (js/Promise.all
                    (into-array
                     (concat (map #(find document #{[:nodes id]} %) (range 5))
                             (map #(find with-deuterium #{[:nodes id] [:nodes isotope]} %) (range 3))))))))
        (.then (fn [results]
                 (is (every? :drawn-query? (array-seq results)))
                 (is (every? (comp zero? :skipped) (array-seq results)))
                 (is (= [1 18 11 9 1 1 1 0] (mapv (comp count :matches) (array-seq results))))))
        (.catch (fn [error] (is false (str error))))
        (.finally done))))

(deftest drawn-atom-lists-can-search-for-concrete-molecules
  (async done
    (-> (chemistry/read-smiles "CF.CCl.CBr")
        (.then (fn [document]
                 (let [[document carbon] (m/add-atom document [30 60] {:elem :C})
                       [document list] (m/add-atom document [44.4 60] {:elem :* :element-list {:elements [:F :Cl]}})
                       document (m/connect document carbon list)]
                   (-> (search/find-matches document #{[:nodes carbon] [:nodes list]} "")
                       (.then (fn [{:keys [matches drawn-query? skipped smiles]}]
                                (is drawn-query?)
                                (is (nil? smiles))
                                (is (zero? skipped))
                                (is (= #{:F :Cl}
                                       (into #{} (for [{:keys [items]} matches [kind id] items :when (= :nodes kind)
                                                       :let [element (get-in document [:nodes id :elem])] :when (not= :C element)]
                                                   element))))))))))
        (.catch (fn [error] (is false (str error))))
        (.finally done))))

(deftest drawn-generic-lists-match-atomic-classes-and-keep-other-constraints
  (async done
    (-> (chemistry/read-smiles "[2H]C.CF.CCl.CBr.CI.CO.CN.CC.C[O-].[Na+].[Zn+2].[Ge].[At].[He]")
        (.then (fn [document]
                 (let [halogens-and-oxygen #{[:O 0] [:O -1] [:F 0] [:Cl 0] [:Br 0] [:I 0] [:At 0]}
                       cases [["[O,X]" {} halogens-and-oxygen]
                              ["[O,F,Cl,Br,I,At]" {} halogens-and-oxygen]
                              ["NOT [O,X]" {} #{[:H 0] [:C 0] [:N 0] [:Na 1] [:Zn 2] [:Ge 0] [:He 0]}]
                              ["[M]" {} #{[:Na 1] [:Zn 2] [:Ge 0]}]
                              ["[M]" {:charge 2} #{[:Zn 2]}]
                              ["[Q]" {:charge -1} #{[:O -1]}]
                              ["[A]" {:isotope 2} #{}]
                              ["[A,H]" {:isotope 2} #{[:H 0]}]
                              ["NOT [A,H]" {} #{}]
                              ["NOT [C,Q]" {} #{[:H 0]}]
                              ["[O,X]" {:hydrogen-query 1} #{[:O 0]}]]
                       find (fn [[label props expected]]
                              (let [[doc id] (m/add-atom document [140 120] (merge (atoms/parse-label label) props))]
                                (-> (search/find-matches doc #{[:nodes id]} "")
                                    (.then (fn [{:keys [drawn-query? matches skipped]}]
                                             (is drawn-query?)
                                             (is (zero? skipped))
                                             (is (= expected
                                                    (into #{} (for [match matches [_ id] (:items match)
                                                                    :let [atom (get-in document [:nodes id])]]
                                                                [(:elem atom) (:charge atom 0)])))
                                                 (str label " " props)))))))]
                   (js/Promise.all (into-array (map find cases))))))
        (.catch (fn [error] (is false (str error))))
        (.finally done))))

(deftest four-or-more-ring-bonds-matches-both-spiro-and-higher-coordination
  (async done
    (-> (chemistry/read-smiles "[P-]12(F)(F)(CCCC1)CCCC2.[P-]123(CCCC1)(CCCC2)CCCC3.[P-](F)(F)(F)(F)(F)F")
        (.then (fn [document]
                 (let [[document query] (m/add-atom document [40 80]
                                                     {:elem :P :charge -1 :ring-bond-count :four-or-more})]
                   (-> (search/find-matches document #{[:nodes query]} "")
                       (.then (fn [{:keys [matches drawn-query? skipped]}]
                                (is drawn-query?)
                                (is (zero? skipped))
                                (is (= 2 (count matches)))
                                (is (every? (fn [{:keys [items]}]
                                              (and (= 1 (count items)) (not (items [:nodes query]))))
                                            matches))))))))
        (.catch (fn [error] (is false (str error))))
        (.finally done))))

(deftest search-finds-visible-occurrences-with-chemical-constraints
  (async done
    (-> (chemistry/read-smiles "c1ccccc1-c1ccccc1.C[13C](=O)O.CC(=O)O.[NH4+].N.C[C@H](O)Cl.C[C@@H](O)Cl.CC(=O)OF")
        (.then (fn [document]
                 (let [query (m/molecular-items document #{1 2 3 4 5 6})
                       [condensed anchor] (abbreviations/condense document (m/molecular-items document #{14 15 16}) "CO2H" 14)
                       terminal (some (fn [[id atom]] (when (= :F (:elem atom)) id)) (:nodes document))
                       drawing (-> condensed
                                   (update-in [:nodes terminal] assoc :label "R" :generic-nickname "R" :elem :C :hydrogen-count 0)
                                   (assoc-in [:nodes 100] {:elem :C :label "Unresolved" :pos [150 190]}))
                       find #(search/find-matches drawing #{} %)]
                   (-> (js/Promise.all
                        #js [(search/find-matches drawing query "")
                             (find "[13CH2]=O") (find "N") (find "[NH4+]")
                             (find "C[C@H](O)Cl") (find "C=O") (find "P")
                             (agent/apply-plan drawing #{} {:version 1 :base (agent/revision drawing #{})
                                                             :commands [{:op "find-structure" :smiles "C=O" :match 2}]})])
                       (.then (fn [[rings isotope neutral charged chiral carbonyls empty picked]]
                                (let [items #(mapv :items (:matches %))]
                                  (is (= 2 (count (items rings))))
                                  (is (every? #(= {:bonds 6 :nodes 6} (frequencies (map first %))) (items rings)))
                                  (is (= [#{[:nodes anchor]}] (items isotope)))
                                  (is (= 1 (count (items neutral)) (count (items charged)) (count (items chiral))))
                                  (is (not= (items neutral) (items charged)))
                                  (is (= 3 (count (items carbonyls))))
                                  (is (every? #(= 1 (:skipped %)) [rings isotope neutral charged chiral carbonyls empty]))
                                  (is (empty? (items empty)))
                                  (is (= (:selection picked) (second (items carbonyls))))
                                  (is (= drawing (:document picked))))))))))
        (.catch (fn [err] (is false (str err))))
        (.finally done))))
