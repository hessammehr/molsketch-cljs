(ns molsketch-cljs.hydrogens-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.hydrogens :as hydrogens]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(deftest bulk-hydrogen-conversion-keeps-isomeric-chemistry-and-heavy-atom-positions
  (async done
    (-> (chemistry/read-smiles "C[C@H](O)C(=O)O.c1cc[nH]c1.C/C=C/Cl.[H:21]O[2H].[CH2]C")
        (.then (fn [before]
                 (-> (chemistry/change-hydrogens before #{} :explicit)
                     (.then (fn [{explicit :document count-h :count}]
                              (is (= 21 count-h))
                              (is (= (+ count-h (count (:nodes before))) (count (:nodes explicit))))
                              (is (= (+ count-h (count (:bonds before))) (count (:bonds explicit))))
                              (is (= explicit (svg/read (svg/write explicit))))
                              (doseq [[id node] (:nodes before)]
                                (is (= (:pos node) (get-in explicit [:nodes id :pos]))))
                              (-> (chemistry/change-hydrogens explicit #{} :collapse)
                                  (.then (fn [{implicit :document count-h :count}]
                                           (is (= 21 count-h))
                                           (is (= (set (keys (:nodes before))) (set (keys (:nodes implicit)))))
                                           (js/Promise.all #js [(chemistry/write-smiles before) (chemistry/write-smiles implicit)])))))))))
        (.then (fn [identities]
                 (is (= ["C/C=C/Cl.C[C@H](O)C(=O)O.[2H]O[H:21].[CH2]C.c1cc[nH]c1"
                         "C/C=C/Cl.C[C@H](O)C(=O)O.[2H]O[H:21].[CH2]C.c1cc[nH]c1"] (vec identities)))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest arrow-and-reaction-map-targets-keep-their-explicit-hydrogens
  (async done
    (let [before (-> m/blank
                     (assoc :nodes {1 {:pos [20 40] :elem :C} 2 {:pos [32 40] :elem :H}
                                    3 {:pos [20 52] :elem :H} 4 {:pos [8 40] :elem :H}
                                    5 {:pos [120 40] :elem :C} 6 {:pos [120 52] :elem :H}
                                    7 {:pos [120 28] :elem :H :atom-map 21}})
                     (m/connect 1 2) (m/connect 1 3) (m/connect 1 4)
                     (m/connect 5 6) (m/connect 5 7)
                     (assoc :objects {13 {:kind :arrow :from [34 40] :to [45 35]
                                          :anchors {:from {:item [:nodes 2]}}}
                                      14 {:kind :arrow :from [52 40] :to [92 40]}}
                            :schemes {15 [{:id 16 :arrows [14] :reactants [[1 2 3 4]] :products [[5 6 7]]
                                           :atom-map [[1 5] [3 6]] :manual-map [[3 6]]}]}))]
      (-> (chemistry/change-hydrogens before #{} :collapse)
          (.then (fn [{after :document n :count}]
                   (is (= 1 n))
                   (is (= #{1 2 3 5 6 7} (set (keys (:nodes after)))))
                   (is (= {:from {:item [:nodes 2]}} (get-in after [:objects 13 :anchors])))
                   (is (= [[1 5] [3 6]] (get-in after [:schemes 15 0 :atom-map])))
                   (is (= [[1 2 3]] (get-in after [:schemes 15 0 :reactants])))
                   (is (= 2 (m/hydrogens after 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest explicit-hydrogens-use-the-usual-angle-with-clearance-for-neighbours
  (let [before (-> m/blank
                   (assoc :nodes {1 {:pos [70 50] :elem :C} 2 {:pos [84.4 50] :elem :O}})
                   (m/connect 1 2))
        oxygen [84.4 50]
        alternatives (m/sprout-positions before 2 1)
        crowded (assoc-in before [:nodes 4] {:pos (first alternatives) :elem :Cl})
        hydrogen-pos (fn [document]
                       (let [{graph :document} (hydrogens/add-atoms document {2 1})]
                         (:pos (first (filter #(= :H (:elem %)) (vals (:nodes graph)))))))
        point (hydrogen-pos before)
        clear (hydrogen-pos crowded)]
    (is (< (abs (- 120 (abs (v/signed-angle (- 180 (v/angle (v/displacement oxygen point))))))) 1e-8))
    (is (< (v/distance (second alternatives) clear) 1e-8))
    (is (> (v/distance clear (first alternatives)) 14))))

(deftest native-saves-retain-the-drawn-stereochemical-hydrogen
  (async done
    (let [load-xml #(cdxml/read (fs/readFileSync % "utf8"))
          drawn (load-xml "test/fixtures/transfer/explicit-hydrogen.cdxml")
          xml (load-xml "test/fixtures/native/explicit-hydrogen.cdxml")
          binary (-> (fs/readFileSync "test/fixtures/native/explicit-hydrogen.cdx") cdx/read chemdraw/read)
          pos #(get-in %1 [:nodes %2 :pos])]
      (doseq [[document tolerance] [[binary 0.001] [xml 0.015]]
              :let [shift (v/displacement (pos drawn 1) (pos document 1))]]
        (is (= 7 (count (:nodes document))))
        (is (= 5 (count (:bonds document))))
        (doseq [id (keys (:nodes drawn))]
          (is (< (v/distance (pos document id) (v/translate (pos drawn id) shift)) tolerance))))
      (-> (js/Promise.all
           (into-array (map (fn [document]
                              (-> (chemistry/change-hydrogens document #{} :collapse)
                                  (.then (fn [{:keys [document] count-h :count}]
                                           (is (= 1 count-h))
                                           (is (= 6 (count (:nodes document))))
                                           (is (= 1 (count (filter m/wedged-atom (vals (:bonds document))))))
                                           (chemistry/write-smiles document)))))
                            [drawn binary xml])))
          (.then (fn [identities]
                   (is (= (repeat 3 "C[C@@H](O)F.[2H]C") (seq identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
