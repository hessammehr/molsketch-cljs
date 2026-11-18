(ns molsketch-cljs.abbreviations-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn collapsed [label]
  (-> m/blank
      (assoc :nodes {1 {:pos [10 24] :elem :C}
                     2 {:pos [10 10] :elem :N}
                     3 {:pos [10 -4] :elem :C}})
      (m/connect 1 2)
      (m/connect 2 3)
      (update-in [:nodes 3] atoms/update-node (atoms/parse-label label))))

(deftest expand-a-selected-label-with-one-undo-step
  (let [original (collapsed "Boc")
        edited (-> (editor/create original) (assoc :selection #{[:nodes 3]}) editor/expand-abbreviations)
        result (editor/document edited)]
    (is (= 9 (count (:nodes result))))
    (is (= 8 (count (:bonds result))))
    (is (= [10 -4] (get-in result [:nodes 3 :pos])))
    (is (= #{2 6 7} (m/neighbours result 3)))
    (is (> 1e-8 (abs (- (get-in original [:style :bond-length])
                         (v/distance [10 -4] (get-in result [:nodes 6 :pos]))))))
    (is (every? (fn [[_ node]] (not (:abbreviation node))) (:nodes result)))
    (is (= original (editor/document (editor/undo edited))))
    (is (= result (editor/document (editor/redo (editor/undo edited)))))))

(deftest invalid-attachment-does-not-silently-export-or-edit
  (let [original (assoc-in (collapsed "Ph") [:bonds 5 :order] 2)
        edited (-> (editor/create original) (assoc :selection #{[:nodes 3]}) editor/expand-abbreviations)]
    (is (= original (editor/document edited)))
    (is (empty? (get-in edited [:history :past])))
    (is (thrown-with-msg? js/Error #"single attachment" (chemistry/write-mol original)))
    (is (thrown-with-msg? js/Error #"single attachment" (cdxml/write original)))
    (is (thrown-with-msg? js/Error #"Expand these labels" (chemistry/write-mol (collapsed "R1"))))))

(deftest editing-boc-leaves-a-visible-shaft-between-labels
  (let [original (-> (collapsed "C")
                     (assoc-in [:nodes 1 :pos] [25 70])
                     (assoc-in [:nodes 2 :pos] [37.469 62.801])
                     (assoc-in [:nodes 3 :pos] [49.939 70]))
        edit (-> (editor/create original) (assoc :selection #{[:nodes 3]})
                 (editor/begin-atom-edit [0 0]) (editor/change-atom-field :label "Boc"))
        result (editor/document (editor/apply-atom-edit edit))
        pos (get-in result [:nodes 3 :pos])
        amine (get-in result [:nodes 2 :pos])
        from (drawing/clip-label result 2 pos)
        to (drawing/clip-label result 3 amine)
        reimported (cdxml/read (cdxml/write result))]
    (is (= (get-in original [:nodes 2 :pos]) amine))
    (is (<= 5.4 (v/distance from to) 5.5))
    (is (< (abs (- (v/angle (v/displacement amine pos)) -30)) 0.01))
    (is (= result (editor/space-abbreviation result 3)))
    (is (= reimported (editor/space-abbreviation reimported 3)))
    (is (= original (editor/document (editor/undo (editor/apply-atom-edit edit)))))))

(deftest abbreviated-and-explicit-chemistry-agree-through-real-codecs
  (async done
    (let [document (assoc (collapsed "Boc") :records [{:nodes #{1 2 3} :name "Protected amine" :properties {"id" "boc"}}])
          binary (-> document chemdraw/write cdx/write cdx/read chemdraw/read)
          xml (-> document cdxml/write cdxml/read)
          [copied items] (m/append-document m/blank xml [50 10])
          expanded (reduce abbreviations/expand copied (abbreviations/expandable-ids copied items))
          reopened (-> expanded cdxml/write cdxml/read)
          sdf (first (molfile/sdf-records (chemistry/write-sdf document)))
          tree (chemdraw/write xml)
          ids (filter pos? (map :id (source/objects tree)))]
      (is (= (count ids) (count (distinct ids))))
      (is (= 3 (count (:nodes xml)) (count (:nodes binary))))
      (is (= 9 (count (:nodes sdf)) (count (:nodes reopened))))
      (is (= "Protected amine" (:name sdf)))
      (is (= {"id" "boc"} (:properties sdf)))
      (is (every? #(= 7 (count (get-in % [:nodes 3 :abbreviation :nodes]))) [binary xml]))
      (is (not-any? #(= 12 (chemdraw/number-prop % 0x400 0)) (source/objects (chemdraw/write reopened))))
      (-> (js/Promise.all (clj->js (map chemistry/write-smiles [document binary xml reopened sdf])))
          (.then (fn [smiles]
                   (is (= ["CNC(=O)OC(C)(C)C"] (distinct (vec smiles)))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest valid-native-graph-takes-precedence-over-its-visible-name
  (let [named (-> (cdxml/write (collapsed "Et")) (.replace ">Et</s>" ">Ph</s>") cdxml/read)]
    (is (= "Ph" (get-in named [:nodes 3 :label])))
    (is (= 2 (count (get-in named [:nodes 3 :abbreviation :nodes]))))
    (is (= 4 (count (:nodes (abbreviations/expand named 3)))))))
