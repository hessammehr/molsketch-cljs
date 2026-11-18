(ns molsketch-cljs.arrange-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.model-test :refer [ethanol]]
            [molsketch-cljs.util :as v]))

(defn close? [a b] (< (abs (- a b)) 1e-6))

(def area-document
  (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [10 0]} 3 {:pos [0 10]} 4 {:pos [10 10]}}
                :objects {5 {:kind :arrow :from [40 0] :to [80 0]}
                          6 {:kind :text :text "Unicode αβ" :pos [30 50]}}))
(def concave [[-5 -5] [15 -5] [15 4] [4 4] [4 15] [-5 15]])

(deftest selection-follows-the-lasso-rather-than-its-bounding-box
  (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (selection/lasso area-document concave)))
  (is (selection/inside-polygon? concave [4 4]) "Boundary points are included")
  (is (not (selection/inside-polygon? concave [10 10])))
  (is (not (selection/inside-polygon? [[0 0] [10 0]] [2 0])))
  (is (not (contains? (selection/rectangle area-document [35 -5] [45 5]) [:objects 5]))
      "Enclosing only the arrow's start does not select the whole arrow")
  (is (contains? (selection/rectangle area-document [-10 -10] [100 60]) [:objects 6])))

(deftest lasso-and-modifier-selections-have-no-document-history
  (let [initial (assoc (editor/create area-document) :tool :lasso :selection #{[:nodes 4]})
        dragged (reduce #(editor/pointer-move %1 %2 {:shift true})
                        (editor/pointer-down initial (first concave) {:shift true}) (rest concave))
        finished (editor/pointer-up dragged (first concave) {:shift true})]
    (is (= area-document (editor/document dragged)))
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]} (:selection finished)))
    (is (= #{[:nodes 4]} (:selection (editor/cancel dragged)))))
  (let [initial (assoc (editor/create area-document) :selection #{[:nodes 1] [:nodes 2]})
        toggled (-> initial (editor/pointer-down [0 0] {:shift true}) (editor/pointer-up [0 0] {:shift true}))]
    (is (= #{[:nodes 2]} (:selection toggled)))
    (is (empty? (get-in toggled [:history :past])))))

(deftest duplicate-drags-preview-cancel-and-commit-once
  (let [source (cdxml/read (cdxml/write ethanol)) selected (m/all-items source)
        initial (assoc (editor/create source) :selection selected)
        dragged (-> initial (editor/pointer-down [0 0] {:alt true})
                    (editor/pointer-move [40 20] {:alt true :shift true}))
        copy (m/selected-document (editor/document dragged) (:selection dragged))
        finished (editor/pointer-up dragged [40 20] {:alt true :shift true})]
    (is (= 6 (count (:nodes (editor/document dragged)))))
    (is (= (:nodes source) (select-keys (:nodes (editor/document dragged)) (keys (:nodes source)))))
    (is (= (set (map #(v/translate (:pos %) [40 0]) (vals (:nodes source)))) (set (map :pos (vals (:nodes copy))))))
    (is (empty? (get-in dragged [:history :past])))
    (is (= source (editor/document (editor/cancel dragged))))
    (is (= selected (:selection (editor/cancel dragged))))
    (is (= 1 (count (get-in finished [:history :past]))))
    (is (= source (editor/document (editor/undo finished))))
    (is (= 6 (count (:nodes (cdxml/read (cdxml/write (editor/document finished)))))))
    (let [clicked (-> initial (editor/pointer-down [0 0] {:alt true}) (editor/pointer-up [0 0] {:alt true}))]
      (is (= source (editor/document clicked)))
      (is (= selected (:selection clicked)))
      (is (empty? (get-in clicked [:history :past]))))))

(deftest fragment-alignment-keeps-bond-geometry-rigid
  (let [[document _] (m/append-document ethanol ethanol [80 35])
        selected (m/all-items document)
        aligned (arrange/align document selected :left)
        parts (arrange/units document selected)
        first-box (arrange/bounds aligned (first parts)) second-box (arrange/bounds aligned (second parts))]
    (is (close? (first first-box) (first second-box)))
    (doseq [[id bond] (:bonds document) :let [[a b] (m/ends bond)]]
      (is (= (v/displacement (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos]))
             (v/displacement (get-in aligned [:nodes a :pos]) (get-in aligned [:nodes b :pos])))))
    (is (= (:style document) (:style aligned))))
  (let [state (assoc (editor/create ethanol) :selection (m/all-items ethanol))
        unchanged (editor/arrange-selection state :align :left)]
    (is (= ethanol (editor/document unchanged)))
    (is (empty? (get-in unchanged [:history :past])))))

(deftest distribution-spaces-visible-ink-with-fixed-outer-items
  (let [document (assoc m/blank :objects {1 {:kind :text :text "I" :pos [0 20]}
                                         2 {:kind :text :text "Middle" :pos [40 30]}
                                         3 {:kind :text :text "Longer label" :pos [160 10]}})
        selected (m/all-items document) distributed (arrange/distribute document selected :x)
        boxes (mapv #(selection/object-box distributed %) [1 2 3])
        gap-a (- (get-in boxes [1 0]) (get-in boxes [0 2]))
        gap-b (- (get-in boxes [2 0]) (get-in boxes [1 2]))]
    (is (close? gap-a gap-b))
    (is (= (get-in document [:objects 1 :pos]) (get-in distributed [:objects 1 :pos])))
    (is (close? (get-in document [:objects 3 :pos 0]) (get-in distributed [:objects 3 :pos 0])))))

(deftest reflection-keeps-labels-outward-and-rejects-partial-structures
  (let [source (cdxml/read (cdxml/write ethanol))
        reflected (arrange/reflect source (m/all-items source) :x)]
    (is (= "HO" (apply str (map :text (:runs (drawing/label-layout reflected 3))))))
    (is (= 10 (get-in (drawing/label-layout reflected 3) [:style :font-size])))
    (is (thrown-with-msg? js/Error #"complete structures" (arrange/reflect source #{[:nodes 1]} :x)))
    (is (thrown-with-msg? js/Error #"Select something" (arrange/reflect source #{} :x)))))

(deftest reflection-preserves-absolute-and-alkene-stereochemistry
  (async done
    (-> (js/Promise.all
         (clj->js
          (for [smiles ["C[C@H](O)C(=O)O" "C[C@@H](O)C(=O)O" "F/C=C/F" "F/C=C\\F"
                        "[13CH3][C@H]([2H])O" "[H][C@@](F)(Cl)Br" "C[C@H]1CCC[C@@H]1O"]]
            (-> (chemistry/read-smiles smiles)
                (.then (fn [document]
                         (js/Promise.all
                          (clj->js (concat [(chemistry/write-smiles document)]
                                           (for [axis [:x :y]]
                                             (chemistry/write-smiles (arrange/reflect document (m/all-items document) axis))))))))
                (.then (fn [values] (is (= (aget values 0) (aget values 1) (aget values 2)) smiles)))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))
