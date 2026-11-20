(ns molsketch-cljs.ring-fills-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.emf-test :refer [records]]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.util :as v]))

(def blue "#E1ECF3")

(def square-with-branch
  (assoc m/blank
         :nodes {1 {:pos [0 0]} 2 {:pos [12 0]} 3 {:pos [12 12]} 4 {:pos [0 12]} 5 {:pos [4 4]}}
         :bonds {6 {:nodes #{1 2}} 7 {:nodes #{2 3}} 8 {:nodes #{3 4}} 9 {:nodes #{4 1}} 10 {:nodes #{1 5}}}))

(deftest ring-fill-follows-editor-history-and-geometry
  (let [face [1 2 3 4]
        blank (editor/create square-with-branch)
        unpainted (-> blank (editor/arm-ring-fill blue) (editor/pointer-down [40 40] {}) (editor/pointer-up [40 40] {}))
        painted (-> unpainted (editor/pointer-down [6 6] {}) (editor/pointer-up [6 6] {}))
        doc (editor/document painted)
        cleared (-> painted (editor/arm-ring-fill nil) (editor/pointer-down [6 6] {}) (editor/pointer-up [6 6] {}))
        moved (m/transform-selection doc #{} (fn [p] (v/translate (v/rotate-degrees p 70) [20 30])))
        selected (m/selected-document doc #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]})
        [copied _ ids] (m/append-document doc selected [50 0])
        split (editor/document (editor/commit painted (assoc-in doc [:bonds 11] {:nodes #{1 3}})))
        [[shape attrs]] (nth (drawing/structure doc) 2)]
    (is (= square-with-branch (editor/document unpainted)))
    (is (= {face blue} (:ring-fills doc) (:ring-fills selected) (:ring-fills moved)))
    (is (= [:polygon blue true] [shape (:fill attrs) (:data-ring-fill attrs)]))
    (is (= (mapv (fn [p] (v/translate (v/rotate-degrees p 70) [20 30])) (ring-fills/points doc face))
           (:points (first (ring-fills/layers moved)))))
    (is (= {face blue (mapv #(ids [:nodes %]) face) blue} (:ring-fills copied)))
    (is (= square-with-branch (editor/document (editor/undo painted)) (editor/document cleared)))
    (is (= doc (editor/document (editor/redo (editor/undo painted))) (editor/document (editor/undo cleared))))
    (is (nil? (:ring-fills split)))
    (is (nil? (:ring-fills (m/delete-selection doc #{[:bonds 6]}))))
    (is (= doc (native/read (native/write doc)) (svg/read (svg/write doc))))
    (is (= (emf/color-ref blue)
           (first (for [[tag view] (records (emf/write doc)) :when (= tag 39)] (.getUint32 view 16 true)))))
    (is (seq (chemdraw/export-warnings doc)))
    (is (seq (cdxml/export-warnings doc)))))

(deftest sweeping-across-rings-collects-intermediate-faces-in-one-edit
  (let [[two] (m/append-document square-with-branch square-with-branch [25 0])
        state (editor/arm-ring-fill (editor/create two) blue)
        stroke (-> state (editor/pointer-down [-16 6] {}) (editor/pointer-move [52 6] {}))
        saved (editor/pointer-up stroke [52 6] {})]
    (is (= 2 (count (:ring-fills (editor/document stroke)))))
    (is (= two (editor/document (editor/cancel stroke)) (editor/document (editor/undo saved))))
    (is (= [two] (get-in saved [:history :past])))
    (is (= (editor/document stroke) (editor/document saved)))))

(deftest sweep-uses-ring-interiors-and-the-same-face-priority-as-a-click
  (let [outer [1 2 3 4]
        [nested] (m/append-document square-with-branch
                                    (m/transform-selection square-with-branch #{} #(v/scale % 0.1)) [3 3])
        inner (ring-fills/at nested [3.5 3.5])]
    (is (some? inner))
    (is (not= inner outer))
    (is (= #{outer} (ring-fills/swept-faces nested [-2 2.2] [2.2 -2])
                     (ring-fills/swept-faces nested [2.2 -2] [-2 2.2])))
    (is (= #{} (ring-fills/swept-faces nested [-2 2] [2 -2])
                (ring-fills/swept-faces nested [-1 0] [13 0])
                (ring-fills/swept-faces nested [0 0] [0 0])))
    (is (= #{inner} (ring-fills/swept-faces nested [3.2 3.5] [4 3.5])
                     (ring-fills/swept-faces nested [3.5 3.5] [3.5 3.5])))
    (is (= #{outer inner} (ring-fills/swept-faces nested [-1 3.5] [13 3.5])))))

(deftest ring-fill-faces-in-fused-macrocyclic-and-spiro-structures
  (async done
    (let [samples ["c1ccc2ncccc2c1" "c1ccc2c(c1)OCCOCCOc1ccccc1OCCOCCO2" "C1CCC2(CC1)CCCC2"]]
      (-> (js/Promise.all (into-array (map chemistry/read-smiles samples)))
          (.then (fn [documents]
                   (doseq [[document expected] (map vector (array-seq documents) [[6 6] [6 6 18] [5 6]])]
                     (let [faces (ring-fills/faces document)
                           painted (reduce (fn [doc [face [_ colour]]] (ring-fills/set-fill doc face colour))
                                           document (map vector faces ring-fills/palette))]
                       (is (= expected (sort (map count faces))))
                       (is (= faces (mapv #(ring-fills/at document (aromatic/center (ring-fills/points document %))) faces)))
                       (is (= (:ring-fills painted) (:ring-fills (svg/read (svg/write painted)))))
                       (is (= (:bonds document) (:bonds painted)))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
