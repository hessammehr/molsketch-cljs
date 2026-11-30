(ns molsketch-cljs.ring-fills-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdx :as cdx]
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
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def blue "#E1ECF3")

(def square-with-branch
  (assoc m/blank
         :nodes {1 {:pos [0 0]} 2 {:pos [12 0]} 3 {:pos [12 12]} 4 {:pos [0 12]} 5 {:pos [4 4]}}
         :bonds {6 {:nodes #{1 2}} 7 {:nodes #{2 3}} 8 {:nodes #{3 4}} 9 {:nodes #{4 1}} 10 {:nodes #{1 5}}}))

(deftest ring-systems-include-fused-spiro-and-bridged-rings-and-exclude-links
  (let [edges [[1 2] [2 3] [3 4] [4 1] [2 5] [5 3]
               [5 6] [6 7] [7 5] [7 8] [8 3]
               [4 9] [9 10] [10 11] [11 9] [1 12]]
        doc (assoc m/blank
                   :nodes (into {} (for [id (range 1 13)] [id {:pos [id 0]}]))
                   :bonds (into {} (map-indexed #(vector (+ 20 %1) {:nodes (set %2)}) edges)))
        {:keys [ring system partial-ring?]} (editor/ring-selection-scopes doc [1 2 3 4])
        linked (editor/ring-selection-scopes doc [9 10 11])
        context {:document doc :selection #{[:nodes 12]} :ids {"junction" [:nodes 5]}}
        command {:op "select-ring" :atom "junction" :scope "system"}]
    (is partial-ring?)
    (is (= #{1 2 3 4} (m/selection-nodes doc ring)))
    (is (= (set (range 1 9)) (ring-fills/ring-system doc 6) (m/selection-nodes doc system)))
    (is (= (set (range 20 31)) (m/bonds-in-selection doc system)))
    (is (= #{9 10 11} (ring-fills/ring-system doc 9)))
    (is (nil? (ring-fills/ring-system doc 12)))
    (is (:partial-ring? linked))
    (is (nil? (:system linked)))
    (is (= system (:selection (agent/execute context command))))
    (is (= (conj system [:nodes 12]) (:selection (agent/execute context (assoc command :add true)))))
    (is (thrown-with-msg? js/Error #"must belong to a ring"
                          (agent/execute context (assoc command :atom 12))))))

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
        split (editor/document (editor/commit painted (m/connect doc 2 4)))
        [[shape attrs]] (nth (drawing/structure doc) 2)]
    (is (identical? blank (editor/preview-ring-fill blank blue)))
    (is (= square-with-branch (editor/document unpainted)))
    (is (= {face blue} (:ring-fills doc) (:ring-fills selected) (:ring-fills moved)))
    (is (= [:polygon blue true] [shape (:fill attrs) (:data-ring-fill attrs)]))
    (is (= (mapv (fn [p] (v/translate (v/rotate-degrees p 70) [20 30])) (ring-fills/points doc face))
           (:points (first (ring-fills/layers moved)))))
    (is (= {face blue (mapv #(ids [:nodes %]) face) blue} (:ring-fills copied)))
    (is (= square-with-branch (editor/document (editor/undo painted)) (editor/document cleared)))
    (is (= doc (editor/document (editor/redo (editor/undo painted))) (editor/document (editor/undo cleared))))
    (is (= {[1 2 4] blue [2 3 4] blue} (:ring-fills split)))
    (is (nil? (:ring-fills (m/delete-selection doc #{[:bonds 6]}))))
    (is (= doc (native/read (native/write doc)) (svg/read (svg/write doc))))
    (is (= (emf/color-ref blue)
           (first (for [[tag view] (records (emf/write doc)) :when (= tag 39)] (.getUint32 view 16 true)))))
    (is (seq (chemdraw/export-warnings doc)))
    (is (seq (cdxml/export-warnings doc)))))

(deftest only-a-complete-uniform-region-keeps-its-colour-when-a-seam-is-erased
  (let [blue-lower "#e1ecf3" sage "#E7EEE1"
        face [1 2 3 4] a [1 2 4] b [2 3 4]
        original (ring-fills/set-fill square-with-branch face blue)
        seam (m/next-id original)
        split (ring-fills/reconcile (m/connect original 2 4) original)
        erase #(m/erase-selection % #{[:bonds seam]})]
    (is (= {a blue b blue} (:ring-fills split)))
    (is (= {face blue} (:ring-fills (erase split))))
    (is (= {face blue} (:ring-fills (erase (ring-fills/set-fill split b blue-lower)))))
    (is (nil? (:ring-fills (erase (ring-fills/set-fill split b sage)))))
    (is (nil? (:ring-fills (erase (ring-fills/set-fill split b nil)))))
    (is (= {b blue} (:ring-fills (m/erase-selection split #{[:bonds 6]}))))))

(deftest ring-fill-stays-within-the-perimeter-through-a-multi-face-partition
  (let [outer [1 2 3 4] exterior [2 3 11]
        sage "#E7EEE1"
        before (-> square-with-branch
                   (assoc-in [:nodes 11] {:pos [24 6]})
                   (m/connect 2 11) (m/connect 3 11)
                   (ring-fills/set-fill outer blue) (ring-fills/set-fill exterior sage))
        spokes [2 3 4]
        divided (reduce #(m/connect %1 5 %2) before spokes)
        divided (ring-fills/reconcile divided before)
        internal (set (filter (fn [id] (some #{5} (get-in divided [:bonds id :nodes]))) (keys (:bonds divided))))
        merged (m/erase-selection divided (into #{} (map #(vector :bonds %)) internal))]
    (is (= (set (ring-fills/faces divided)) (set (keys (:ring-fills divided)))))
    (is (= {blue 4 sage 1} (frequencies (vals (:ring-fills divided)))))
    (is (= sage (get-in divided [:ring-fills exterior])))
    (is (= (:ring-fills before) (:ring-fills merged)))))

(deftest agent-bridge-and-delete-use-the-same-colour-inheritance
  (async done
    (let [face [1 2 3 4]
          base (-> square-with-branch
                   (m/delete-selection #{[:nodes 5]})
                   (ring-fills/set-fill face blue))
          command-plan (fn [document commands]
                         (agent/apply-plan document #{} {:version 1 :base (agent/revision document #{}) :commands commands}))]
      (-> (command-plan base [{:op "bridge" :ends [1 3] :length 1 :atoms ["crosspiece"]}])
          (.then (fn [{:keys [document ids]}]
                   (is (= {blue 2} (frequencies (vals (:ring-fills document)))))
                   (command-plan document [{:op "delete" :items [(ids "crosspiece")]}])))
          (.then (fn [{:keys [document]}]
                   (is (= {face blue} (:ring-fills document)))
                   (is (= (:nodes base) (:nodes document)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest chemdraw-resaves-retain-both-painted-bridge-faces
  (async done
    (let [read-xml (fn [folder] (cdxml/read (fs/readFileSync (str "test/fixtures/" folder "/painted-norbornane.cdxml") "utf8")))
          original (read-xml "transfer")
          native (read-xml "native")
          binary (-> (fs/readFileSync "test/fixtures/native/painted-norbornane.cdx") cdx/read chemdraw/read)]
      (doseq [document [native binary]]
        (is (= (:ring-fills original) (:ring-fills document)))
        (is (= 7 (count (:nodes document))))
        (is (= 8 (count (:bonds document))))
        (is (every? (fn [[id node]] (< (v/distance (:pos node) (get-in document [:nodes id :pos])) 0.003))
                    (:nodes original))))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [original native binary])))
          (.then (fn [results] (is (= (repeat 3 "C1CC2CCC1C2") (seq results))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest sweeping-across-rings-collects-intermediate-faces-in-one-edit
  (let [[two] (m/append-document square-with-branch square-with-branch [25 0])
        state (editor/arm-ring-fill (editor/create two) blue)
        stroke (-> state (editor/pointer-down [-16 6] {}) (editor/pointer-move [52 6] {}))
        saved (editor/pointer-up stroke [52 6] {})]
    (is (= 2 (count (:ring-fills (editor/document stroke)))))
    (is (= two (editor/document (editor/cancel stroke)) (editor/document (editor/undo saved))))
    (is (= [two] (get-in saved [:history :past])))
    (is (= (editor/document stroke) (editor/document saved)))))

(deftest sampling-and-matching-ring-fills-keep-document-history
  (let [face [1 2 3 4]
        colour "#dcebe6"
        filled (ring-fills/set-fill square-with-branch face colour)
        state (editor/arm-ring-fill (editor/create filled) blue)
        centre [6 6]
        preview (editor/pointer-down state centre {})
        sampling (editor/refresh-modifiers preview {:alt true})
        sampled (editor/pointer-up sampling centre {:alt true})
        repeated (-> sampled (editor/pointer-down centre {}) (editor/pointer-up centre {}))]
    (is (= blue (get-in (editor/document preview) [:ring-fills face])))
    (is (= filled (editor/document sampling) (editor/document sampled) (editor/document repeated)))
    (is (= "#DCEBE6" (editor/ring-fill-colour sampled)))
    (is (identical? (:history state) (:history sampled)))
    (is (identical? (:history state) (:history repeated)))))

(deftest sweep-uses-ring-interiors-and-the-same-face-priority-as-a-click
  (let [outer [1 2 3 4]
        [nested] (m/append-document square-with-branch
                                    (m/transform-selection square-with-branch #{} #(v/scale % 0.1)) [3 3])
        centre [3.5 3.5]
        inner (ring-fills/at nested centre)
        painted (ring-fills/set-fill nested outer blue)
        brush (editor/arm-ring-fill (editor/create painted) nil)
        sampled (-> brush (editor/pointer-down centre {:alt true}) (editor/pointer-up centre {:alt true}))]
    (is (some? inner))
    (is (not= inner outer))
    (is (= #{outer} (ring-fills/swept-faces nested [-2 2.2] [2.2 -2])
                     (ring-fills/swept-faces nested [2.2 -2] [-2 2.2])))
    (is (= #{} (ring-fills/swept-faces nested [-2 2] [2 -2])
                (ring-fills/swept-faces nested [-1 0] [13 0])
                (ring-fills/swept-faces nested [0 0] [0 0])))
    (is (= #{inner} (ring-fills/swept-faces nested [3.2 3.5] [4 3.5])
                     (ring-fills/swept-faces nested [3.5 3.5] [3.5 3.5])))
    (is (= inner (:face (ring-fills/interior-shape-at painted centre))))
    (is (= outer (:face (ring-fills/interior-shape-at painted [6 6]))))
    (is (= blue (editor/ring-fill-colour sampled)))
    (is (identical? (:history brush) (:history sampled)))
    (is (= #{outer inner} (ring-fills/swept-faces nested [-1 3.5] [13 3.5])))))

(deftest ring-fill-picking-follows-the-rendered-artwork-order
  (let [face [1 2 3 4]
        panel (fn [left right] (assoc (shapes/from-corners :rectangle [left -2] [right 14]) :filled? true))
        covered (assoc-in square-with-branch [:objects 11] (panel -2 14))
        partial (assoc-in covered [:objects 11] (panel 1 11))
        back (assoc-in covered [:objects 11 :layer] -1)
        [grouped-back] (m/group-items back (m/all-items back))
        other-ring (-> back
                       (assoc-in [:nodes 12] {:pos [30 2]})
                       (assoc-in [:nodes 13] {:pos [42 2]})
                       (m/connect 12 13))
        [other-back] (m/group-items other-ring #{[:nodes 12] [:objects 11]})
        arm (fn [doc colour] (editor/arm-ring-fill (editor/create doc) colour))
        target (fn [state point] (:face (editor/ring-fill-target (editor/pointer-move state point {}))))
        stroke (fn [state from to] (-> state (editor/pointer-down from {}) (editor/pointer-up to {})))
        centre [6 6]]
    (doseq [doc [covered partial other-back]]
      (is (nil? (target (arm doc blue) centre)))
      (is (= doc (editor/document (stroke (arm doc blue) centre centre)))))
    (doseq [doc [back grouped-back]]
      (is (= face (target (arm doc blue) centre)))
      (is (= {face blue} (:ring-fills (editor/document (stroke (arm doc blue) centre centre))))))
    (is (= face (target (arm partial blue) [0.45 6])))
    (doseq [doc [covered other-back]]
      (is (= doc (editor/document (stroke (arm doc blue) [-4 6] [15 6])))))
    (is (= {face blue} (:ring-fills (editor/document (stroke (arm partial blue) [-4 6] [15 6])))))
    (let [filled (ring-fills/set-fill covered face blue)
          sample (fn [doc] (-> (arm doc nil)
                               (editor/pointer-down centre {:alt true})
                               (editor/pointer-up centre {:alt true})))]
      (is (= filled (editor/document (stroke (arm filled nil) centre centre))))
      (is (nil? (editor/ring-fill-colour (sample filled))))
      (is (= blue (editor/ring-fill-colour (sample (assoc-in filled [:objects 11 :layer] -1))))))))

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
