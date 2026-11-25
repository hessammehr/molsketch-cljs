(ns molsketch-cljs.model-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.history :as history]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.symbols :as symbols]
            ["fs" :as fs]))

(def ethanol
  (assoc m/blank
         :style m/reference-style
         :nodes {1 {:pos [0 0]} 2 {:pos [12 -7]} 3 {:pos [24 0] :elem :O}}
         :bonds {4 {:nodes #{1 2} :ends [1 2]} 5 {:nodes #{2 3} :ends [2 3]}}))

(deftest appended-items-use-the-next-id-of-their-own-drawing
  (let [document (assoc ethanol :last-id 80 :schemes {81 [{:id 92}]})
        [first-edit carbon] (m/add-atom document [38 3])
        connected (m/connect first-edit 3 carbon)
        [branched oxygen] (m/add-atom document [40 -10] {:elem :O})]
    (is (= 93 (m/next-id document) carbon oxygen))
    (is (= :O (get-in branched [:nodes oxygen :elem])))
    (is (= [3 carbon] (m/ends (get-in connected [:bonds 94]))))
    (is (identical? connected (m/connect connected carbon 3)))
    (is (= 95 (m/next-id connected)))
    (is (= 106 (m/next-id (assoc-in connected [:objects 105] {:kind :plus :pos [0 20]}))))
    (is (= 94 (m/next-id (update connected :bonds dissoc 94))))))

(deftest displayed-lone-pairs-respect-implicit-hydrogens-and-formal-charge
  (let [oxygen 3
        neutral (-> ethanol (annotations/set-lone-pair oxygen [24 -25] true)
                    (annotations/set-lone-pair oxygen [24 25] true))
        protonated (annotations/adjust-charge neutral oxygen 1 true)
        committed (editor/commit (editor/create neutral) protonated)
        drawn (editor/document committed)
        marks #(filter (fn [mark] (= :lone-pair (:symbol mark))) (drawing/atom-symbols % oxygen))]
    (is (= 2 (annotations/lone-pair-capacity neutral oxygen)))
    (is (= 1 (m/hydrogens neutral oxygen)))
    (is (= 2 (count (marks neutral))))
    (is (thrown-with-msg? js/Error #"different charge or hydrogen count"
                          (annotations/set-lone-pair neutral oxygen [49 0] true)))
    (is (= 1 (annotations/lone-pair-capacity drawn oxygen)))
    (is (= 2 (m/hydrogens drawn oxygen)))
    (is (= 1 (get-in drawn [:nodes oxygen :charge])))
    (is (= 1 (count (marks drawn))))
    (is (= neutral (editor/document (editor/undo committed))))
    (let [anion (annotations/adjust-charge neutral oxygen -1 false)
          anion (annotations/set-lone-pair anion oxygen [49 0] true)]
      (is (= 0 (m/hydrogens anion oxygen)))
      (is (= 3 (annotations/lone-pair-capacity anion oxygen)))
      (is (= 3 (count (marks anion)))))))

(deftest new-artwork-uses-the-supplied-reference-style
  (is (= {:bond-length 14.3984375 :line-width 0.907073974609375 :bold-width 2
          :bond-spacing 0.18 :margin 1.6015625 :hash-spacing 1.92755126953125
          :font "Helvetica" :font-size 10 :color "#000000"}
         (:style m/blank))))

(deftest sampling-a-bond-copies-stroke-settings-and-keeps-chemical-attributes
  (let [target {:nodes #{1 2} :ends [2 1] :order 2 :display :dash :display2 :solid
                :double-side -1 :style {:line-width 0.75 :bond-spacing-abs 1.8 :font "Helvetica"}}
        sample {:nodes #{2 3} :ends [2 3] :order 3
                :style {:color "#3B7E88" :bold-width 2.5 :margin 2 :hash-spacing 2.25 :bond-spacing 0.2}}
        doc (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [15 0]} 3 {:pos [15 20]}}
                           :bonds {4 target 5 sample})
        matched (m/match-bond-style doc 4 5)
        bond (get-in matched [:bonds 4])
        style (:style bond)]
    (is (= (dissoc target :style) (dissoc bond :style)))
    (is (= (:nodes doc) (:nodes matched)))
    (is (= sample (get-in matched [:bonds 5])))
    (is (= {:color "#3B7E88" :bold-width 2.5 :margin 2 :hash-spacing 2.25
            :font "Helvetica" :bond-spacing-abs 4} style))
    (is (identical? matched (m/match-bond-style matched 4 5)))
    (is (= 1.8 (get-in (m/match-bond-style (assoc-in doc [:bonds 5 :order] 1) 4 5)
                        [:bonds 4 :style :bond-spacing-abs])))
    (is (thrown-with-msg? js/Error #"Choose another bond" (m/match-bond-style doc 4 4)))))

(deftest lone-pair-directions-follow-the-atom-transform
  (let [pair {:symbol :lone-pair :offset [0 -6] :separation [3 0]}
        doc (assoc-in ethanol [:nodes 3 :chemical-symbols] [pair])
        direction (fn [f]
                    (-> (get-in doc [:nodes 3]) (m/transform-node f) :chemical-symbols first :separation))]
    (is (< (v/distance [0 -3] (direction #(v/rotate-degrees % 90))) 1e-9))
    (is (= [-3 0] (direction (fn [[x y]] [(- x) y]))))
    (is (= [3 0] (direction #(v/scale % 2))))
    (let [legacy (assoc-in doc [:nodes 3 :chemical-symbols] [(dissoc pair :separation)])
          [left right] (symbols/dot-centres (first (drawing/atom-symbols legacy 3)))]
      (is (= (second left) (second right)))
      (is (< (abs (- 2.53 (- (first right) (first left)))) 1e-9)))))

(deftest history-boundaries
  (let [h (-> (history/create ethanol)
              (history/commit (m/transform-selection ethanol #{[:nodes 3]} #(v/translate % [10 0]))))]
    (is (= 1 (count (:past h))))
    (is (= ethanol (:present (history/undo h))))
    (is (= h (history/redo (history/undo h))))
    (is (= h (history/commit h (:present h))))
    (is (empty? (:future (history/commit (history/undo h) m/blank))))))

(deftest erasing-bonds-removes-only-newly-isolated-skeletal-ends
  (let [document (-> ethanol (assoc-in [:nodes 2 :isotope] 13) (assoc-in [:nodes 6] {:pos [60 60]}))
        erased (m/erase-selection document #{[:bonds 4] [:bonds 5]})]
    (is (empty? (:bonds erased)))
    (is (= (dissoc (:nodes document) 1) (:nodes erased)))
    (is (= document (m/erase-selection document #{})))))

(deftest selection-integrity
  (is (= #{1 2 3} (m/component ethanol 1)))
  (is (= #{1 2} (set (keys (:nodes (m/selected-document ethanol #{[:bonds 4]}))))))
  (is (= #{4} (set (keys (:bonds (m/selected-document ethanol #{[:nodes 1] [:nodes 2]}))))))
  (let [deleted (m/delete-selection ethanol #{[:nodes 2]})]
    (is (= 2 (count (:nodes deleted))))
    (is (empty? (:bonds deleted))))
  (let [joined (m/join-atoms ethanol 2 1)]
    (is (= #{1 3} (set (keys (:nodes joined)))))
    (is (= [1 3] (m/ends (first (vals (:bonds joined))))))))

(deftest joining-atoms-does-not-transfer-a-fishhook-to-a-different-dot
  (let [radical (fn [pos offset]
                  {:pos pos :radical 2
                   :chemical-symbols [{:symbol :electron :electron-id 1 :offset offset}]})
        anchor (fn [id] {:item [:nodes id] :electron-id 1})
        arrow {:kind :arrow :arrow-type :fishhook :from [5 8] :to [40 10]}
        doc (assoc m/blank :nodes {1 (radical [0 0] [2 5]) 2 (radical [14 0] [7 2])}
                   :objects {3 (assoc arrow :anchors {:from (anchor 1)})
                             4 (assoc arrow :anchors {:from (anchor 2)})})
        joined (m/join-atoms doc 1 2)]
    (is (= {2 (get-in doc [:nodes 2])} (:nodes joined)))
    (is (= arrow (get-in joined [:objects 3])))
    (is (= (get-in doc [:objects 4]) (get-in joined [:objects 4])))))

(deftest a-copied-reaction-uses-only-the-selected-annotations
  (let [step {:id 11 :reactants [[1 2] [3]] :products [[4]] :arrows [9]
              :pluses [10] :above [{:object 6} {:atoms [7 8]}]
              :manual-map [[1 4]]}
        base (-> (assoc m/blank :nodes (into {} (for [id [1 2 3 4 7 8]] [id {:pos [(* id 14) 0]}]))
                                :objects {6 {:kind :text :text "Heat" :pos [60 -18]}
                                          9 {:kind :arrow :from [53 0] :to [68 0]}
                                          10 {:kind :plus :pos [40 0]}}
                                :schemes {12 [step]})
                 (m/connect 1 2) (m/connect 7 8))
        selection #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4] [:nodes 7] [:objects 9] [:objects 6]}
        copied (m/copy-document base selection)]
    (is (= (assoc step :pluses [] :above [{:object 6}]) (get-in copied [:schemes 12 0])))
    (is (= #{1 2 3 4 7} (set (keys (:nodes copied)))))
    (is (= #{6 9} (set (keys (:objects copied)))))
    (is (empty? (:schemes (m/copy-document base (disj selection [:nodes 2])))))
    (is (empty? (:schemes (m/copy-document base (disj selection [:objects 9])))))
    (is (= step (get-in (m/copy-document base (m/all-items base)) [:schemes 12 0])))
    (is (= base (m/copy-document base #{})))))

(deftest picking-bonds-keeps-endpoints-without-adding-unpicked-edges
  (let [step {:id 18 :reactants [[1 2 3 4]] :products [[9]] :arrows [17] :above [{:atoms [5 6 7 8]}]}
        base (-> (assoc m/blank :nodes (into {} (for [id (range 1 11)] [id {:pos [(* id 14) 0]}])))
                 (m/connect 1 2) (m/connect 2 3) (m/connect 3 4)
                 (m/connect 5 6) (m/connect 6 7) (m/connect 7 8)
                 (assoc :objects {17 {:kind :arrow :from [125 0] :to [160 0]}} :schemes {19 [step]}))
        sparse #{[:bonds 11] [:bonds 13]}
        reagent #{[:bonds 14] [:bonds 16]}
        route #{[:nodes 9] [:objects 17]}
        reactant (m/molecular-items base #{1 2 3 4})]
    (doseq [pick [m/selected-document m/copy-document]]
      (let [fragment (pick base sparse)]
        (is (= #{1 2 3 4} (set (keys (:nodes fragment)))))
        (is (= #{11 13} (set (keys (:bonds fragment))))))
      (is (empty? (:schemes (pick base (into route (into sparse reagent)))))))
    (let [selection (into route (into reactant reagent))]
      (is (empty? (:schemes (m/selected-document base selection))))
      (is (= [(assoc step :above [])] (get-in (m/copy-document base selection) [:schemes 19]))))
    (is (= (:schemes base) (:schemes (m/copy-document base (m/all-items base)))))))

(deftest chemistry-and-degenerate-geometry
  (is (= 3 (m/hydrogens ethanol 1)))
  (is (= 2 (m/hydrogens ethanol 2)))
  (is (= 1 (m/hydrogens ethanol 3)))
  (is (= [0 0] (v/normalize [0 0] 1)))
  (is (= [[0 0] [0 0]] (v/clip-line [0 0] [0 0] 2 2)))
  (is (= 4 (count (:nodes (m/sprout ethanol 1))))))

(deftest bond-lookups-follow-the-drawing-version
  (let [double (m/edit-bond ethanol 5 {:order 2})
        detached (m/delete-selection double #{[:bonds 5]})]
    (doseq [[document neighbours order] [[ethanol #{1 3} 2] [double #{1 3} 3] [detached #{1} 1] [ethanol #{1 3} 2]]]
      (is (= neighbours (m/neighbours document 2)))
      (is (= order (m/bond-order document 2))))))

(deftest terminal-extensions-match-native-ethyl-bonds
  (let [native (cdxml/read (fs/readFileSync "test/fixtures/native/terminal-ethyl.cdxml" "utf8"))]
    (doseq [[anchor end] [[2 113] [5 115] [8 117] [11 119] [14 121] [17 123] [21 109] [26 111]]]
      (let [before (m/delete-selection native #{[:nodes end]})
            expected (get-in native [:nodes end :pos])
            actual (m/sprout-position before anchor 1)]
        (is (< (v/distance actual expected) 0.01) (str "Native continuation at atom " anchor))))
    (let [before (m/delete-selection native #{[:nodes 113]})
          [x y] (m/sprout-position before 2 1)
          [with-blocker _] (m/add-atom before [x y])]
      (is (< y 110 (second (m/sprout-position with-blocker 2 1)))))))

(deftest portable-vector-export
  (let [source (svg/write (assoc-in ethanol [:nodes 3 :label] "<OH&>"))]
    (is (.includes source "xmlns=\"http://www.w3.org/2000/svg\""))
    (is (.includes source "stroke-width=\"0.907073974609375\""))
    (is (.includes source "font-family=\"Helvetica, Arial, sans-serif\""))
    (is (.includes source "xml:space=\"preserve\""))
    (is (.includes source "&lt;OH&amp;&gt;"))
    (is (not (.includes source "selected")))
    (is (not (.includes source "NaN"))))
  (is (.includes (svg/write m/blank) "viewBox=")))

(deftest labels-face-their-bonds
  (let [left (assoc-in ethanol [:nodes 1 :elem] :O)
        right (assoc-in ethanol [:nodes 3 :elem] :O)]
    (is (= "HO" (apply str (map :text (:runs (drawing/label-layout left 1))))))
    (is (= "end" (:anchor (drawing/label-layout left 1))))
    (is (= "OH" (apply str (map :text (:runs (drawing/label-layout right 3)))))))
  (is (= "H2NHN" (apply str (map :text (drawing/reverse-formula-runs (drawing/formula-runs "NHNH2")))))))

(deftest visible-hydrogens-respect-charge-and-carbon-adornments
  (doseq [[node expected] [[{:elem :Cl :charge -1} "Cl-"]
                          [{:elem :O :charge -1} "OH-"]
                          [{:elem :N :charge 1} "NH4+"]
                          [{:elem :N :charge -1} "NH2-"]
                          [{:elem :B :charge -1} "BH4-"]
                          [{:elem :C} "CH4"]
                          [{:elem :C :isotope 13} "13CH4"]
                          [{:elem :C :radical 2} "CH3•"]]]
    (let [document (assoc m/blank :nodes {1 (assoc node :pos [0 0])})]
      (is (= expected (apply str (map :text (drawing/atom-runs document 1)))))))
  (let [document (assoc m/blank :nodes {1 {:pos [0 0] :elem :C :radical 2 :valence 3} 2 {:pos [30 0]}}
                        :bonds {3 {:ends [1 2] :nodes #{1 2}}})]
    (is (= 2 (m/hydrogens document 1)) "MOL valence already includes the radical adjustment")
    (is (= "CH2•" (apply str (map :text (drawing/atom-runs document 1)))))))

(deftest warnings-follow-the-affected-items
  (let [warning {:kind :unsupported-chemistry :items #{[:nodes 3]}}
        document (assoc ethanol :warnings [warning])
        selected (m/selected-document document #{[:nodes 1] [:nodes 2]})
        [inserted selection] (m/append-document document document [50 50])
        copied (m/selected-document inserted selection)
        warned (first (:items (first (:warnings copied))))]
    (is (empty? (:warnings selected)))
    (is (empty? (:warnings (m/delete-selection document #{[:nodes 3]}))))
    (is (= 1 (count (:warnings copied))))
    (is (contains? selection warned))
    (is (not= [:nodes 3] warned))))
