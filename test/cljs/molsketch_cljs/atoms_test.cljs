(ns molsketch-cljs.atoms-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.model-test :refer [ethanol]]
            ["fs" :as fs]))

(defn text-of [document id] (apply str (map :text (drawing/atom-runs document id))))

(deftest literal-atom-nicknames-keep-the-atom-and-reopen-as-a-normal-label
  (let [pos [140 120]
        peers [[120 120] [140 95] [165 120] [140 145]]
        runs [{:text "Marker" :face 2 :font "Helvetica" :size 10}
              {:text "2" :face 32 :font "Helvetica" :size 10}
              {:text "-B" :face 1 :font "Arial" :size 12 :color "#3B7D87"}]
        chemistry #(select-keys % atoms/chemical-keys)]
    (doseq [degree (range 5)
            :let [node {:pos pos :elem :N :charge 1 :isotope 15 :hydrogen-count (- 4 degree)
                        :label "Marker2-B" :label-runs runs :label-pos [136 123.6] :label-anchor :start}
                  nodes (into {1 node} (map-indexed (fn [i p] [(+ i 2) {:pos p :elem :C}])) (take degree peers))
                  source (reduce #(m/connect %1 1 %2) (assoc m/blank :nodes nodes) (range 2 (+ 2 degree)))
                  binary (-> source chemdraw/write-binary cdx/read)
                  nickname (first (filter #(and (= 1 (:id %)) (= 0x8004 (:tag %))) (source/objects binary)))
                  fragment (first (filter #(= 0x8003 (:tag %)) (:children nickname)))
                  attachments (filter #(= 12 (chemdraw/number-prop % 0x400 0)) (:children fragment))]]
      (is (= 4 (chemdraw/number-prop nickname 0x400 0)))
      (is (= degree (count attachments)))
      (doseq [reopened [(chemdraw/read binary) (-> source cdxml/write-for-transfer cdxml/read)]
              :let [atom (get-in reopened [:nodes 1])]]
        (is (= (chemistry node) (chemistry atom)))
        (is (= pos (:pos atom)))
        (is (nil? (:abbreviation atom)))
        (is (= "Marker2-B" (:label atom)))
        (is (= (mapv :face runs) (mapv :face (:label-runs atom))))
        (is (= degree (count (:bonds reopened))))
        (is (> (m/next-id reopened) (source/maximum-id binary))))
      (when (= 1 degree)
        (let [without-marker (update nickname :children #(filterv (fn [child] (not= 0x8011 (:tag child))) %))
              ordinary (chemdraw/read (update-in binary [:children 0 :children 0 :children]
                                                  #(mapv (fn [child] (if (= 1 (:id child)) without-marker child)) %)))]
          (is (some? (get-in ordinary [:nodes 1 :abbreviation])) "An ordinary native nickname remains an abbreviation"))))))

(deftest chemdraw-resaved-literal-atom-nicknames
  (let [file "test/fixtures/native/styled-atom-nicknames.cdx"
        {:keys [nodes bonds]} (chemdraw/read (cdx/read (fs/readFileSync file)))
        controls [[21 "Free2-B" :O 18 nil [130 100] 2]
                  [41 "One2-B" :N 15 1 [295 100] 3]
                  [61 "Two2-B" :N 15 1 [130 205] 2]
                  [81 "Three2-B" :N 15 1 [295 205] 1]
                  [101 "Four2-B" :N 15 1 [130 310] 0]]]
    (is (= 15 (count nodes)))
    (is (= 10 (count bonds)))
    (doseq [[degree [id label elem isotope charge pos h]] (map-indexed vector controls)
            :let [node (nodes id)]]
      (is (= [label elem isotope charge pos h nil]
             ((juxt :label :elem :isotope :charge :pos :hydrogen-count :abbreviation) node)))
      (is (= (set (range (inc id) (+ id 1 degree)))
             (into #{} (comp (map :nodes) (filter #(contains? % id)) (map #(first (disj % id)))) (vals bonds))))))
  (let [file "test/fixtures/native/edited-styled-atom-nickname.cdxml"
        {:keys [nodes bonds]} (cdxml/read (fs/readFileSync file "utf8"))
        atom (nodes 4)]
    (is (= [2 1] [(count nodes) (count bonds)]))
    (is (= ["Marker2-B" :N 2 nil [118 50]]
           ((juxt :label :elem :hydrogen-count :abbreviation :pos) atom)))
    (is (= [["Marker" "Helvetica" 2 10] ["2" "Helvetica" 32 10] ["-B" "Arial" 1 12]]
           (mapv (juxt :text :font :face :size) (:label-runs atom))))
    (is (= "#3a7c86" (get-in atom [:label-runs 2 :color])))
    (is (= [113.83 54.29] (mapv #(/ (js/Math.round (* % 100)) 100) (:label-pos atom))))))

(deftest number-atoms-retains-chemistry-and-uses-the-supplied-order
  (let [[document a] (m/add-atom m/blank [30 30] {:elem :O :isotope 18 :atom-map 7 :atom-number-hidden? true})
        [document b] (m/add-atom document [44.4 30] {:elem :C})
        document (m/connect document a b)
        labelled (atoms/number-atoms document [b a] 5)]
    (is (= "5" (get-in labelled [:nodes b :atom-number])))
    (is (= "6" (get-in labelled [:nodes a :atom-number])))
    (is (nil? (get-in labelled [:nodes a :atom-number-hidden?])))
    (is (= 18 (get-in labelled [:nodes a :isotope])))
    (is (= 7 (get-in labelled [:nodes a :atom-map])))
    (is (= (:bonds document) (:bonds labelled)))
    (is (thrown? js/Error (atoms/number-atoms document [a a] 1)))
    (is (thrown? js/Error (atoms/number-atoms document [a] 0)))))

(deftest atom-definitions
  (doseq [[text expected] [["Cl" {:elem :Cl}] ["Br" {:elem :Br}] ["Og" {:elem :Og}]
                           ["NH2" {:elem :N :hydrogen-count 2}]
                           ["[15NH3+]" {:elem :N :isotope 15 :hydrogen-count 3 :charge 1}]
                           ["¹⁵NH₃⁺" {:elem :N :isotope 15 :hydrogen-count 3 :charge 1}]
                           ["NH₃²⁺" {:elem :N :hydrogen-count 3 :charge 2}]
                           ["NH3+2" {:elem :N :hydrogen-count 3 :charge 2}]
                           ["[NH₄⁺]" {:elem :N :hydrogen-count 4 :charge 1}]
                           ["¹⁸O⁻" {:elem :O :isotope 18 :charge -1}]
                           ["H₂O" {:elem :O :hydrogen-count 2}] ["H2O" {:elem :O :hydrogen-count 2}]
                           ["[H₂¹⁸O]" {:elem :O :isotope 18 :hydrogen-count 2}]
                           ["H₃O⁺" {:elem :O :hydrogen-count 3 :charge 1}]
                           ["HO⁻" {:elem :O :hydrogen-count 1 :charge -1}]
                           ["HF" {:elem :F :hydrogen-count 1}]
                           ["H₂O₂" {:elem :C :label "H₂O₂"}]
                           ["Fe³⁺" {:elem :Fe :charge 3}] ["Fe⁺³" {:elem :Fe :charge 3}]
                           ["Fe+3" {:elem :Fe :charge 3}] ["Fe3+" {:elem :Fe :charge 3}]
                           ["O−" {:elem :O :charge -1}] ["D" {:elem :H :isotope 2}] ["²H" {:elem :H :isotope 2}]
                           ["CH3•" {:elem :C :hydrogen-count 3 :radical 2}]
                           ["¹³CH₃•" {:elem :C :isotope 13 :hydrogen-count 3 :radical 2}]
                           ["CH2:" {:elem :C :hydrogen-count 2 :radical 1}]
                           ["CO₂H" {:elem :C :label "CO2H"}] ["OCH₃" {:elem :C :label "OCH3"}]
                           ["Boc" {:elem :C :label "Boc"}] ["R1" {:elem :C :label "R1"}]
                           ["R₁" {:elem :C :label "R₁"}] ["SO₄²⁻" {:elem :C :label "SO₄²⁻"}]]]
    (is (= expected (atoms/parse-label text))))
  (doseq [text ["" "\n" "0C" "C2+3" "Fe²⁺³" "NH99" "NH₉₉"]]
    (is (thrown? js/Error (atoms/parse-label text))))
  (is (= 118 (count atoms/element-set)))
  (is (= 118 (atoms/atomic-numbers :Og))))

(deftest editable-formulas-preserve-written-atom-properties
  (doseq [[source expected] [["¹⁸OH" "18OH"]
                             ["[15NH3+]" "15NH3+"]
                             ["NH₃²⁺" "NH3+2"]
                             ["¹⁷OH₀⁻" "17OH0-"]
                             ["¹³CH₃•" "13CH3•"]
                             ["CH2:" "CH2:"]
                             ["NH••" "NH••"]
                             ["D" "2H"]
                             ["O" "O"]]]
    (let [node (atoms/parse-label source)
          formula (atoms/editable-formula node)]
      (is (= expected formula))
      (is (= node (atoms/parse-label formula)))))
  (is (nil? (atoms/editable-formula {:elem :C :label "Boc"})))
  (is (nil? (atoms/editable-formula {:elem :C :label "¹³C" :generic-nickname true})))
  (is (nil? (atoms/editable-formula {:elem :O :charge -128})))
  (is (nil? (atoms/editable-formula (atoms/parse-label "[F,Cl]")))))

(deftest isolated-formulas-use-native-order-and-keep-scripts
  (doseq [[properties expected right?]
          [[{:elem :O} ["H" "2" "O"] true]
           [{:elem :F} ["HF"] true] [{:elem :Cl} ["HCl"] true]
           [{:elem :S} ["H" "2" "S"] true] [{:elem :Te :hydrogen-count 2} ["H" "2" "Te"] true]
           [{:elem :N} ["N" "H" "3"] false] [{:elem :P} ["P" "H" "3"] false]
           [{:elem :O :isotope 18} ["18" "O" "H" "2"] false]
           [{:elem :O :charge 1} ["O" "H" "3" "+"] false]
           [{:elem :O :charge -1} ["O" "H" "−"] false]
           [{:elem :O :radical 2} ["O" "H" "•"] false]
           [{:elem :O :hide-hydrogens? true} ["O"] false]
           [{:elem :O :label-alignment :left} ["O" "H" "2"] false]]]
    (let [document (assoc-in m/blank [:nodes 1] (assoc properties :pos [50 60]))
          label (drawing/label-layout document 1)]
      (is (= expected (mapv :text (:runs label))))
      (is (= (if right? "end" "start") (:anchor label)))))
  (let [water (assoc-in m/blank [:nodes 1] {:elem :O :pos [50 60]})
        bonded (m/connect (assoc-in water [:nodes 2] {:elem :C :pos [35 60]}) 1 2)
        label #(drawing/label-layout % 1)
        reopens [(-> water cdxml/write cdxml/read)
                 (-> water chemdraw/write cdx/write cdx/read chemdraw/read)]]
    (is (= "OH" (apply str (map :text (:runs (label bonded))))))
    (doseq [document (cons water reopens)]
      (is (= ["H" "2" "O"] (mapv :text (:runs (label document)))))
      (is (= 32 (bit-and 96 (:face (second (:runs (label document))))))))))

(deftest native-water-resaves-retain-the-typed-formula-chemistry
  (async done
    (let [file "test/fixtures/native/water-formulas"
          xml (cdxml/read (fs/readFileSync (str file ".cdxml") "utf8"))
          binary (chemdraw/read (cdx/read (fs/readFileSync (str file ".cdx"))))]
      (doseq [document [xml binary]
              :let [ids (sort (keys (:nodes document)))
                    labels (mapv #(drawing/label-layout document %) ids)]]
        (is (= ["H2O" "H2O" "18OH2"] (mapv #(apply str (map :text (:runs %))) labels)))
        (is (= ["end" "end" "start"] (mapv :anchor labels)))
        (is (= [2 2 2] (mapv #(m/hydrogens document %) ids)))
        (is (= [nil nil 18] (mapv #(get-in document [:nodes % :isotope]) ids))))
      (-> (js/Promise.all #js [(chemistry/write-smiles xml) (chemistry/write-smiles binary)])
          (.then (fn [smiles] (is (= "O.O.[18OH2]" (aget smiles 0) (aget smiles 1))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest property-preview-history-and-cancellation
  (let [start (assoc (editor/create ethanol) :selection #{[:nodes 3]})
        editing (-> start (editor/begin-atom-edit [0 0])
                    (editor/change-atom-field :label "15NH3+")
                    (editor/change-atom-field :charge "2")
                    (editor/change-atom-field :charge "1"))
        applied (editor/apply-atom-edit editing)]
    (is (= "15NH3+" (text-of (editor/document editing) 3)))
    (is (= 15 (get-in (editor/document editing) [:nodes 3 :isotope])))
    (is (empty? (get-in editing [:history :past])))
    (is (= ethanol (editor/document (editor/cancel editing))))
    (is (= 1 (count (get-in applied [:history :past]))))
    (is (= ethanol (editor/document (editor/undo applied))))
    (is (= (editor/document applied) (editor/document (editor/redo (editor/undo applied))))))
  (let [start (editor/create m/blank)
        editing (editor/begin-atom-edit start [50 60])
        invalid (editor/change-atom-field editing :isotope "bad")
        placed (editor/apply-atom-edit editing)]
    (is (= [50 60] (get-in (editor/document editing) [:nodes 1 :pos])))
    (is (:error (:atom-edit invalid)))
    (is (= invalid (editor/apply-atom-edit invalid)))
    (is (= m/blank (editor/document (editor/cancel editing))))
    (is (= 1 (count (:nodes (editor/document placed))))))
  (let [unchanged (-> (editor/create ethanol) (assoc :selection #{[:nodes 3]})
                      (editor/begin-atom-edit [0 0]) editor/apply-atom-edit)]
    (is (empty? (get-in unchanged [:history :past])))))

(deftest imported-label-editing-clears-derived-data
  (let [document (cdxml/read "<CDXML><page id='10'><fragment id='11'><n id='1' p='20 20' Element='7' NumHydrogens='2'><t id='12' p='24 24' BoundingBox='24 16 40 26'><s face='97' size='12'>NH2</s></t></n></fragment></page></CDXML>")
        state (-> (editor/create document) (assoc :selection #{[:nodes 1]}) (editor/adjust-charge 1))
        edited (editor/document state)
        node (get-in edited [:nodes 1])]
    (is (= "NH2+" (text-of edited 1)))
    (is (nil? (:label-pos node)))
    (is (= 1 (:label-face node)))
    (is (= 12 (get-in node [:style :font-size])))
    (is (= 1 (get-in (-> edited cdxml/write cdxml/read) [:nodes 1 :charge])))))

(deftest element-choice-replaces-chemical-fields-and-keeps-the-drawing
  (let [original (cdxml/read
                  (str "<CDXML><page id='10'><fragment id='11'><n id='1' p='20 20'/>"
                       "<n id='2' p='34.4 20' Element='8' Isotope='18' Charge='-1' NumHydrogens='0'>"
                       "<t id='4' p='34.4 24'><s face='64' size='12'>18</s><s face='97' size='12'>O</s>"
                       "<s face='64' size='12'>-</s></t></n><b id='3' B='1' E='2'/></fragment></page></CDXML>"))
        start (assoc (editor/create original) :selection #{[:nodes 2]})
        unchanged (editor/set-element start :O)
        applied (editor/set-element start :Cl)
        drawing (editor/document applied)
        edited (get-in drawing [:nodes 2])
        from-label (-> start (editor/begin-atom-edit [0 0]) (editor/change-atom-field :label "Cl")
                       editor/apply-atom-edit editor/document (get-in [:nodes 2]))]
    (is (= original (editor/document unchanged)))
    (is (empty? (get-in unchanged [:history :past])))
    (is (= {:elem :Cl} (select-keys edited atoms/chemical-keys) (select-keys from-label atoms/chemical-keys)))
    (is (= (get-in original [:nodes 2 :pos]) (:pos edited)))
    (is (= (:bonds original) (:bonds drawing)))
    (is (= 12 (get-in edited [:style :font-size])))
    (is (= 1 (:label-face edited)))
    (is (= original (editor/document (editor/undo applied))))
    (is (= 1 (count (get-in applied [:history :past]))))
    (doseq [restored [(-> drawing cdxml/write cdxml/read) (-> drawing chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (= "Cl" (text-of restored 2)))
      (is (= 12 (-> (typography/layout (drawing/style restored (get-in restored [:nodes 2]))
                                       (drawing/atom-runs restored 2)) :runs first :size)))
      (is (= {:elem :Cl} (select-keys (get-in restored [:nodes 2]) atoms/chemical-keys))))))

(deftest explicit-properties-override-the-new-element-defaults
  (let [original {:elem :C :pos [20 20] :charge -1 :radical 2 :isotope 13 :hydrogen-count 3
                  :valence 4 :mass-difference 1 :label "13CH3−•"}
        replaced (atoms/update-node original {:elem :N})
        explicit (atoms/update-node original {:elem :N :isotope 15 :hydrogen-count 4 :charge 1})
        charged (atoms/update-node original {:charge 1})]
    (is (= {:elem :N} (select-keys replaced atoms/chemical-keys)))
    (is (not-any? replaced [:label :valence :mass-difference]))
    (is (= {:elem :N :isotope 15 :hydrogen-count 4 :charge 1} (select-keys explicit atoms/chemical-keys)))
    (is (= {:elem :C :isotope 13 :hydrogen-count 3 :charge 1 :radical 2} (select-keys charged atoms/chemical-keys)))))

(deftest terminal-formula-leaves-a-visible-bond
  (let [base (assoc m/blank :nodes {1 {:pos [24 65]} 2 {:pos [38.4 65]}}
                   :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        start (assoc (editor/create base) :selection #{[:nodes 2]})
        preview (-> start (editor/begin-atom-edit [0 0]) (editor/change-atom-field :label "¹⁵NH₃⁺"))
        edited (editor/document preview)
        [a b] (drawing/visible-bond-axis edited 1 2)]
    (is (= [24 65] (get-in edited [:nodes 1 :pos])))
    (is (= 65 (get-in edited [:nodes 2 :pos 1])))
    (is (>= (- (first b) (first a)) (- (* 0.55 (get-in base [:style :bond-length])) 1e-8)))
    (is (= base (editor/document (editor/cancel preview))))))

(deftest label-typography-preserves-imported-formulas
  (let [source (str "<CDXML LabelFont='3'><fonttable><font id='3' name='Helvetica Bold'/></fonttable>"
                    "<page id='10'><fragment id='11'><n id='1' p='6 20'/>"
                    "<n id='2' p='35 20' Element='7' Charge='1' Isotope='15' NumHydrogens='3'>"
                    "<t p='30 23' BoundingBox='30 17 50 25'><s font='3' face='64' size='10'>15</s>"
                    "<s font='3' face='96' size='10'>NH3+</s></t></n><b id='3' B='1' E='2'/>"
                    "</fragment></page></CDXML>")
        original (cdxml/read source)
        start (assoc (editor/create original) :selection #{[:nodes 2]})
        edit (editor/begin-atom-edit start [0 0])
        invalid (editor/change-atom-field edit :label-size "0")
        regular (editor/change-atom-field edit :typeface "0")
        draft (-> invalid
                  (editor/change-atom-field :label-size "12.5")
                  (editor/change-atom-field :label-font "Arial")
                  (editor/change-atom-field :typeface "3"))
        applied (editor/apply-atom-edit draft)
        document (editor/document applied)]
    (is (get-in invalid [:atom-edit :error]))
    (is (= invalid (editor/apply-atom-edit invalid)))
    (is (every? #(= "Helvetica" (:font %)) (drawing/atom-runs (editor/document regular) 2)))
    (is (= "Helvetica" (get-in (atoms/update-node {:elem :O} {:label-face 0} "Helvetica Bold") [:style :font])))
    (is (nil? (get-in (editor/document draft) [:nodes 2 :label-box])))
    (is (drawing/bond-ink-box (drawing/bond document 3)))
    (is (= [6 20] (get-in document [:nodes 1 :pos])))
    (is (= [35 20] (get-in document [:nodes 2 :pos])))
    (is (= original (editor/document (editor/cancel draft)) (editor/document (editor/undo applied))))
    (is (= document (editor/document (editor/redo (editor/undo applied)))))
    (doseq [result [document (cdxml/read (cdxml/write document))
                    (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (let [runs (drawing/atom-runs result 2)]
        (is (= ["15" "NH" "3" "+"] (mapv :text runs)))
        (is (= [67 3 35 67] (mapv :face runs)))
        (is (every? #(= ["Arial" 12.5] [(:font %) (:size %)]) runs))
        (is (= (select-keys (get-in original [:nodes 2]) atoms/chemical-keys)
               (select-keys (get-in result [:nodes 2]) atoms/chemical-keys)))))))

(deftest a-blocked-label-keeps-its-parsed-formula-when-typography-is-corrected
  (let [initial (-> (editor/create ethanol)
                    (assoc :selection #{[:nodes 3]})
                    (editor/begin-atom-edit [0 0]))
        blocked (-> initial
                    (editor/change-atom-field :label-size "0")
                    (editor/change-atom-field :label "18OH"))
        corrected (editor/change-atom-field blocked :label-size "12")
        edited (editor/document (editor/apply-atom-edit corrected))]
    (is (get-in blocked [:atom-edit :error]))
    (is (= ethanol (editor/document blocked)))
    (is (= "18" (get-in blocked [:atom-edit :fields :isotope])))
    (is (nil? (get-in corrected [:atom-edit :error])))
    (is (= [:O 18 1] ((juxt :elem :isotope :hydrogen-count) (get-in edited [:nodes 3]))))))

(deftest label-display-settings-and-chemical-roundtrips
  (let [state (-> (editor/create ethanol) (assoc :selection #{[:nodes 1]})
                  (editor/begin-atom-edit [0 0])
                  (editor/change-atom-field :visibility "show") editor/apply-atom-edit)
        document (editor/document state)
        hidden (assoc-in document [:nodes 1 :hide-hydrogens?] true)]
    (is (= "CH3" (text-of document 1)))
    (is (= "C" (text-of hidden 1)))
    (doseq [restored [(-> hidden cdxml/write cdxml/read) (-> hidden chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (= :show (get-in restored [:nodes 1 :label-visibility])))
      (is (get-in restored [:nodes 1 :hide-hydrogens?])))
    (let [automatic (-> (editor/create (cdxml/read (cdxml/write hidden))) (assoc :selection #{[:nodes 1]})
                        (editor/begin-atom-edit [0 0])
                        (editor/change-atom-field :visibility "auto")
                        (editor/change-atom-field :show-hydrogens true) editor/apply-atom-edit editor/document
                        cdxml/write cdxml/read)]
      (is (nil? (get-in automatic [:nodes 1 :label-visibility])))
      (is (not (get-in automatic [:nodes 1 :hide-hydrogens?])))))
  (let [node (atoms/update-node {:pos [0 0] :elem :C :label "R"} {:charge 1})]
    (is (= "R+" (text-of (assoc m/blank :nodes {1 node}) 1)))))

(deftest explicit-hydrogens-have-the-same-chemical-identity
  (async done
    (let [cases [[{:elem :N :charge 1 :hydrogen-count 4} "[NH4+]"]
                 [{:elem :O :charge -1 :hydrogen-count 1} "[OH-]"]
                 [{:elem :C :isotope 13 :hydrogen-count 3 :radical 2} "[13CH3]"]
                 [{:elem :C :hydrogen-count 0} "[C]"]]]
      (-> (reduce (fn [promise [node smiles]]
                    (.then promise (fn [_]
                                     (let [document (assoc m/blank :nodes {1 (assoc node :pos [0 0])})]
                                       (-> (js/Promise.all (clj->js [(chemistry/write-smiles document)
                                                                   (chemistry/with-molecule (molfile/write-v3000 document) chemistry/smiles-of)
                                                                   (chemistry/canonical-smiles smiles)]))
                                           (.then #(is (= (aget % 0) (aget % 1) (aget % 2)))))))))
                  (js/Promise.resolve nil) cases)
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest charge-and-radical-shortcuts-update-all-selected-atoms
  (let [start (assoc (editor/create ethanol) :selection #{[:nodes 1] [:nodes 3]})
        charged (editor/adjust-charge start -1)
        radical (editor/cycle-radical start)]
    (is (= [-1 -1] (mapv #(get-in (editor/document charged) [:nodes % :charge]) [1 3])))
    (is (= 1 (count (get-in charged [:history :past]))))
    (is (= [2 2] (mapv #(get-in (editor/document radical) [:nodes % :radical]) [1 3])))
    (is (= ethanol (editor/document (editor/undo charged))))))

(deftest quick-charge-updates-only-ordinary-counted-hydrogens
  (let [source (-> (assoc-in ethanol [:nodes 3 :hydrogen-count] 1)
                   (assoc-in [:nodes 3 :isotope] 18))
        start (assoc (editor/create source) :selection #{[:nodes 3]})
        negative (editor/adjust-charge start -1)
        restored (editor/adjust-charge negative 1)
        node #(get-in (editor/document %) [:nodes 3])]
    (is (= {:charge -1 :hydrogen-count 0 :isotope 18}
           (select-keys (node negative) [:charge :hydrogen-count :isotope])))
    (is (= source (editor/document (editor/undo negative))))
    (is (= 1 (:hydrogen-count (node restored))))
    (is (nil? (:charge (node restored))))
    (is (= (:bonds source) (:bonds (editor/document negative))))
    (is (= 1 (:hydrogen-count (atoms/adjust-charge (assoc-in source [:nodes 3 :radical] 2) 3 -1)))))
  (let [ammonia (assoc m/blank :nodes {1 {:pos [20 20] :elem :N :hydrogen-count 3}})
        ion (atoms/adjust-charge ammonia 1 1)
        custom (assoc-in ammonia [:nodes 1 :hydrogen-count] 2)
        radical (assoc-in ammonia [:nodes 1 :radical] 2)]
    (is (= [1 4] ((juxt :charge :hydrogen-count) ion)))
    (is (= [1 2] ((juxt :charge :hydrogen-count) (atoms/adjust-charge custom 1 1))))
    (is (= [1 3 2] ((juxt :charge :hydrogen-count :radical) (atoms/adjust-charge radical 1 1))))
    (is (= [2 4] ((juxt :charge :hydrogen-count) (atoms/adjust-charge (assoc-in ammonia [:nodes 1] ion) 1 1))))))

(deftest inspector-charge-previews-valence-and-preserves-label-placement
  (let [source (update-in ethanol [:nodes 3] assoc :hydrogen-count 1 :isotope 18 :label-alignment :above)
        start (assoc (editor/create source) :selection #{[:nodes 3]})
        draft (editor/begin-atom-edit start [0 0])
        anion (editor/change-atom-field draft :charge "-1")
        neutral (editor/change-atom-field anion :charge "0")
        explicit (-> anion (editor/change-atom-field :hydrogens "1") editor/apply-atom-edit)
        properties (juxt :charge :hydrogen-count :isotope :label-alignment)]
    (is (= [-1 0 18 :above] (properties (get-in anion [:atom-edit :preview :nodes 3]))))
    (is (= (properties (atoms/adjust-charge source 3 -1)) (properties (get-in anion [:atom-edit :preview :nodes 3]))))
    (is (= [nil 1 18 :above] (properties (get-in neutral [:atom-edit :preview :nodes 3]))))
    (is (= "1" (get-in neutral [:atom-edit :preview-hydrogens])))
    (is (= (:history start) (:history (editor/apply-atom-edit neutral))))
    (is (= [-1 1 18 :above] (properties (get-in (editor/document explicit) [:nodes 3])))))
  (let [draft (-> (editor/create ethanol) (assoc :selection #{[:nodes 1]})
                  (editor/begin-atom-edit [0 0])
                  (editor/change-atom-field :label "OH")
                  (editor/change-atom-field :charge "-1"))
        edited (editor/document (editor/apply-atom-edit draft))]
    (is (= [:O -1 0] ((juxt :elem :charge :hydrogen-count) (get-in edited [:nodes 1]))))))

(deftest radical-changes-keep-ordinary-explicit-counts-in-step-with-valence
  (let [source (assoc-in ethanol [:nodes 3 :hydrogen-count] 1)
        start (assoc (editor/create source) :selection #{[:nodes 3]})
        doublet (editor/cycle-radical start)
        restored (editor/cycle-radical doublet)
        direct (annotations/toggle-doublet source 3)
        draft (-> (editor/begin-atom-edit start [0 0])
                  (editor/change-atom-field :radical "2"))
        properties #(select-keys (get-in % [:nodes 3]) [:elem :radical :hydrogen-count])]
    (is (= {:elem :O :radical 2 :hydrogen-count 0}
           (properties (editor/document doublet))
           (properties direct)
           (properties (editor/document draft))))
    (is (= (properties source) (properties (editor/document restored))))
    (is (= source (editor/document (editor/undo doublet))))
    (is (= "0" (get-in draft [:atom-edit :preview-hydrogens])))
    (is (= 1 (get-in (editor/document (editor/change-atom-field draft :hydrogens "1")) [:nodes 3 :hydrogen-count])))))

(deftest radical-cycle-respects-bond-order-and-keeps-custom-counts
  (doseq [[elem order hydrogens charges expected]
          [[:C 1 3 {} [[2 2] [3 1] [1 1] [nil 3]]]
           [:N 1 2 {} [[2 1] [3 0] [1 0] [nil 2]]]
           [:C 3 1 {} [[2 0] [nil 1]]]
           [:O 1 2 {:charge 1} [[2 1] [3 0] [1 0] [nil 2]]]
           [:O 1 3 {} [[2 3] [nil 3]]]]]
    (let [source (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 (merge {:pos [14 0] :elem elem :hydrogen-count hydrogens} charges)})
                     (m/connect 1 2 {:order order}))
          states (rest (iterate editor/cycle-radical (assoc (editor/create source) :selection #{[:nodes 2]})))]
      (is (= expected (mapv (comp (juxt :radical :hydrogen-count) #(get-in % [:nodes 2]) editor/document)
                            (take (count expected) states))))))
  (let [source (reduce #(m/connect %1 1 %2)
                       (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [-14 0]} 3 {:pos [14 0]}
                                              4 {:pos [0 -14]} 5 {:pos [0 14]}})
                       [2 3 4 5])
        state (editor/cycle-radical (assoc (editor/create source) :selection #{[:nodes 1]}))]
    (is (= source (editor/document state)))
    (is (re-find #"needs room" (:message state))))
  (let [node (atoms/update-node {:pos [14 0]} {:label "Boc"})
        source (assoc m/blank :nodes {1 node})]
    (is (thrown-with-msg? js/Error #"Expand the abbreviation"
                          (annotations/toggle-doublet source 1)))))

(deftest benzoate-retains-its-charge-when-resaved-in-chemdraw
  (async done
    (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/charged-benzoate.cdxml" "utf8"))
          saved (cdxml/read (fs/readFileSync "test/fixtures/native/benzoate-resaved.cdxml" "utf8"))
          site (first (for [[id node] (:nodes authored) :when (= -1 (:charge node))] id))
          pose (fn [document] (get-in document [:nodes site :pos]))
          signature (fn [document]
                      [(get-in document [:nodes site :charge]) (m/hydrogens document site)
                       (m/bond-order document site) (text-of document site)])]
      (is (= [9 9] (mapv #(count (get saved %)) [:nodes :bonds])))
      (is (= [-1 0 1 "O-"] (signature authored) (signature saved)))
      (is (every? #(< (abs %) 0.005) (map - (pose authored) (pose saved))))
      (-> (chemistry/write-smiles saved)
          (.then #(do (is (= "O=C([O-])c1ccccc1" %)) (done)))
          (.catch #(do (is false (str %)) (done)))))))

(deftest replacing-an-imported-nickname-clears-its-old-graph
  (let [document (cdxml/read "<CDXML><page id='10'><fragment id='11'><n id='1' p='20 20' NodeType='Nickname'><t id='12'><s>Ph</s></t><fragment id='21'><n id='22' p='20 20'/></fragment></n></fragment></page></CDXML>")
        edited (-> (editor/create document) (assoc :selection #{[:nodes 1]}) (editor/set-element :N) editor/document)
        tree (chemdraw/write edited)
        all (tree-seq #(seq (:children %)) :children tree)]
    (is (empty? (:warnings edited)))
    (is (= "NH3" (text-of edited 1)))
    (is (not-any? #(= 22 (:id %)) all))
    (is (nil? (chemdraw/prop (first (filter #(= 1 (:id %)) all)) 0x400)))
    (is (= 1 (count (:nodes (-> edited cdxml/write cdxml/read)))))))

(deftest native-radical-and-styled-charge-runs
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/atom-properties.cdxml" "utf8"))]
    (doseq [[id expected face] [[6 "CH2:" 1] [7 "CH3•" 65] [8 "CH2:" 1] [9 "D" 0] [16 "Fe3+" 64]]]
      (is (= expected (text-of document id)))
      (is (= face (:face (last (get-in document [:nodes id :label-runs]))))))
    (doseq [[id rise] [[6 0] [7 -3.5987]]]
      (let [run (last (:runs (typography/layout (drawing/style document (get-in document [:nodes id]))
                                              (drawing/atom-runs document id))))]
        (is (< (abs (- 18.6145 (:x run))) 0.001))
        (is (< (abs (- rise (:y run))) 0.001)))))
  (doseq [radical [1 2 3]]
    (let [node {:elem :C :pos [0 0] :radical radical :hydrogen-count (if (= radical 2) 3 2)}
          document (assoc m/blank :nodes {1 node})
          restored (cdxml/read (cdxml/write document))]
      (is (= radical (get-in restored [:nodes 1 :radical])))
      (is (= (text-of document 1) (text-of restored 1))))))

(deftest aromatic-hydrogen-overrides-survive-both-mol-versions
  (async done
    (let [aromatic-ring (fn [size hydrogen-count]
                          (let [ring (:document (construction/ring m/blank {:at [0 0] :size size}))
                                id (apply min (keys (:nodes ring)))]
                            [(-> ring
                                 (update-in [:nodes id] assoc :elem :N :hydrogen-count hydrogen-count)
                                 (update :bonds update-vals #(assoc % :order 1.5))) id]))
          [pyrrole nitrogen] (aromatic-ring 5 1)
          [pyridine ring-nitrogen] (aromatic-ring 6 0)
          methylated (construction/extend-bond pyrrole nitrogen [0 -30] {:order 1} false)
          pyridinium (construction/extend-bond pyridine ring-nitrogen [0 -30] {:order 1} false)
          furan (update-in pyrrole [:nodes nitrogen] assoc :elem :O :hydrogen-count 0)
          pyrrolide (update-in pyrrole [:nodes nitrogen] assoc :charge -1 :hydrogen-count 0)
          examples [[pyrrole "c1cc[nH]c1"] [methylated "Cn1cccc1"]
                    [pyridine "c1ccncc1"] [pyridinium "C[n+]1ccccc1"]
                    [furan "c1ccoc1"] [pyrrolide "c1cc[n-]c1"]]]
      (-> (js/Promise.all
           (clj->js (for [[document expected] examples
                          writer [molfile/write-v2000 molfile/write-v3000]]
                      (.then (chemistry/with-molecule (writer document) chemistry/smiles-of)
                             #(is (= expected %))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest multivalent-charges-use-explicit-superscript-digits
  (let [document (assoc m/blank :nodes {1 {:elem :Fe :charge 3 :pos [0 0]}})
        source (cdxml/write document)
        restored (cdxml/read source)]
    (is (= ["Fe" "3" "+"] (mapv :text (chemdraw/native-label-runs document 1))))
    (is (= [96 64 96] (mapv :face (chemdraw/native-label-runs document 1))))
    (is (= "Fe3+" (text-of restored 1)))
    (is (= 3 (get-in restored [:nodes 1 :charge])))))

(deftest native-hydrogen-first-label-is-a-single-atom
  (async done
    (let [source (str "<CDXML><page id='10'><fragment id='11'>"
                      "<n id='1' p='35 20'/>"
                      "<n id='2' p='20 20' Element='8' NumHydrogens='1' LabelDisplay='Right'>"
                      "<t id='12' p='23 24' LabelAlignment='Left'><s face='96' size='10'>HO</s></t></n>"
                      "<b id='3' B='1' E='2'/></fragment></page></CDXML>")
          document (cdxml/read source)
          oxygen (get-in document [:nodes 2])
          from-cdx (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
      (is (= "HO" (text-of document 2) (text-of from-cdx 2)))
      (is (atoms/simple-label? oxygen))
      (is (not (atoms/simple-label? (dissoc oxygen :label-runs))))
      (is (not (atoms/simple-label? (assoc oxygen :hydrogen-count 0))))
      (is (= source (cdxml/write document)))
      (-> (js/Promise.all #js [(chemistry/write-smiles document) (chemistry/write-smiles from-cdx)])
          (.then (fn [results] (is (= ["CO" "CO"] (vec (array-seq results)))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
