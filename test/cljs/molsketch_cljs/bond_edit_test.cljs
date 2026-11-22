(ns molsketch-cljs.bond-edit-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.bonds-test :refer [native-bond-strokes]]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(deftest native-reacting-centre-annotations-retain-type-and-visibility
  (let [source (-> (fs/readFileSync "test/fixtures/native/reacting-centres.cdx") cdx/read chemdraw/read)
        expected [:centre :made-or-broken :order-changed :made-or-changed :not-centre :unchanged :unmapped]
        centres #(mapv (comp :reaction-center val) (sort-by key (:bonds %)))
        first-bond (first (sort (keys (:bonds source))))
        hidden (m/edit-bond source first-bond {:reaction-center-hidden? true})
        reopened (cdxml/read (cdxml/write hidden))
        cleared (m/edit-bond reopened first-bond {:reaction-center nil})
        round-trip (-> cleared chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= expected (centres source) (centres reopened)))
    (is (= 4 (count (drawing/bond-query-layouts source))))
    (is (= 3 (count (drawing/bond-query-layouts reopened))))
    (is (true? (get-in reopened [:bonds first-bond :reaction-center-hidden?])))
    (is (= (assoc expected 0 nil) (centres round-trip)))))

(deftest bond-order-queries-use-chemdraw-masks-and-keep-their-meaning-when-edited
  (let [expected [:single-or-double :single-or-aromatic :double-or-aromatic :any nil]
        orders #(mapv (comp :query-order val) (sort-by key (:bonds %)))
        binary (-> (fs/readFileSync "test/fixtures/native/bond-order-queries.cdx") cdx/read chemdraw/read)
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/bond-order-queries.cdxml" "utf8"))
        first-bond (first (sort (keys (:bonds xml))))
        edited (construction/change-bond xml first-bond {:query-order :double-or-aromatic :topology :chain})
        generated (cdxml/write edited)
        reopened (cdxml/read generated)
        triple (construction/change-bond reopened first-bond {:order 3})
        assert-mol (fn [write]
                     (let [source (write (chemistry/mol-graph xml))
                           parsed (molfile/read source)
                           first-query (first (sort (keys (:bonds parsed))))
                           changed (construction/change-bond parsed first-query {:query-order :any})]
                       (is (= expected (orders parsed)))
                       (is (= source (molfile/write parsed)))
                       (is (= :any (first (orders (molfile/read (molfile/write changed))))))))]
    (is (= expected (orders binary) (orders xml)))
    (is (not-any? #(= :bond-order (:feature %)) (:warnings binary)))
    (is (str/includes? generated "Order=\"2 1.5\""))
    (is (= :double-or-aromatic (get-in reopened [:bonds first-bond :query-order])))
    (is (= :chain (get-in reopened [:bonds first-bond :topology])))
    (is (= 3 (get-in triple [:bonds first-bond :order])))
    (is (nil? (get-in triple [:bonds first-bond :query-order])))
    (is (thrown-with-msg? js/Error #"export bond order queries" (chemistry/write-smiles edited)))
    (doseq [write [molfile/write-v2000 molfile/write-v3000]] (assert-mol write))))

(deftest bond-topology-retains-native-query-values-and-is-independent-of-order
  (let [base (cdxml/read (str "<CDXML><page id='1'><fragment id='2'>"
                             "<n id='3' p='40 40'/><n id='4' p='54.4 40'/>"
                             "<b id='5' B='3' E='4' Order='2' Topology='Ring'/>"
                             "</fragment></page></CDXML>"))
        edited (m/edit-bond base 5 {:topology :chain})
        either (m/edit-bond edited 5 {:topology :ring-or-chain})
        cleared (m/edit-bond either 5 {:topology nil})
        prop #(get-in % [:bonds 5 :topology])
        native (-> either chemdraw/write cdx/write cdx/read)
        bond (first (filter #(= 0x8005 (:tag %)) (tree-seq :children :children native)))]
    (is (= :ring (prop base)))
    (is (= [3] (get-in bond [:properties 0x606])))
    (is (= :ring-or-chain (prop (chemdraw/read native))))
    (is (= :chain (prop (cdxml/read (cdxml/write edited)))))
    (is (not (str/includes? (cdxml/write cleared) "Topology=")))
    (is (= 2 (m/bond-order edited 3) (m/bond-order either 4)))
    (is (nil? (prop cleared)))
    (is (thrown-with-msg? js/Error #"export bond topology queries" (chemistry/write-smiles edited)))
    (is (thrown-with-msg? js/Error #"Resolve the bond topology queries" (chemistry/checked-graph edited :geometry)))
    (is (some #(str/includes? % "Ring or chain as unrestricted") (chemistry/mol-warnings either :mol)))))

(deftest mol-topology-survives-both-connection-table-versions-and-edits
  (let [[document a] (m/add-atom m/blank [0 0] {:elem :C})
        [document b] (m/add-atom document [15 0] {:elem :C})
        document (m/connect document a b {:topology :ring})
        topology #(-> % :bonds vals first :topology)]
    (doseq [write [molfile/write-v2000 molfile/write-v3000]]
      (let [source (write document)
            parsed (molfile/read source)
            chain (m/edit-bond parsed 3 {:topology :chain})
            either (m/edit-bond parsed 3 {:topology :ring-or-chain})]
        (if (= :v2000 (:mol-version parsed))
          (is (= "  1" (subs (nth (str/split-lines source) 6) 15 18)))
          (is (str/includes? source " TOPO=1")))
        (is (= :ring (topology parsed)))
        (is (= source (molfile/write parsed)))
        (is (= :chain (topology (molfile/read (molfile/write chain)))))
        (is (nil? (topology (molfile/read (write either)))))
        (is (empty? (:warnings parsed)))))))

(deftest carbonyl-edits-update-hydrogens-and-clear-only-the-new-planar-centre
  (let [source (str "<CDXML><page id='1'><fragment id='15'>"
                    "<n id='2' p='60 40' AS='R' ShowAtomStereo='yes' NumHydrogens='1' EnhancedStereoType='Absolute'/>"
                    "<n id='3' p='60 25' Element='8' NumHydrogens='1'/>"
                    "<n id='4' p='46 48' AS='R' ShowAtomStereo='yes'/>"
                    "<n id='5' p='74 48'/><n id='6' p='33 41' Element='9'/><n id='7' p='46 63' Element='17'/>"
                    "<b id='8' B='2' E='3'/><b id='9' B='4' E='2' Display='WedgeBegin'/>"
                    "<b id='10' B='2' E='5' Display='WedgedHashBegin'/><b id='11' B='4' E='6'/><b id='12' B='4' E='7'/>"
                    "</fragment></page></CDXML>")
        document (cdxml/read source)
        start (assoc (editor/create document) :selection #{[:bonds 8]})
        opened (editor/begin-bond-edit start 8)
        preview (editor/preview-bond opened :order 2)
        applied (editor/apply-bond-edit preview)
        result (editor/document applied)
        shortcut (editor/document (editor/bond-shortcut start {:order 2 :display :solid}))
        reduced (construction/change-bond result 8 {:order 1})
        implicit (cdxml/read (str/replace-first source "AS='R'" "AS='R' HDot='yes'"))
        implicit-edited (construction/change-bond implicit 8 {:order 2})
        xml (cdxml/write result)
        reopened (cdxml/read xml)]
    (is (= [:absolute] (get-in document [:nodes 2 :stereo-group])))
    (is (some #(= :implicit-stereo (:feature %)) (:warnings implicit)))
    (is (empty? (:warnings implicit-edited)))
    (is (= result shortcut (editor/document preview)))
    (is (= document (editor/document (editor/cancel preview)) (editor/document (editor/undo applied))))
    (is (= [0 0] (mapv #(:hydrogen-count (get-in result [:nodes %])) [2 3])))
    (is (= [1 1] (mapv #(:hydrogen-count (get-in reduced [:nodes %])) [2 3])))
    (is (nil? (get-in result [:nodes 2 :stereo-group])))
    (is (= :solid (get-in result [:bonds 10 :display]) (get-in reopened [:bonds 10 :display])))
    (is (= 4 (m/wedged-atom (get-in result [:bonds 9])) (m/wedged-atom (get-in reopened [:bonds 9]))))
    (is (nil? (get-in reopened [:nodes 2 :cip-label :value])))
    (is (not (str/includes? (cdxml/write implicit-edited) "HDot=")))
    (is (= "R" (get-in reopened [:nodes 4 :cip-label :value])))
    (is (= 2 (get-in reopened [:bonds 8 :order])))))

(deftest switching-an-imported-bond-to-automatic-positions
  (let [source (str "<CDXML><page id='1'><fragment id='6'>"
                    "<n id='2' p='20 30'/><n id='3' p='34.398 30'/>"
                    "<b id='4' B='2' E='3' Order='2' Display2='Dash' DoublePosition='Right' Extra='keep'/>"
                    "</fragment></page></CDXML>")
        document (cdxml/read source)
        start (assoc (editor/create document) :selection #{[:bonds 4]})
        opened (editor/begin-bond-edit start (editor/selected-bond start))
        preview (-> opened
                    (editor/preview-bond :double-side nil)
                    (editor/preview-bond :display2 nil))
        state (editor/apply-bond-edit preview)
        edited (editor/document state)
        xml (cdxml/write edited)]
    (is (empty? (get-in preview [:history :past])))
    (is (= document (editor/document (editor/cancel preview))))
    (is (= edited (editor/document preview)))
    (is (= (:nodes document) (:nodes edited)))
    (is (= 0 (drawing/double-side edited (get-in edited [:bonds 4]))))
    (is (= 1 (count (get-in state [:history :past]))))
    (is (= document (editor/document (editor/undo state))))
    (is (= edited (editor/document (editor/redo (editor/undo state)))))
    (is (str/includes? xml "Extra=\"keep\""))
    (doseq [result [edited (cdxml/read xml) (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]
            :let [bond (get-in result [:bonds 4])]]
      (is (= [2 3] (m/ends bond)))
      (is (= 2 (:order bond)))
      (is (not-any? bond [:double-side :display2])))))

(deftest editing-bond-dimensions-previews-and-round-trips-as-one-operation
  (let [document (cdxml/read
                  (str "<CDXML LineWidth='0.75' BoldWidth='2' MarginWidth='1.25' BondSpacingAbs='3.5'>"
                       "<page id='10'><fragment id='11'><n id='1' p='42 48'/><n id='2' p='58 48' Element='8'/>"
                       "<b id='4' B='1' E='2' Order='2' LineWidth='1' MarginWidth='0.5' HashSpacing='3'"
                       " BondSpacing='6553.5' BondSpacingAbs='2.25' Extra='preserve'/></fragment></page></CDXML>"))
        opened (editor/begin-bond-edit (editor/create document) 4)
        invalid (editor/preview-bond-dimension opened :spacing "0.001%")
        preview (-> invalid
                    (editor/preview-bond-dimension :spacing "25 %")
                    (editor/preview-bond-dimension :line-width "1.5")
                    (editor/preview-bond-dimension :bold-width "3.25 pt")
                    (editor/preview-bond-dimension :margin "0"))
        style #(get-in % [:bonds 4 :style])
        separation #(drawing/bond-separation % (get-in % [:bonds 4]))
        line #(second (first (nth (drawing/bond % 4) 2)))
        applied (editor/apply-bond-edit preview)
        edited (editor/document applied)
        xml (cdxml/write edited)]
    (is (= "2.25 pt" (get-in opened [:bond-edit :fields :dimensions :spacing])))
    (is (= :spacing (get-in invalid [:bond-edit :error-field])))
    (is (= invalid (editor/apply-bond-edit invalid)))
    (is (= document (editor/document invalid)))
    (is (= document (editor/document (editor/cancel preview))))
    (is (= [2.25 4] (mapv separation [document (editor/document preview)])))
    (is (= 1.5 (:stroke-width (line edited))))
    (is (> (:x2 (line edited)) (:x2 (line document))))
    (is (= (:nodes document) (:nodes edited)))
    (is (= 1 (count (get-in applied [:history :past]))))
    (is (= document (editor/document (editor/undo applied))))
    (is (= edited (editor/document (editor/redo (editor/undo applied)))))
    (is (str/includes? xml "Extra=\"preserve\""))
    (doseq [reopened [edited (cdxml/read xml) (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (= {:line-width 1.5 :bold-width 3.25 :margin 0 :hash-spacing 3 :bond-spacing 0.25} (style reopened)))
      (is (= 4 (separation reopened))))
    (let [points (-> (editor/begin-bond-edit applied 4)
                     (editor/preview-bond-dimension :spacing "2.75 pt")
                     editor/apply-bond-edit editor/document)
          cleared (-> (editor/begin-bond-edit applied 4)
                      (editor/preview-bond-dimension :spacing "")
                      (editor/preview-bond-dimension :line-width "")
                      (editor/preview-bond-dimension :bold-width "")
                      (editor/preview-bond-dimension :margin "")
                      editor/apply-bond-edit editor/document)]
      (is (= 2.75 (separation (cdxml/read (cdxml/write points)))))
      (is (nil? (:bond-spacing (style points))))
      (is (= {:hash-spacing 3} (style (cdxml/read (cdxml/write cleared)))))
      (is (= 3.5 (separation cleared)))
      (is (= 0.75 (:stroke-width (line cleared)))))))

(deftest editing-a-bond-length-moves-one-side-and-keeps-its-stroke-spacing
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [24 40]} 2 {:pos [40 40]} 3 {:pos [16 32]}
                                4 {:pos [48 48]} 5 {:pos [56 40]} 6 {:pos [48 63] :elem :F}})
                 (m/connect 1 2 {:order 2})
                 (m/connect 1 3) (m/connect 2 4) (m/connect 4 5)
                 (m/connect 4 6 {:display :wedge}))
        opened (editor/begin-bond-edit (editor/create base) 7)
        invalid (editor/preview-bond opened :length "0")
        smaller (editor/preview-bond opened :length "24")
        larger (editor/preview-bond smaller :fixed 1)
        held (editor/document larger)
        preview (-> larger (editor/preview-bond-dimension :line-width "1.25"))
        applied (editor/apply-bond-edit preview)
        edited (editor/document applied)
        pos (fn [doc ids] (mapv #(get-in doc [:nodes % :pos]) ids))
        gap #(drawing/bond-separation % (get-in % [:bonds 7]))]
    (is (= "16" (get-in opened [:bond-edit :fields :length])))
    (is (= 2 (get-in opened [:bond-edit :fields :fixed])))
    (is (= :length (get-in invalid [:bond-edit :error-field])))
    (is (= base (editor/document invalid)))
    (is (= [[16 40] [8 32]] (pos (editor/document smaller) [1 3])))
    (is (= (pos base [2 4 5 6]) (pos (editor/document smaller) [2 4 5 6])))
    (is (= [[24 40] [48 40] [16 32] [56 48] [64 40] [56 63]] (pos held (range 1 7))))
    (is (= (mapv #(get-in base [:bonds %]) (range 8 12))
           (mapv #(get-in edited [:bonds %]) (range 8 12))))
    (is (= (gap base) (gap held) (gap edited)))
    (is (= (pos held (range 1 7)) (pos edited (range 1 7))))
    (is (= 2 (get-in edited [:bonds 7 :order])))
    (is (= 4 (m/wedged-atom (get-in edited [:bonds 11]))))
    (is (= 1.25 (get-in edited [:bonds 7 :style :line-width])))
    (is (= 6 (gap (editor/document (editor/preview-bond-dimension preview :spacing "25%")))))
    (is (= base (editor/document (editor/cancel preview)) (editor/document (editor/undo applied))))
    (is (= 1 (count (get-in applied [:history :past]))))))

(deftest a-ring-bond-scales-its-molecule-around-the-bond-midpoint
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [20 30]} 2 {:pos [36 30]} 3 {:pos [28 46]}
                                4 {:pos [28 62]} 5 {:pos [80 80] :elem :O}}
                        :objects {10 {:kind :text :pos [36 72] :text "Caption"}})
                 (m/connect 1 2 {:order 2}) (m/connect 2 3) (m/connect 3 1) (m/connect 3 4))
        opened (editor/begin-bond-edit (editor/create base) 11)
        preview (editor/preview-bond opened :length "24")
        scaled (editor/document preview)
        coordinates #(mapv (comp :pos val) (sort-by key (:nodes %)))]
    (is (nil? (get-in opened [:bond-edit :fields :fixed])))
    (is (= [[16 30] [40 30] [28 54] [28 78] [80 80]] (coordinates scaled)))
    (is (= (:objects base) (:objects scaled)))
    (is (= (drawing/bond-separation base (get-in base [:bonds 11]))
           (drawing/bond-separation scaled (get-in scaled [:bonds 11]))))
    (doseq [bond (vals (:bonds base)) :let [ends (m/ends bond)
                                           length (fn [doc] (apply v/distance (map #(get-in doc [:nodes % :pos]) ends)))]]
      (is (< (abs (- (* 1.5 (length base)) (length scaled))) 1e-8)))
    (is (= base (editor/document (editor/undo (editor/apply-bond-edit preview)))))))

(deftest native-saves-preserve-exact-bond-length-and-paint-spacing
  (async done
    (let [read-xml #(cdxml/read (fs/readFileSync % "utf8"))
          before (read-xml "test/fixtures/transfer/before-exact-bond-length.cdxml")
          browser (read-xml "test/fixtures/transfer/exact-bond-length.cdxml")
          xml (read-xml "test/fixtures/native/exact-bond-length.cdxml")
          binary (-> (fs/readFileSync "test/fixtures/native/exact-bond-length.cdx") cdx/read chemdraw/read)
          positions #(update-vals (:nodes %) :pos)
          pos #(get-in %1 [:nodes %2 :pos])
          gap #(drawing/bond-separation % (get-in % [:bonds 3]))
          strokes (take 2 (native-bond-strokes "test/fixtures/native/exact-bond-length.svg"))
          paint-y (mapv (comp second first :ends) strokes)
          selection #{[:bonds 3]}
          plan {:version 1 :base (agent/revision before selection)
                :commands [{:op "resize-bond" :bond 3 :fixed 1 :length 27}]}]
      (is (= 2 (count strokes)))
      (is (< (abs (- (gap before) (abs (apply - paint-y)))) 0.001))
      ;; ChemDraw's CDXML rounds each coordinate to 0.01 pt.
      (doseq [[saved tolerance] [[browser 0.002] [binary 0.002] [xml 0.015]]
              :let [shift (v/displacement (pos browser 1) (pos saved 1))]]
        (is (< (abs (- 27 (v/distance (pos saved 1) (pos saved 2)))) 0.001))
        (is (< (abs (- (gap before) (gap saved))) 0.001))
        (is (= 6 (m/wedged-atom (get-in saved [:bonds 11]))))
        (is (every? (fn [[id point]] (< (v/distance (v/translate point shift) (pos saved id)) tolerance))
                    (positions browser))))
      (-> (agent/apply-plan before selection plan)
          (.then (fn [{edited :document selected :selection}]
                   (is (= selection selected))
                   (is (= (positions edited) (positions browser)))
                   (is (= (gap before) (gap edited)))
                   (js/Promise.all (into-array (map reaction-smiles/write [before edited browser binary xml])))))
          (.then (fn [results]
                   (is (= (repeat 5 "C/C=C/[C@H](C)F>>C1CCCC1") (seq results)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest clearing-an-imported-wedge-removes-its-mol-stereo-code
  (async done
    (-> (chemistry/read-smiles "C[C@H](O)C(=O)O")
        (.then (fn [document]
                 (let [[id wedge] (first (filter (comp m/wedged-atom val) (:bonds document)))
                       opened (editor/begin-bond-edit (editor/create document) id)
                       plain (editor/preview-bond opened :display :solid)
                       flipped (editor/preview-bond opened :display :wedge-end)
                       edited (editor/document (editor/apply-bond-edit plain))
                       written (molfile/read (chemistry/write-mol edited))
                       restyled (m/edit-bond document id {:style {:line-width 1}})]
                   (is (pos? (:mol-stereo wedge)))
                   (is (= (:mol-stereo wedge) (get-in restyled [:bonds id :mol-stereo])))
                   (is (= (second (m/ends wedge)) (m/wedged-atom (get-in (editor/document flipped) [:bonds id]))))
                   (is (nil? (get-in edited [:bonds id :mol-stereo])))
                   (is (not-any? m/wedged-atom (vals (:bonds written))))
                   (js/Promise.all #js [(chemistry/write-smiles document)
                                        (chemistry/write-smiles written)]))))
        (.then (fn [smiles] (is (= ["C[C@H](O)C(=O)O" "CC(O)C(=O)O"] (vec (array-seq smiles)))) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))
