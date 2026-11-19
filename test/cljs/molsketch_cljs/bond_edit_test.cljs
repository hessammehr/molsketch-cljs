(ns molsketch-cljs.bond-edit-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]))

(deftest carbonyl-edits-update-hydrogens-and-clear-only-the-new-planar-centre
  (let [source (str "<CDXML><page id='1'><fragment id='15'>"
                    "<n id='2' p='60 40' AS='R' ShowAtomStereo='yes' NumHydrogens='1' EnhancedStereoType='Absolute'/>"
                    "<n id='3' p='60 25' Element='8' NumHydrogens='1'/>"
                    "<n id='4' p='46 48' AS='S' ShowAtomStereo='yes'/>"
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
        implicit (cdxml/read (str/replace source "AS='R'" "AS='R' HDot='yes'"))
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
    (is (not (str/includes? xml "AS=\"R\"")))
    (is (not (str/includes? (cdxml/write implicit-edited) "HDot=")))
    (is (str/includes? xml "AS=\"S\""))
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
