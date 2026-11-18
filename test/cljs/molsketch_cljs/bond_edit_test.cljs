(ns molsketch-cljs.bond-edit-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]))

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
