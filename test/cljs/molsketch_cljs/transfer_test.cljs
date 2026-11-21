(ns molsketch-cljs.transfer-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.printing :as printing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.cdxml-test :refer [source]]
            ["fs" :as fs]))

(deftest inserted-smiles-retains-live-drawing-defaults
  (async done
    (let [style (assoc m/default-style :bond-length 24 :line-width 1.25 :bond-spacing-abs 3)
          base (assoc m/blank :style style)]
      (-> (js/Promise.all #js [(transfer/read-text "C=C" nil style)
                               (transfer/read-text "C=C\nCC" "two.smi")])
          (.then (fn [results]
                   (let [fragment (aget results 0)
                         opened (aget results 1)
                         state (editor/insert-document (editor/create base) fragment [90 80])
                         before (editor/document state)
                         id (first (keys (:bonds before)))
                         edited (-> state editor/begin-style-edit
                                    (editor/preview-style-dimension :line-width "0.75")
                                    (editor/preview-style-dimension :spacing "10%")
                                    editor/apply-style-edit)
                         after (editor/document edited)
                         spacing #(drawing/bond-separation % (get-in % [:bonds id]))]
                     (is (= style (:style before)))
                     (is (< (abs (- 24 (m/median-bond-length before))) 1e-8))
                     (is (= 3 (spacing before)))
                     (is (nil? (get-in after [:bonds id :style])))
                     (is (= 0.75 (:line-width (drawing/style after (get-in after [:bonds id])))))
                     (is (< (abs (- 2.4 (spacing after))) 1e-8))
                     (is (= before (editor/document (editor/undo edited))))
                     (is (= 2 (count (m/components opened))))
                     (is (every? (comp nil? :style) (vals (:bonds opened))))
                     (is (nil? (m/import-style-mode opened)))
                     (chemistry/write-smiles after))))
          (.then (fn [smiles] (is (= "C=C" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest mixed-file-placement-keeps-native-style-and-generated-inheritance
  (async done
    (let [style (assoc m/default-style :bond-length 24 :line-width 1.25)
          base (assoc m/blank :style style)
          file (fn [name text] #js {:name name :text (fn [] (js/Promise.resolve text))})
          input (str/replace source "BondLength='30'" "BondLength='30' LineWidth='1.75'")]
      (-> (js/Promise.all #js [(transfer/read-file (file "drawing.cdxml" input) style)
                               (transfer/read-file (file "structures.smi" "CC\nC=C") style)])
          (.then (fn [fragments]
                   (doseq [sources [(vec fragments) (vec (reverse (vec fragments)))]]
                     (let [combined (chemistry/combine-records sources)
                           [inserted] (m/append-document base combined [100 100])
                           edited (assoc-in inserted [:style :line-width] 0.75)
                           saved (native/read (native/write edited))]
                       (is (= style (:style inserted)))
                       (doseq [result [edited saved (cdxml/read (cdxml/write edited))
                                       (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]]
                         (let [widths (fn [document]
                                        (sort (map #(:line-width (drawing/style document %)) (vals (:bonds document)))))]
                           (is (= [0.75 0.75 1.75] (widths result)))
                           (is (= [0.5 0.5 1.75] (widths (assoc-in result [:style :line-width] 0.5))))))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest cdxml-file-and-text-share-the-import-path
  (async done
    (-> (transfer/read-text source)
        (.then (fn [document]
                 (is (= source (cdxml/write document)) "Text detection keeps trailing whitespace")
                 (transfer/read-file #js {:name "drawing.CDXML" :text (fn [] (js/Promise.resolve source))})))
        (.then (fn [document]
                 (is (= 2 (count (:nodes document))))
                 (is (= source (cdxml/write document)))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest chemdraw-clipboard-paste-keeps-styled-route-and-mapped-chemistry
  (async done
    (let [read-clipboard #(transfer/read-text (fs/readFileSync % "utf8"))
          sources [(read-clipboard "test/fixtures/transfer/clipboard-route.cdxml")
                   (read-clipboard "test/fixtures/native/clipboard-route.cdxml")]
          assignments (fn [document]
                        (mapv #(select-keys % [:reactants :products :above :below :atom-map])
                              (mapcat val (:schemes document))))
          styled-captions (fn [document]
                            (into {} (for [[id object] (:objects document) :when (= :text (:kind object))]
                                       [id (mapv #(select-keys % [:text :size :face :font :color]) (:runs object))])))]
      (-> (js/Promise.all (into-array sources))
          (.then
           (fn [[authored pasted]]
             (is (= 33 (count (:nodes authored)) (count (:nodes pasted))))
             (is (= 33 (count (:bonds authored)) (count (:bonds pasted))))
             (is (= 5 (count (assignments authored))))
             (is (= (assignments authored) (assignments pasted)))
             (is (= [[29 40]] (vec (mapcat :atom-map (assignments pasted)))))
             (is (= (styled-captions authored) (styled-captions pasted)))
             (doseq [[id node] (:nodes authored)]
               (is (< (v/distance (:pos node) (get-in pasted [:nodes id :pos])) 0.006)))
             (let [accent (drawing/style pasted (get-in pasted [:bonds 7]))
                   plain (drawing/style pasted (get-in pasted [:bonds 8]))]
               (is (= "#0a805e" (:color accent)))
               (is (< (abs (- 1.7 (:line-width accent))) 0.0001))
               (is (< (abs (- 1.45 (:line-width plain))) 0.0001)))
             (js/Promise.all #js [(reaction-smiles/write authored) (reaction-smiles/write pasted)])))
          (.then (fn [[authored pasted]]
                   (is (= authored pasted))
                   (is (= 5 (count (str/split-lines pasted))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest svg-clipboard-url-retains-editable-data-and-unicode
  (async done
    (let [document (assoc-in (cdxml/read source) [:objects 99]
                             {:kind :text :pos [40 20] :text "ΔG° & λ — 𝛼"})
          text (svg/write document)
          clipboard-text (svg/data-url text)]
      (is (svg/data-url? clipboard-text))
      (-> (transfer/read-text (str " " clipboard-text "\n"))
          (.then (fn [restored]
                   (is (= document restored))
                   (is (= text (svg/write restored)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest print-page-uses-selection-artwork-at-its-vector-size
  (let [document (assoc m/blank :objects {1 {:kind :text :pos [18 23] :text "H⁺ & ΔG°"}
                                         2 {:kind :text :pos [65 90] :text "Omit this caption"}})
        selected (m/selected-document document #{[:objects 1]})
        {:keys [width height] :as frame} (drawing/export-frame selected)
        page (printing/page selected)]
    (is (str/includes? page (xml/hiccup (svg/artwork selected frame))))
    (is (str/includes? page (str "@page{size:" (max 36 (js/Math.ceil width)) "pt "
                                 (max 36 (js/Math.ceil height)) "pt;margin:0}")))
    (is (str/includes? page "H⁺ &amp; ΔG°"))
    (is (not (str/includes? page "Omit this caption")))
    (is (not (str/includes? page "<metadata")))))
