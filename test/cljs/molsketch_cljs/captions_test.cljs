(ns molsketch-cljs.captions-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formula-text :as formula-text]
            [molsketch-cljs.model :as m]))

(deftest temperature-ranges-cover-the-value-and-unit-without-consuming-punctuation
  (let [value "Cool to −78.5 °C, then 20–25 °C or 77 °F; 298.15 K. H2O at 4\n°C."]
    (is (= ["−78.5 °C" "20–25 °C" "77 °F" "298.15 K"]
           (mapv (fn [[start end]] (subs value start end)) (captions/temperature-ranges value))))))

(deftest changing-a-caption-preserves-untouched-ranges
  (let [initial [{:text "H" :face 1} {:text "2" :face 32} {:text "O\r" :font "Arial"} {:text "\nHeat 🧪"}]
        editable (captions/editing-runs {:runs initial})
        changed (captions/change-text editable "H2O\nHeat 🧫")
        script (captions/toggle-face changed 1 2 64)]
    (is (= "H2O\nHeat 🧪" (captions/text editable)))
    (is (= [{:text "H" :face 1} {:text "2" :face 32} {:text "O\n" :font "Arial"} {:text "Heat 🧫"}] changed))
    (is (= {:text "2" :face 64} (second script)))
    (is (= {:text "2"} (second (captions/toggle-face script 1 2 64))))))

(deftest caption-appearance-keeps-scripts-and-unedited-run-styles
  (let [caption {:kind :text :text "H2O" :pos [15 80] :wrap-width 70 :wrap-breaks [2]
                 :style {:font "Times New Roman" :font-size 10 :line-spacing 14}
                 :runs [{:text "H" :face 2 :size 8}
                        {:text "2" :face 34 :auto-script? true :size 8 :font "Arial" :color "#21773f"}
                        {:text "O" :face 2 :size 8}]}
        document (assoc m/blank :objects {1 caption 2 {:kind :text :text "EtOH" :pos [140 80]}})
        state (-> (editor/create document) (assoc :selection #{[:objects 1] [:objects 2]}) editor/begin-caption-format)
        edited (-> state (editor/preview-caption-format :bold true)
                         (editor/preview-caption-format :font "Helvetica")
                         (editor/preview-caption-format :size "12"))
        [h script o] (get-in (editor/document edited) [:objects 1 :runs])
        applied (editor/apply-caption-format edited)]
    (is (= "H2O" (captions/text [h script o])))
    (is (= [3 35 3] (mapv :face [h script o])))
    (is (= {:text "2" :face 35 :auto-script? true :size 12 :color "#21773f"} script))
    (is (= [15 80] (get-in (editor/document applied) [:objects 1 :pos])))
    (is (= 70 (get-in (editor/document applied) [:objects 1 :wrap-width])))
    (is (nil? (get-in (editor/document applied) [:objects 1 :wrap-breaks])))
    (is (= 21 (get-in (editor/document applied) [:objects 1 :style :line-spacing])))
    (is (= document (editor/document (editor/undo applied))))
    (let [invalid (editor/preview-caption-format edited :size "-4")]
      (is (get-in invalid [:caption-format :error]))
      (is (= invalid (editor/apply-caption-format invalid)))
      (is (= document (editor/document invalid))))))

(deftest native-selection-identifies-which-repeated-character-changed
  (let [runs [{:text "A" :face 1} {:text "A"} {:text "A" :face 2}]]
    (is (= [{:text "A"} {:text "A" :face 2}]
           (captions/change-text runs "AA" nil {:before [0 0] :after [0 0]})))
    (is (= [{:text "A" :face 1} {:text "A" :face 2}]
           (captions/change-text runs "AA" nil {:before [2 2] :after [1 1]})))
    (is (= [{:text "A" :face 1} {:text "A" :face 64} {:text "A"} {:text "A" :face 2}]
           (captions/change-text runs "AAAA" {:face 64} {:before [1 1] :after [2 2]})))
    (is (= [{:text "A" :face 1} {:text "B"}]
           (captions/change-text runs "AB" nil {:before [3 1] :after [2 2]})))))

(deftest formula-formatting-distinguishes-counts-charges-and-ordinary-text
  (let [text "2 eq. BF4- in H2O; Fe3+ and [Fe(CN)6]3−, pre-mix for 2 hours."
        formatted (str/replace text "BF4-" "BF4−")
        runs (formula-text/format-runs [{:text text}])]
    (is (= formatted (captions/text runs)))
    (is (= [["4" 32] ["−" 64] ["2" 32] ["3+" 64] ["6" 32] ["3−" 64]]
           (mapv (juxt :text :face) (filter :auto-script? runs))))
    (is (= [{:text formatted}] (formula-text/clear-automatic runs)))
    (is (= [{:text "BF4" :face 2} {:text "−" :face 66 :auto-script? true}]
           (-> [{:text "BF" :face 2} {:text "4" :face 2 :manual-script? true} {:text "-" :face 2}]
               formula-text/format-runs
               (->> (map #(dissoc % :manual-script?)) captions/compact))))))

(deftest typing-style-does-not-extend-automatic-formula-scripts
  (let [draft (-> (editor/create m/blank) (editor/begin-caption [30 40] nil)
                  (editor/change-caption-text "H2")
                  (editor/format-caption [2 2] 2)
                  (editor/change-caption-text "H2O"))
        manual (-> (editor/create m/blank) (editor/begin-caption [30 40] nil)
                   (editor/change-caption-text "x")
                   (editor/format-caption [1 1] 64)
                   (editor/format-caption [1 1] 1)
                   (editor/change-caption-text "x2"))]
    (is (= [["H" 0] ["2" 32] ["O" 2]]
           (mapv (juxt :text #(:face % 0)) (get-in draft [:text-edit :runs]))))
    (is (= [["x" 0] ["2" 65]]
           (mapv (juxt :text #(:face % 0)) (get-in manual [:text-edit :runs]))))))

(deftest caption-type-controls-preserve-scripts-and-the-selection-in-history
  (let [draft (-> (editor/create m/blank)
                  (editor/begin-caption [30 40] nil)
                  (editor/change-caption-text "H2O Heat"))
        styled (-> draft
                   (editor/style-caption [3 0] {:font "Arial" :color "#407D88"})
                   (editor/format-caption [3 0] 4))
        after (get-in styled [:text-edit :runs])
        undone (editor/caption-history styled false)
        reset (editor/style-caption styled [3 0] {:font nil :color nil})
        newly-typed (-> reset
                        (editor/style-caption [8 8] {:font "Times New Roman"})
                        (editor/change-caption-text "H2O Heat!" {:before [8 8] :after [9 9]}))]
    (is (= [4 36 4 0] (mapv #(:face % 0) after)))
    (is (every? #(= {:font "Arial" :color "#407D88"} (select-keys % [:font :color])) (take 3 after)))
    (is (= [3 0] (get-in undone [:text-edit :restore-range :range])))
    (is (= after (get-in (editor/caption-history undone true) [:text-edit :runs])))
    (is (not-any? #(or (:font %) (:color %)) (get-in reset [:text-edit :runs])))
    (is (= {:font "Times New Roman" :text "!"} (peek (get-in newly-typed [:text-edit :runs]))))))

(deftest chemical-text-becomes-an-editable-condensed-ion
  (let [state (-> (editor/create m/blank) (editor/begin-caption [30 40] nil)
                  (editor/change-caption-text "BF4-"))
        committed (editor/interpret-caption state)
        document (editor/document committed)
        expanded (abbreviations/expand-all document)
        binary (-> document chemdraw/write-binary cdx/read chemdraw/read)
        xml (-> document cdxml/write cdxml/read)]
    (is (empty? (:objects document)))
    (is (= 1 (count (:nodes document))))
    (is (= 4 (count (:bonds expanded))))
    (is (= {:B 1 :F 4} (frequencies (map :elem (vals (:nodes expanded))))))
    (is (= [-1] (keep :charge (vals (:nodes expanded)))))
    (is (= [["BF" 0] ["4" 32] ["−" 64]]
           (mapv (juxt :text #(:face % 0)) (drawing/atom-runs document (ffirst (:nodes document))))))
    (is (= m/blank (editor/document (editor/undo committed))))
    (doseq [restored [binary xml]
            :let [expanded (abbreviations/expand-all restored)]]
      (is (= 4 (count (:bonds expanded))))
      (is (= [-1] (keep :charge (vals (:nodes expanded))))))))

(deftest caption-charge-glyphs-keep-the-mathematical-minus-in-native-exports
  (let [fresh (-> (editor/create m/blank) (editor/begin-caption [30 40] nil)
                  (editor/change-caption-text "BF4- at low-temperature") editor/apply-caption editor/document)
        previous (-> fresh
                     (update-in [:objects 1 :text] str/replace "−" "-")
                     (update-in [:objects 1 :runs] #(mapv (fn [run] (update run :text str/replace "−" "-")) %)))
        binary (-> fresh chemdraw/write-binary cdx/read chemdraw/read)
        xml (-> fresh cdxml/write-for-transfer cdxml/read)]
    (is (= (drawing/structure fresh) (drawing/structure previous)))
    (is (= "BF4− at low-temperature" (get-in fresh [:objects 1 :text])))
    (is (= "BF4− at low-temperature" (:text (first (vals (:objects xml))))))
    (is (= "BF4− at low-temperature" (:text (first (vals (:objects binary))))))))

(deftest caption-size-is-editable-without-resizing-an-existing-drawing
  (let [base (assoc-in m/blank [:objects 1]
                       {:kind :text :pos [20 50] :text "H2O"
                        :runs [{:text "H" :size 10} {:text "2" :size 8 :face 32} {:text "O" :size 10}]})
        initial (editor/create base)
        created (-> initial (editor/begin-caption [40 70] nil)
                    (editor/change-caption-text "Conditions") editor/apply-caption editor/document)
        draft (editor/begin-caption initial nil 1)
        revised (-> draft (editor/change-caption-size "15") editor/apply-caption editor/document)
        invalid (editor/change-caption-size draft "0")]
    (is (= (get-in base [:style :font-size]) (:font-size (drawing/style created (get-in created [:objects 2])))))
    (is (= (get-in base [:objects 1]) (get-in created [:objects 1])))
    (is (= [15 12 15] (mapv :size (get-in revised [:objects 1 :runs]))))
    (is (= [nil 32 nil] (mapv :face (get-in revised [:objects 1 :runs]))))
    (is (= invalid (editor/apply-caption invalid)))
    (is (= base (editor/document (editor/cancel invalid))))))

(deftest clearing-caption-size-restores-the-drawing-size-and-keeps-formatting
  (let [caption {:kind :text :pos [25 30] :text "H2O" :style {:font-size 13 :color "#225566"}
                 :runs [{:text "H" :size 13 :face 1} {:text "2" :size 13 :face 32} {:text "O" :size 13}]}
        doc (-> m/blank (assoc-in [:style :font-size] 11) (assoc-in [:objects 1] caption))
        edit (editor/begin-caption (editor/create doc) (:pos caption) 1)
        inherited (editor/change-caption-size edit "")
        placed (editor/apply-caption inherited)
        result (get-in (editor/document placed) [:objects 1])]
    (is (= caption (get-in edit [:text-edit :positioned])))
    (is (= 11 (:font-size (drawing/style doc result))))
    (is (= {:color "#225566"} (:style result)))
    (is (= [{:text "H" :face 1} {:text "2" :face 32} {:text "O"}] (:runs result)))
    (is (= doc (editor/document (editor/cancel inherited))))
    (is (= doc (editor/document (editor/undo placed))))))

(deftest linked-conditions-edit-in-place-and-undo-once
  (let [document (assoc m/blank
                        :nodes {5 {:pos [10 75] :elem :N} 6 {:pos [118 75] :elem :O}}
                        :objects {1 {:kind :arrow :from [25 75] :to [100 75]}
                                  2 {:kind :text :pos [62.5 46] :runs [{:text "H"} {:text "2" :face 32} {:text "O"}]
                                     :text "H2O" :text-anchor "middle"}}
                        :schemes {3 [{:id 4 :arrows [1] :reactants [[5]] :products [[6]] :above [{:object 2}]}]})
        state (assoc (editor/create document) :selection #{[:objects 2]})
        start (editor/begin-caption state nil (editor/selected-caption state))
        preview (-> start (editor/change-caption-text "H2O\nHeat") (editor/format-caption [4 8] 2))
        applied (editor/apply-caption preview)
        result (editor/document applied)
        {:keys [text-anchor runs pos]} (get-in result [:objects 2])]
    (is (= document (editor/document (editor/cancel preview))))
    (is (empty? (get-in preview [:history :past])))
    (is (= document (editor/document preview)))
    (is (= result (get-in preview [:text-edit :preview])))
    (is (= document (editor/document (editor/apply-caption start))))
    (is (= "middle" text-anchor))
    (is (= [62.5 46] pos))
    (is (= [{:text "H"} {:text "2" :face 32} {:text "O\n"} {:text "Heat" :face 2}] runs))
    (is (= (:schemes document) (:schemes result)))
    (is (= 1 (count (get-in applied [:history :past]))))
    (is (= document (editor/document (editor/undo applied))))
    (is (= result (editor/document (editor/redo (editor/undo applied)))))
    (doseq [restored [(svg/read (svg/write result))
                      (cdxml/read (cdxml/write result))
                      (-> result chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (let [object (get-in restored [:objects 2])]
        (is (= "H2O\nHeat" (:text object)))
        (is (= "middle" (:text-anchor object)))
        (is (= (mapv #(:face % 0) runs) (mapv #(:face % 0) (:runs object))))
        (is (= [{:object 2}] (-> restored :schemes vals first first :above)))))))

(deftest editing-native-text-discards-stale-line-positions
  (let [source (str "<CDXML><page id=\"1\"><t id=\"2\" p=\"25 75\" Justification=\"Center\""
                    " LineStarts=\"0 4\" WordWrapWidth=\"60\"><s face=\"2\">one\ntwo</s></t></page></CDXML>")
        document (cdxml/read source)
        edited (-> (editor/create document)
                   (editor/begin-caption nil 2)
                   (editor/change-caption-text "longer\ntwo")
                   editor/apply-caption
                   editor/document)
        exported (cdxml/write edited)
        object (get-in (cdxml/read exported) [:objects 2])]
    (is (= source (cdxml/write document)))
    (is (str/includes? exported "WordWrapWidth=\"60\""))
    (is (not (str/includes? exported "LineStarts")))
    (is (= "longer\ntwo" (:text object)))
    (is (= [2] (mapv :face (:runs object))))))

(deftest clearing-a-caption-previews-removal-and-keeps-its-typing-style
  (let [caption {:kind :text :text "Heat" :pos [30 40] :runs [{:text "Heat" :font "Arial" :size 9 :face 2}]}
        document (assoc-in m/blank [:objects 1] caption)
        state (editor/create document)
        editing (editor/begin-caption state nil 1)
        cleared (editor/change-caption-text editing "")
        retyped (editor/change-caption-text cleared "Cool")
        removed (editor/apply-caption cleared)
        blank (-> state (editor/begin-caption [40 50] nil) (editor/change-caption-text "   "))]
    (is (= document (editor/document cleared)))
    (is (nil? (get-in cleared [:text-edit :preview :objects 1])))
    (is (= document (editor/document (editor/cancel cleared))))
    (is (= [{:text "Cool" :font "Arial" :size 9 :face 2}]
           (get-in retyped [:text-edit :positioned :runs])))
    (is (empty? (:objects (editor/document removed))))
    (is (empty? (:selection removed)))
    (is (= document (editor/document (editor/undo removed))))
    (is (= document (editor/document (editor/dismiss-item-edit blank :text-edit))))))
