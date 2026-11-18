(ns molsketch-cljs.reactions-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.visual-fixtures :as fixtures]
            ["fs" :as fs]))

(defn step-items [step]
  (into (set (map #(vector :nodes %) (m/step-atoms step))) (map #(vector :objects %) (m/step-objects step))))

(defn native-steps [tree]
  (filter #(= 0x800e (:tag %)) (source/objects tree)))

(deftest linked-reaction-round-trips-and-follows-the-artwork
  (async done
    (-> (fixtures/load-document (first (filter #(= "linked-reaction-scheme" (:id %)) (fixtures/cases))))
        (.then (fn [document]
                 (let [[_ [first-step second-step]] (first (:schemes document))
                       tree (chemdraw/write document)
                       xml (cdxml/read (cdxml/write document))
                       binary (chemdraw/read (cdx/read (cdx/write tree)))
                       copied (first (m/append-document xml xml [360 0]))
                       part (m/selected-document xml (step-items first-step))
                       relinked (editor/link-reaction (assoc (editor/create (dissoc document :schemes)) :selection (step-items first-step)))
                       added (editor/commit relinked (m/sprout (editor/document relinked) (ffirst (:reactants first-step))))
                       without-condition (m/delete-selection xml #{[:objects (get-in first-step [:above 0 :object])]})
                       without-arrow (m/delete-selection xml #{[:objects (first (:arrows first-step))]})
                       references (set (mapcat source/references (native-steps tree)))]
                   (is (= (:products first-step) (:reactants second-step)))
                   (is (= "Oxidation" (get-in xml [:objects (get-in first-step [:above 0 :object]) :text])))
                   (is (every? (set (map :id (source/objects tree))) references))
                   (is (= (:schemes document) (:schemes xml) (:schemes binary) (:schemes (svg/read (svg/write document)))))
                   (is (= [1] (mapv count (vals (:schemes (cdxml/read (cdxml/write part)))))))
                   (is (= 4 (count (native-steps (chemdraw/write copied)))))
                   (is (= 1 (count (:schemes (editor/document relinked)))))
                   (is (empty? (:schemes (editor/document (editor/undo relinked)))))
                   (is (= 4 (count (get-in (first (vals (:schemes (editor/document added)))) [0 :reactants 0]))))
                   (is (= 2 (count (native-steps (chemdraw/write without-condition)))))
                   (is (= 1 (count (native-steps (chemdraw/write without-arrow))))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest ungrouping-a-native-participant-reassigns-the-native-reference
  (let [doc (cdxml/read (str "<CDXML><page id='30'><group id='10'><fragment id='11'>"
                             "<n id='1' p='45 65'/></fragment><t id='15' p='45 80'><s>Start</s></t></group>"
                             "<fragment id='12'><n id='2' p='145 65' Element='8'/></fragment>"
                             "<arrow id='13' Head3D='115 65 0' Tail3D='75 65 0'/>"
                             "<scheme id='20'><step id='21' ReactionStepReactants='10' ReactionStepProducts='12' ReactionStepArrows='13'/>"
                             "</scheme></page></CDXML>"))
        [ungrouped] (m/ungroup-items doc #{[:groups 10]})
        tree (chemdraw/write ungrouped)
        result (cdxml/read (cdxml/write ungrouped))]
    (is (= (:schemes doc) (:schemes result)))
    (is (empty? (:groups result)))
    (is (= [11 12 13] (vec (sort (source/references (first (native-steps tree)))))))))

(deftest reference-schemes-are-editable-with-the-original-native-data-retained
  (when-let [filename (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [tree (cdx/read (js/Uint8Array. (fs/readFileSync filename)))
          doc (chemdraw/read tree)
          translated (m/transform-selection doc #{} (fn [[x y]] [(+ x 12) (+ y 16)]))
          revised (chemdraw/write translated)]
      (is (= [1 1 1 1 2 3] (sort (map count (vals (:schemes doc))))))
      (is (= tree (chemdraw/write doc)))
      (is (= (mapv :properties (sort-by :id (native-steps tree)))
             (mapv :properties (sort-by :id (native-steps revised)))))
      (is (= (:schemes doc) (:schemes (chemdraw/read revised)))))))
