(ns molsketch-cljs.reactions-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.reaction-edit :as edit]
            [molsketch-cljs.reaction-layout :as layout]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.visual-fixtures :as fixtures]
            ["fs" :as fs]))

(def layout-document
  (assoc m/blank
         :nodes {1 {:pos [20 25] :elem :O} 2 {:pos [34 18]} 3 {:pos [66 33] :elem :N}
                 4 {:pos [135 53] :elem :S} 5 {:pos [148 45]} 6 {:pos [235 30] :elem :Br}
                 7 {:pos [55 111] :elem :Cl}}
         :bonds {8 {:nodes #{1 2}} 9 {:nodes #{4 5}}}
         :objects {10 {:kind :arrow :from [78 27] :to [122 52] :head-type :open}
                   11 {:kind :arrow :from [166 47] :to [213 29] :arrow-type :equilibrium}
                   12 (m/plus-mark m/blank [46 30])
                   13 {:kind :text :text "Long reaction conditions with H₂O" :pos [108 16] :text-anchor "middle"}
                   14 {:kind :text :text "Cold" :pos [118 77]}
                   15 {:kind :text :text "Off-route note" :pos [12 130]}}
         :schemes {16 [{:id 17 :reactants [[1 2] [3]] :products [[4 5]] :arrows [10]
                        :pluses [12] :above [{:object 13}] :below [{:object 14}] :manual-map [[2 5]]}
                       {:id 18 :reactants [[4 5]] :products [[6]] :arrows [11]}]}))

(deftest a-horizontal-preview-preserves-chemistry-and-spacing
  (let [document layout-document
        editor (-> (editor/create document) (assoc :selection #{[:objects 10]}) editor/begin-reaction)
        draft (update editor :reaction-edit edit/change edit/toggle-layout)
        drawing (editor/document draft)
        applied (editor/finish-reaction draft true)
        box #(arrange/bounds drawing %)
        node-box #(box (into #{} (map (fn [id] [:nodes id])) %))
        object-box #(box #{[:objects %]})
        left first
        top second
        right #(nth % 2)
        bottom last
        arrow (object-box 10)
        next-arrow (object-box 11)
        intermediate (node-box [4 5])
        [start end] ((juxt :from :to) (get-in drawing [:objects 10]))
        restored (cdxml/read (cdxml/write (editor/document applied)))]
    (is (nil? (get-in draft [:reaction-edit :layout-error])))
    (is (empty? (get-in draft [:history :past])))
    (is (= document (editor/document (editor/finish-reaction draft false))))
    (is (= document (editor/document (editor/undo applied))))
    (is (= 1 (count (get-in applied [:history :past]))))
    (is (= (:bonds document) (:bonds drawing)))
    (is (= (get-in document [:nodes 7]) (get-in drawing [:nodes 7])))
    (is (= (get-in document [:objects 15]) (get-in drawing [:objects 15])))
    (is (< (right (node-box [1 2])) (left (object-box 12)) (right (object-box 12))
           (left (node-box [3])) (right (node-box [3])) (left arrow)))
    (is (< (right arrow) (left intermediate) (right intermediate) (left next-arrow)))
    (is (< (right next-arrow) (left (node-box [6]))))
    (is (< (bottom (object-box 13)) (top arrow) (bottom arrow) (top (object-box 14))))
    (is (<= (first start) (left (object-box 13)) (right (object-box 13)) (first end)))
    (is (= (second start) (second end)))
    (is (= :open (get-in drawing [:objects 10 :head-type])))
    (is (= :equilibrium (get-in restored [:objects 11 :arrow-type])))
    (is (= [[4 5]] (get-in restored [:schemes 16 0 :products]) (get-in restored [:schemes 16 1 :reactants])))
    (is (= [[2 5]] (get-in restored [:schemes 16 0 :manual-map])))))

(deftest a-preview-is-recomputed-or-removed-after-a-role-change
  (let [draft (edit/start layout-document #{[:objects 10]})
        preview (edit/change draft edit/toggle-layout)
        branched (edit/change preview update-in [:steps 1 :reactants] conj [7])
        reset (edit/change branched edit/toggle-layout)]
    (is (some? (:layout-preview preview)))
    (is (nil? (:layout-preview branched)))
    (is (re-find #"products to match" (:layout-error branched)))
    (is (nil? (:layout-error reset)))
    (is (= layout-document (:base reset)))
    (is (thrown-with-msg? js/Error #"products to match"
                          (layout/arrange-horizontal layout-document (:steps branched))))))

(deftest arranging-parallel-arrows-twice-preserves-the-baseline
  (let [original (-> layout-document
                     (assoc-in [:objects 19] {:kind :arrow :from [82 43] :to [124 64] :line-type :dash})
                     (update-in [:schemes 16 0 :arrows] conj 19))
        steps (get-in original [:schemes 16])
        once (layout/arrange-horizontal original steps)
        twice (layout/arrange-horizontal once steps)]
    (is (not= (get-in once [:objects 10 :from]) (get-in once [:objects 19 :from])))
    (is (= (:nodes once) (:nodes twice)))
    (is (= (:objects once) (:objects twice)))))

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
                       part (m/selected-document xml (edit/step-items first-step))
                       relinked (editor/link-reaction (assoc (editor/create (dissoc document :schemes)) :selection (edit/step-items first-step)))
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

(deftest manual-scheme-roles-and-atom-maps-are-one-edit
  (let [document (assoc m/blank
                        :nodes {1 {:pos [10 40]} 2 {:pos [100 40]} 3 {:pos [200 40]} 4 {:pos [172 20] :elem :O}}
                        :objects {5 {:kind :arrow :from [35 40] :to [75 40]}
                                  6 {:kind :arrow :from [126 40] :to [166 40]}
                                  7 {:kind :text :pos [50 28] :text "Heat"}
                                  8 (m/plus-mark m/blank [185 40])})
        role (fn [state role] (update state :reaction-edit edit/choose-role role))
        pick #(editor/pointer-down %1 %2 {})
        select-arrow (assoc (editor/create document) :selection #{[:objects 5]})
        initial (editor/begin-reaction select-arrow)
        invalid (editor/finish-reaction initial true)
        first-step (-> initial (pick [10 40]) (role :products) (pick [100 40])
                       (role :above) (pick [55 26]) (role :atom-map) (pick [10 40]) (pick [100 40]))
        second-step (-> first-step (role :new-step) (pick [146 40]) (pick [100 40])
                        (role :products) (pick [200 40]) (pick [172 20])
                        (role :pluses) (pick [185 40]) (role :atom-map) (pick [100 40]))
        rejected (pick second-step [172 20])
        mapped (pick rejected [200 40])
        removed-pair (-> mapped (pick [100 40]) (pick [200 40]))
        saved (editor/finish-reaction mapped true)
        changed (editor/document saved)
        [first second] (first (vals (:schemes changed)))]
    (is (= "Step 1 · Choose a reactant or product" (get-in invalid [:reaction-edit :error])))
    (is (empty? (get-in mapped [:history :past])))
    (is (= document (editor/document mapped) (editor/document (editor/finish-reaction mapped false))))
    (is (= (:selection select-arrow) (:selection (editor/finish-reaction mapped false))))
    (is (= "Map atoms of the same element" (get-in rejected [:reaction-edit :error])))
    (is (= [] (reactions/mapped-pairs (edit/current-step (:reaction-edit removed-pair)))))
    (is (= [[2]] (:products first) (:reactants second)))
    (is (= [{:object 7}] (:above first)))
    (is (= [8] (:pluses second)))
    (is (= [[2 3]] (:atom-map second) (:manual-map second)))
    (is (= 1 (count (get-in saved [:history :past]))))
    (is (= document (editor/document (editor/undo saved))))
    (is (= changed (editor/document (editor/redo (editor/undo saved)))))
    (is (= (:schemes changed) (:schemes (cdxml/read (cdxml/write changed)))))))

(deftest native-steps-can-be-combined-and-reordered-with-their-own-properties
  (let [xml (str "<CDXML><page id='120'>"
                 "<fragment id='11'><n id='1' p='45 60'/></fragment>"
                 "<fragment id='12'><n id='2' p='145 60'/></fragment>"
                 "<fragment id='13'><n id='3' p='245 60'/></fragment>"
                 "<arrow id='14' Tail3D='75 60 0' Head3D='115 60 0'/>"
                 "<arrow id='15' Tail3D='175 60 0' Head3D='215 60 0'/>"
                 "<graphic id='16' GraphicType='Symbol' SymbolType='Plus' BoundingBox='164 56 172 64'/>"
                 "<scheme id='30'><step id='31' ReactionStepReactants='11' ReactionStepProducts='12' ReactionStepArrows='14'/></scheme>"
                 "<scheme id='40'><step id='41' ReactionStepReactants='12' ReactionStepProducts='13' ReactionStepArrows='15'"
                 " ReactionStepPlusses='16' ReactionStepAtomMap='2 3' ReactionStepAtomMapAuto='2 3' extra='source detail'/></scheme>"
                 "</page></CDXML>")
        document (cdxml/read xml)
        state (-> (editor/create document) (assoc :selection #{[:objects 14]}) editor/begin-reaction)
        joined (-> state
                   (update :reaction-edit edit/choose-role :new-step)
                   (editor/pointer-down [195 60] {})
                   (editor/finish-reaction true)
                   editor/document)
        xml-joined (cdxml/read (cdxml/write joined))
        adopted (-> (editor/create xml-joined) (assoc :selection #{[:objects 15]}) editor/begin-reaction
                    (update :reaction-edit edit/move-step -1)
                    (editor/finish-reaction true) editor/document)
        rendered (cdxml/write adopted)
        native (chemdraw/read (cdx/read (cdx/write (chemdraw/write adopted))))
        restored (cdxml/read rendered)
        scheme (get-in adopted [:schemes 30])]
    (is (= xml (cdxml/write document)))
    (is (= {:kind :plus :pos [168 60] :span [8 8]}
           (select-keys (get-in document [:objects 16]) [:kind :pos :span])))
    (is (= [31 41] (mapv :id (get-in joined [:schemes 30]))))
    (is (= [30] (vec (keys (:schemes joined)))))
    (is (= [41 31] (mapv :id scheme)))
    (is (= [[2 3]] (:auto-map (first scheme))))
    (is (= [16] (:pluses (first scheme))))
    (is (= (:schemes adopted) (:schemes restored) (:schemes native) (:schemes (svg/read (svg/write adopted)))))
    (is (.includes rendered "extra=\"source detail\""))
    (let [part (m/selected-document restored (edit/step-items (first scheme)))
          copied (cdxml/read (cdxml/write (first (m/append-document m/blank part [30 10]))))]
      (is (= 1 (count (:schemes copied))))
      (is (= [[198 70]] (mapv :pos (filter #(= :plus (:kind %)) (vals (:objects copied)))))))))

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
          revised (chemdraw/write translated)
          [scheme steps] (apply max-key (comp count val) (:schemes doc))
          last-arrow (first (:arrows (peek steps)))
          reordered (-> (editor/create doc) (assoc :selection #{[:objects last-arrow]}) editor/begin-reaction
                        (update :reaction-edit edit/move-step -1) (editor/finish-reaction true) editor/document)
          reopened (cdxml/read (cdxml/write reordered))]
      (is (= [1 1 1 1 2 3] (sort (map count (vals (:schemes doc))))))
      (is (= tree (chemdraw/write doc)))
      (is (= (mapv :properties (sort-by :id (native-steps tree)))
             (mapv :properties (sort-by :id (native-steps revised)))))
      (is (= (:schemes doc) (:schemes (chemdraw/read revised))))
      (is (= (mapv :id [(first steps) (peek steps) (second steps)])
             (mapv :id (get-in reopened [:schemes scheme]))))
      (is (= (set steps) (set (get-in reopened [:schemes scheme]))))
      (is (= (dissoc (:schemes doc) scheme) (dissoc (:schemes reopened) scheme))))))
