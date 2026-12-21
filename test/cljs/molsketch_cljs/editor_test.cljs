(ns molsketch-cljs.editor-test
  (:require [cljs.test :refer-macros [deftest is]]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.editor :as e]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.touch :as touch]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.model-test :refer [ethanol]]))

(deftest history-keeps-a-selection-while-its-items-still-match
  (let [picked #{[:nodes 1] [:bonds 4]}
        initial (assoc (e/create ethanol) :selection picked)
        painted (e/commit initial (assoc-in ethanol [:bonds 4 :style :line-width] 2))
        back (e/undo painted)
        forward (e/redo back)
        reconnected (e/commit initial (m/connect ethanol 1 3))
        grouped (e/arrange-selection initial :group nil)
        ungrouped (-> grouped e/undo (assoc :selection #{[:bonds 4]}))
        opened (-> initial (e/replace-document (assoc-in ethanol [:nodes 1 :pos] [-400 250]))
                   (assoc :selection picked))]
    (is (= picked (:selection (e/undo initial)) (:selection back) (:selection forward)))
    (is (= ethanol (e/document back)))
    (is (= (e/document painted) (e/document forward)))
    (is (= "Selection grouped" (:message grouped)))
    (is (seq (:groups (e/document grouped))))
    (is (empty? (:selection (e/undo reconnected))))
    (is (empty? (:selection (e/redo ungrouped))))
    (is (empty? (:selection (e/undo opened))))))

(deftest sampling-text-size-follows-a-group-selection
  (let [caption (m/next-id ethanol)
        document (assoc-in ethanol [:objects caption] {:kind :text :pos [0 30] :text "Ethanol"})
        [grouped _ group] (m/group-items document #{[:nodes 3] [:objects caption]})
        selected #{[:groups group]}
        draft (e/begin-text-size-match (assoc (e/create grouped) :selection selected))]
    (is (= selected (get-in draft [:alignment :selection])))
    (is (= #{[:nodes 3] [:objects caption]} (get-in draft [:alignment :text-items])))))

(deftest zooming-out-from-a-page-fit-uses-the-drawing-and-pane-size
  (let [document (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [1800 1200]}})
        size [220 90]
        view (e/fitted-view (arrange/bounds document nil) size)
        state (assoc (e/create document) :size size :view view)
        offset [76 38]
        anchor (e/view-point view offset)
        smaller (e/zoomed-view state anchor 0.8)
        limit (e/zoomed-view state anchor 0.001)
        below-limit (update view :zoom / 8)
        blank (e/create m/blank)]
    (is (< (:zoom view) 0.2))
    (is (= (* 0.8 (:zoom view)) (:zoom smaller)))
    (is (< (v/distance anchor (e/view-point smaller offset)) 1e-10))
    (is (= (/ (:zoom view) 4) (:zoom limit)))
    (is (= limit (e/zoomed-view (assoc state :view limit) anchor 0.8)))
    (is (= below-limit (e/zoomed-view (assoc state :view below-limit) anchor 0.8)))
    (is (= 0.2 (:zoom (e/zoomed-view blank anchor 0.001))))))

(deftest the-finger-left-after-a-pinch-continues-panning
  (let [initial (assoc (e/create ethanol) :tool :element :element-tool :N :selection #{[:nodes 1]})
        two-fingers (-> initial (touch/press 4 [100 120] {}) (touch/press 6 [240 120] {}))
        zoomed (touch/move two-fingers 6 [280 120] {})
        remaining (touch/release zoomed 6 [280 120] {})
        fixed (e/view-point (:view remaining) [100 120])
        panned (touch/move remaining 4 [140 155] {})
        done (touch/release panned 4 [140 155] {})]
    (is (= (:zoom (:view zoomed)) (:zoom (:view done))))
    (is (< (v/distance fixed (e/view-point (:view done) [140 155])) 1e-8))
    (is (identical? (:history initial) (:history done)))
    (is (= (:selection initial) (:selection done)))
    (is (nil? (:touch done)))))

(deftest a-touch-box-can-finish-with-only-press-and-release-samples
  (let [initial (assoc (e/create ethanol) :selection #{[:nodes 3]} :view {:x 0 :y 0 :zoom 1})
        start [-18 -20] end [17 12]
        pressed (touch/press initial 1 start {:shift true})
        fast (touch/release pressed 1 end {:shift true})
        ordinary (-> pressed (touch/move 1 end {:shift true}) (touch/release 1 end {:shift true}))
        tap (touch/release pressed 1 (v/translate start [2 1]) {:shift true})]
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (:selection fast) (:selection ordinary)))
    (is (= (:selection initial) (:selection tap)))
    (is (identical? (:history initial) (:history fast)))
    (is (nil? (:touch fast)))
    (is (nil? (:gesture fast)))))

(deftest a-coalesced-touch-loop-can-leave-and-return-to-the-original-contact
  (let [initial (assoc (e/create ethanol) :tool :lasso :view {:x 0 :y 0 :zoom 1})
        start [-18 -20]
        corners [[45 -20] [45 35] [-18 35]]
        pressed (touch/press initial 1 start {})
        fast (touch/move pressed 1 start {} corners)
        individual (reduce #(touch/move %1 1 %2 {}) pressed (conj corners start))
        finish #(touch/release % 1 start {})]
    (is (= :drawing (get-in fast [:touch :mode])))
    (is (= (get-in individual [:gesture :points]) (get-in fast [:gesture :points])))
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (:selection (finish fast)) (:selection (finish individual))))
    (is (identical? (:history initial) (:history (finish fast))))))

(deftest a-click-can-reach-a-bond-from-a-clear-area-selection-start
  (let [document (assoc m/blank
                        :nodes {1 {:pos [0 20]} 2 {:pos [18 20]}
                                4 {:elem :O :pos [65 -24]} 5 {:elem :Cl :pos [160 -24]}}
                        :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        initial (assoc (e/create document) :view {:x 0 :y 0 :zoom 0.25} :selection #{[:nodes 5]})
        start [18 0]
        modifiers {:shift true}]
    (doseq [tool [:select :lasso]]
      (let [state (assoc initial :tool tool)
            target (e/target state start)
            pressed (e/pointer-down state start modifiers)
            tap (e/pointer-up pressed start modifiers)
            traced (if (= tool :lasso)
                     (-> (e/pointer-move pressed start modifiers [[106 0] [106 -56] [18 -56]])
                         (e/pointer-up start modifiers))
                     (e/pointer-up pressed [106 -56] modifiers))]
        (is (= [:bonds 3] target))
        (is (= #{[:nodes 5] target} (:selection tap)))
        (is (= #{[:nodes 4] [:nodes 5]} (:selection traced)))
        (is (every? #(identical? (:history initial) (:history %)) [tap traced]))))))

(deftest preview-element-replacement-retains-only-compatible-atom-maps
  (let [document (assoc m/blank
                        :nodes {1 {:pos [20 80] :elem :O :isotope 18}
                                2 {:pos [150 80] :elem :O}
                                3 {:pos [20 180] :elem :N}}
                        :objects {4 (e/arrow-draft :normal [54 80] [130 80])}
                        :schemes {5 [{:id 6 :reactants [[1]] :products [[2]] :arrows [4]
                                      :atom-map [[1 2]] :manual-map [[1 2]]}]})
        preview (fn [a b] (-> (e/create document) (assoc :selection #{[:nodes a] [:nodes b]})
                              e/begin-atom-labels (e/change-atom-labels :elem "Cl")))
        both (preview 1 2)
        one (preview 1 3)]
    (is (= [:Cl :Cl :N] (mapv :elem (vals (:nodes (e/document both))))))
    (is (nil? (get-in (e/document both) [:nodes 1 :isotope])))
    (is (= [[1 2]] (get-in (e/document both) [:schemes 5 0 :manual-map])))
    (is (empty? (get-in (e/document one) [:schemes 5 0 :atom-map])))
    (is (= "Previewing 2 atoms · Removes incompatible atom maps" (get-in one [:structure-preview :preview-label])))
    (is (= "Updated 2 atoms · Removed incompatible atom maps" (:message (e/finish-structure-preview one true))))
    (is (= document (e/document (e/cancel one))))))

(deftest subtracting-an-atom-also-removes-selected-bonds-that-would-carry-it
  (let [selected (m/all-items ethanol)
        grouped (assoc-in ethanol [:groups 6] #{[:nodes 2] [:bonds 5]})
        oxygen #{[:nodes 3]}
        ungrouped (selection/subtract-items ethanol selected oxygen)
        remaining (selection/subtract-items grouped selected oxygen)]
    (is (= #{[:nodes 1] [:nodes 2] [:bonds 4]} ungrouped))
    (is (= #{1 2} (m/selection-nodes ethanol ungrouped)))
    (is (= #{[:nodes 1]} remaining))
    (is (= #{1} (m/selection-nodes grouped remaining)))))

(deftest selected-bond-dimensions-change-only-edited-fields
  (let [base (-> ethanol
                 (assoc-in [:bonds 4 :style] {:line-width 1.2 :bond-spacing-abs 2.4 :color "#355CAB"})
                 (assoc-in [:bonds 5 :style] {:margin 1.8 :bond-spacing 0.16}))
        selection #{[:nodes 1] [:nodes 2] [:bonds 5]}
        state (assoc (e/create base) :selection selection)
        opened (e/begin-selected-bond-edit state)
        edited (e/preview-selected-bonds opened {:dimensions {:line-width "1.4" :spacing "18%"}})
        invalid (e/preview-selected-bonds edited {:dimensions {:line-width "0"}})
        committed (e/apply-bond-edit edited)
        result (e/document committed)
        reset (e/set-bond-dimensions result [4 5] {:line-width "" :spacing ""})]
    (is (= #{4 5} (e/selected-bond-ids state)))
    (is (= :mixed (get-in opened [:bond-edit :fields :line-width])))
    (is (= :line-width (get-in invalid [:bond-edit :error-field])))
    (is (= base (e/document invalid)))
    (is (= selection (:selection committed)))
    (is (= (:nodes base) (:nodes result)))
    (is (= {:line-width 1.4 :bond-spacing 0.18 :color "#355CAB"} (get-in result [:bonds 4 :style])))
    (is (= {:line-width 1.4 :bond-spacing 0.18 :margin 1.8} (get-in result [:bonds 5 :style])))
    (is (= {:color "#355CAB"} (get-in reset [:bonds 4 :style])))
    (is (= {:margin 1.8} (get-in reset [:bonds 5 :style])))
    (is (= base (e/document (e/undo committed))))))

(deftest selected-bond-weight-preserves-chemical-and-specialised-strokes
  (let [nodes (into {} (for [i (range 1 11)] [i {:pos [(* 15 i) (* 15 (mod i 2))]}]))
        base (-> (assoc m/blank :nodes nodes)
                 (m/connect 1 2 {:display :bold})
                 (m/connect 3 4 {:order 2 :mol-stereo 3 :display :solid})
                 (m/connect 5 6 {:display :wedge})
                 (m/connect 7 8 {:display :dash})
                 (m/connect 9 10 {:order 3}))
        ids #{11 12 13 14 15}
        state (-> (e/create base)
                  (assoc :selection (into #{} (map #(vector :bonds %)) ids) :hover [:bonds 12])
                  e/begin-selected-bond-edit)
        heavier (e/preview-selected-bonds state {:bold? true})
        heavy-document (get-in heavier [:bond-edit :preview])
        normal (get-in (e/preview-selected-bonds heavier {:bold? false}) [:bond-edit :preview])
        committed (e/apply-bond-edit heavier)]
    (is (= 12 (get-in state [:bond-edit :anchor])))
    (is (= "mixed" (:bold-state (e/selected-bond-format base ids))))
    (is (true? (:bold-state (e/selected-bond-format heavy-document ids))))
    (is (false? (:bold-state (e/selected-bond-format normal ids))))
    (is (= [:bold :bold :wedge :dash nil] (mapv #(get-in heavy-document [:bonds % :display]) (range 11 16))))
    (is (= [:solid :solid :wedge :dash nil] (mapv #(get-in normal [:bonds % :display]) (range 11 16))))
    (is (= 3 (get-in heavy-document [:bonds 12 :mol-stereo])))
    (is (= (:nodes base) (:nodes (e/document committed))))
    (is (= base (e/document (e/undo committed))))))

(deftest double-stroke-placement-keeps-other-bonds-and-dimensions
  (let [nodes (into {} (for [i (range 1 11)] [i {:pos [(* 15 i) (* 15 (mod i 2))]}]))
        base (-> (assoc m/blank :nodes nodes)
                 (m/connect 1 2 {:order 2 :double-side -1})
                 (m/connect 3 4 {:order 2})
                 (m/connect 5 6 {:order 2 :display :wavy})
                 (m/connect 7 8)
                 (m/connect 9 10 {:order 2}))
        selection #{[:nodes 1] [:nodes 2] [:bonds 12] [:bonds 13] [:bonds 14]}
        state (assoc (e/create base) :selection selection)
        ids #(set (e/double-bonds-for-shortcut %))
        opened (e/begin-selected-bond-edit state)
        styled (e/preview-selected-bonds opened {:dimensions {:line-width "1.4"}})
        centred (e/preview-selected-bonds styled {:double-side 0})
        restored (e/preview-selected-bonds centred {:double-side :mixed})
        committed (e/apply-bond-edit centred)
        after (e/document committed)]
    (is (= #{11 12} (ids state) (ids (assoc state :hover [:bonds 11]))))
    (is (= #{15} (ids (assoc state :hover [:bonds 15]))))
    (is (empty? (ids (assoc state :hover [:nodes 1]))))
    (is (= :mixed (get-in opened [:bond-edit :shown-side])))
    (is (= (get-in styled [:bond-edit :preview]) (get-in restored [:bond-edit :preview])))
    (is (= [0 0 nil nil nil] (mapv #(get-in after [:bonds % :double-side]) (range 11 16))))
    (is (= :wavy (get-in after [:bonds 13 :display])))
    (is (= 1.4 (get-in after [:bonds 12 :style :line-width])))
    (is (= base (e/document (e/undo committed))))))

(deftest bond-shortcuts-expand-a-selected-group
  (let [[base _ group] (m/group-items ethanol (m/all-items ethanol))
        point [:bonds 4]
        state (assoc (e/create base) :selection #{[:groups group]} :hover point)
        edited (e/bond-shortcut state {:order 2 :display :solid})]
    (is (e/selected-bonds-at? state point))
    (is (= #{4 5} (e/selected-bond-ids state)))
    (is (= [2 2] (mapv #(get-in (e/document edited) [:bonds % :order]) [4 5])))
    (is (= #{4 5} (set (e/double-bonds-for-shortcut (assoc edited :selection (:selection state) :hover point)))))
    (is (= base (e/document (e/undo edited))))))

(deftest changing-arrow-type-retains-the-draft-shaft-finish
  (let [initial (assoc m/blank :objects {1 {:kind :arrow :arrow-type :normal :from [0 0] :to [60 20]}})
        opened (e/begin-arrow-edit (e/create initial) 1)
        styled (-> opened (e/preview-arrow :line-type :dash) (e/preview-arrow :line-width "1.25"))
        paired (e/preview-arrow-type styled :equilibrium)
        restored (e/preview-arrow-type paired :normal)
        arrow #(get-in % [:arrow-edit :preview :objects 1])]
    (is (= :equilibrium (:arrow-type (arrow paired))))
    (is (= :normal (:arrow-type (arrow restored))))
    (doseq [draft [paired restored]]
      (is (= :dash (:line-type (arrow draft))))
      (is (= 1.25 (get-in (arrow draft) [:style :line-width]))))
    (is (= initial (e/document (e/undo (e/apply-arrow paired)))))))

(deftest arrow-handles-leave-exposed-ink-pickable
  (let [arrow {:kind :arrow :from [0 0] :to [40 0]}
        document (assoc m/blank :objects {1 arrow})
        state (-> (e/create document)
                  (assoc :selection #{[:objects 1]})
                  (assoc-in [:view :zoom] 1))
        nearby (-> document (assoc :nodes {2 {:pos [15 6]} 3 {:pos [25 6]}}) (m/connect 2 3))]
    (is (= [1 :bend [20 0]] (e/handle-at state [24 0])))
    (is (nil? (e/handle-at state [26 0])))
    (is (= [1 :bend [20 0]] (e/handle-at state [20 6])))
    (is (nil? (e/handle-at state [20 11])))
    (is (= [1 :bend [20 0]] (e/handle-at state [20 11] true)))
    (is (nil? (e/handle-at state [31 0] true)))
    (is (nil? (e/handle-at (assoc-in state [:history :present] nearby) [20 6])))))

(deftest shift-click-adds-bond-under-a-transform-grip
  (let [document (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}
                                           3 {:pos [22 -16]} 4 {:pos [22 -4]}})
                     (m/connect 1 2) (m/connect 3 4))
        state (-> (e/create document)
                  (assoc :selection #{[:bonds 5]})
                  (assoc-in [:view :zoom] 1))
        point [22 -10]
        shift {:shift true}
        start (e/pointer-down state point shift)
        picked (e/pointer-up start point shift)
        blocked (e/pointer-up start [34 -22] shift)
        dragged (e/pointer-up start [34 -22] (assoc shift :align true))]
    (is (= [:bonds 6] (e/target state point)))
    (is (= :transform (get-in start [:gesture :mode])))
    (is (= #{[:bonds 5] [:bonds 6]} (:selection picked)))
    (is (= document (e/document picked)))
    (is (= document (e/document blocked)))
    (is (empty? (get-in blocked [:history :past])))
    (is (= #{[:bonds 5]} (:selection dragged)))
    (is (not= (:nodes document) (:nodes (e/document dragged))))
    (is (= document (e/document (e/undo dragged))))))

(deftest pointer-targets-drawn-bond-strokes
  (let [base (assoc m/blank :nodes {1 {:pos [0 -18]} 2 {:pos [0 18]}
                                   3 {:pos [-18 0]} 4 {:pos [18 0]}})
        crossed (-> base (m/connect 1 2 {:z-order 20 :display :bold}) (m/connect 3 4 {:z-order 10}))
        reversed (-> crossed (assoc-in [:bonds 5 :z-order] 10) (assoc-in [:bonds 6 :z-order] 20))
        state (assoc-in (e/create crossed) [:view :zoom] 0.7)]
    (is (= [:bonds 5] (e/hit crossed [0 0] 4)))
    (is (= [:bonds 6] (e/hit reversed [0 0] 4)))
    (is (= [:bonds 5] (e/hit crossed [0.7 0] 4)))
    (is (= [:bonds 6] (e/hit crossed [6 0] 4)))
    (is (= [:bonds 6] (e/hit crossed [-6 0] 4)))
    (is (= [[:bonds 5] [:bonds 6]] (e/targets-at state [0 0])))
    (is (= [[:nodes 1]] (e/targets-at state [0 -18])))
    (is (= [:nodes 2] (e/hit crossed [0 18] 4)))
    (is (= #{5} (set (keys (selection/swept-bond-contacts crossed [-1.25 -0.35] [1.25 0.35])))))
    (is (= #{6} (set (keys (selection/swept-bond-contacts reversed [-0.35 -1.25] [0.35 1.25])))))
    (is (empty? (selection/swept-bond-contacts crossed [-5 17] [5 17]))))
  (let [base (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [32 0]}
                                   3 {:pos [0 4]} 4 {:pos [32 4]}})
        parallel (-> base
                     (m/connect 1 2 {:order 2 :double-side 1 :style {:bond-spacing-abs 5}})
                     (m/connect 3 4))]
    (is (= [:bonds 5] (e/hit parallel [16 5] 1.5)))
    (is (= [:bonds 6] (e/hit parallel [16 4] 1.5))))
  (let [base (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [32 0]}})
        wedge (m/connect base 1 2 {:display :wedge :style {:bold-width 8}})
        dashed (m/connect base 1 2 {:display :dash})]
    (is (= [:bonds 3] (e/hit wedge [24 4] 1)))
    (is (= [:bonds 3] (e/hit dashed [7 0] 1)))))

(deftest brush-strokes-respect-the-union-of-foreground-ink
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [30 0]}})
                 (m/connect 1 2))
        frame (fn [left right] (shapes/from-corners :rectangle [left -2] [right 2]))
        panel (fn [left right] (assoc (frame left right) :filled? true))
        swept #(set (keys (selection/swept-bond-contacts % [8 0] [22 0])))
        covered (assoc base :objects {4 (panel 6 15) 5 (panel 15 24)})
        gap (assoc-in covered [:objects 5] (panel 15.075 24))
        arrow (assoc base :objects {4 {:kind :arrow :from [5 0] :to [25 0]}})]
    (is (= {3 [8 0]} (selection/swept-bond-contacts base [8 0] [22 0])))
    (is (empty? (swept covered)))
    (doseq [angle [17 43 68 129 217 311]
            :let [rotate #(v/rotate-degrees % angle)
                  turned (m/transform-selection covered #{} rotate)]]
      (is (empty? (selection/swept-bond-contacts turned (rotate [8 0]) (rotate [22 0])))))
    (is (< (v/distance [15.025 0] (get (selection/swept-bond-contacts gap [8 0] [22 0]) 3)) 1e-8))
    (is (< (v/distance [15.05 0] (get (selection/swept-bond-contacts gap [22 0] [8 0]) 3)) 1e-8))
    (is (= #{3} (swept (assoc-in covered [:objects 5 :layer] -1))))
    (is (= #{3} (swept (assoc base :objects {4 (frame 6 24)}))))
    (is (empty? (swept arrow)))
    (is (= #{3} (swept (-> covered
                           (assoc-in [:bonds 3 :z-order] 50)
                           (assoc-in [:objects 4 :z-order] 10)
                           (assoc-in [:objects 5 :z-order] 11)))))))

(deftest visual-depth-applies-to-visible-chemistry-and-artwork-together
  (let [panel (assoc (shapes/from-corners :rectangle [-15 -16] [55 16]) :filled? true)
        base (-> (assoc m/blank :nodes {1 {:elem :O :pos [0 0] :z-order 50}
                                        2 {:pos [40 0] :z-order 50}})
                 (m/connect 1 2 {:z-order 50})
                 (assoc :objects {9 panel}))
        behind (assoc-in base [:objects 9 :layer] -1)
        native-behind (assoc-in base [:objects 9 :z-order] 2)
        native-front (assoc-in base [:objects 9 :z-order] 60)
        mixed (assoc base :groups {10 #{[:bonds 3] [:groups 11]} 11 #{[:objects 9]}})
        hit (fn [document point] (e/hit document point 2))]
    (doseq [front [base native-front]]
      (is (= [:objects 9] (hit front [0 0]) (hit front [20 0]) (hit front [40 0]))))
    (doseq [rear [behind native-behind]]
      (is (= [:nodes 1] (hit rear [0 0])))
      (is (= [:bonds 3] (hit rear [20 0])))
      (is (= [:nodes 2] (hit rear [40 0]))))
    ;; The nested panel paints in front of its own bond but behind the separate oxygen label.
    (is (= [:nodes 1] (hit mixed [0 0])))
    (is (= [:objects 9] (hit mixed [20 0]) (hit mixed [40 0])))))

(deftest thin-arrow-picking-uses-ink-when-an-atom-halo-reaches-its-shaft
  (let [base (assoc m/blank
                    :nodes {1 {:elem :O :pos [40 12]}}
                    :objects {2 {:kind :arrow :from [0 0] :to [80 0]}})
        state (assoc-in (e/create base) [:view :zoom] 0.6)
        shaft-pixel [40 1.35]
        beside-bond (-> base
                        (assoc-in [:nodes 3 :pos] [20 1.35])
                        (assoc-in [:nodes 4 :pos] [60 1.35])
                        (m/connect 3 4))
        with-bond (assoc-in (e/create beside-bond) [:view :zoom] 0.6)]
    (doseq [tool [:select :lasso :arrow]]
      (is (= [:objects 2] (e/target (assoc state :tool tool) shaft-pixel)))
      (is (= [:nodes 1] (e/target (assoc state :tool tool) [40 12])))
      (is (= [:bonds 5] (e/target (assoc with-bond :tool tool) shaft-pixel))))
    (is (= [:nodes 1] (e/target (assoc state :tool :bond) shaft-pixel)))))

(deftest a-click-reverses-a-matching-directional-bond-and-a-repeated-sweep-is-idempotent
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 -10]} 2 {:pos [0 10]}
                                       3 {:pos [26 -10]} 4 {:pos [26 10]}})
                 (m/connect 1 2 {:display :wedge}) (m/connect 3 4))
        wedge {:order 1 :display :wedge}
        hash {:order 1 :display :hash}
        initial (assoc (e/create base) :tool :bond :bond-properties wedge)
        pressed (e/pointer-down initial [0 0] {})
        clicked (e/pointer-up pressed [0 0] {})
        preview (e/pointer-move pressed [31 3] {})
        changed (e/change-gesture-bond preview hash {})
        edited (e/pointer-up changed [31 3] {})
        repeated (-> edited (e/pointer-down [0 0] {}) (e/pointer-up [31 3] {}))
        displays (fn [state] (mapv #(get-in (e/document state) [:bonds % :display] :solid) [5 6]))]
    (is (= [:wedge-end :solid] (displays clicked)))
    (is (= [:wedge :wedge-end] (displays preview)))
    (is (= [:hash :hash-end] (displays changed) (displays edited)))
    (is (= (:nodes base) (:nodes (e/document edited))))
    (is (identical? (:history initial) (:history changed)))
    (is (identical? (:history edited) (:history repeated)))
    (is (= base (e/document (e/undo edited))))))

(deftest direct-picking-keeps-short-bonds-and-their-endpoints-distinct
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [6 0]} 3 {:pos [6 12]}})
                 (m/connect 1 2 {:order 2 :double-side 1}) (m/connect 2 3))
        base (assoc-in base [:objects 6] {:kind :arrow :from [-4 -7] :to [20 -7]})
        state (assoc-in (e/create base) [:view :zoom] 0.5)
        [[_ {:keys [x1 y1 x2 y2]}] [_ inset]] (drawing/bond-primitives (drawing/bond base 4))
        midpoint [(/ (+ x1 x2) 2) (/ (+ y1 y2) 2)]
        inset-midpoint [(/ (+ (:x1 inset) (:x2 inset)) 2) (:y1 inset)]
        label-doc (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [12 0] :elem :O}}) (m/connect 1 2))
        [[_ top] [right bottom]] (:box (drawing/label-layout label-doc 2))]
    (doseq [point [midpoint inset-midpoint]]
      (is (= [:bonds 4] (e/target state point)))
      (is (= [:bonds 4] (e/ring-target state point)))
      (is (= [:bonds 4] (e/target (e/arm-arrow state :normal :circular) point))))
    (is (= [:nodes 1] (e/target state [1.5 0])))
    (is (= [:nodes 2] (e/target state [6 0])))
    (is (= [:objects 6] (e/target state [3 -7])))
    (is (= [:objects 6] (e/target state [3 -5])))
    (is (= [:nodes 2] (e/hit label-doc [(- right 0.1) (/ (+ top bottom) 2)] 0.5)))
    (is (some? (e/atom-at base midpoint 20)))))

(deftest bond-order-edit-checks-neighbouring-strokes-when-a-label-grows
  (let [base (assoc m/blank
                    :nodes {1 {:elem :P :pos [40 40]} 2 {:pos [56 40]}
                            3 {:pos [37 45.1961524]} 4 {:pos [69 48]}}
                    :bonds {10 {:nodes #{1 2} :ends [1 2] :order 2}
                            11 {:nodes #{1 3} :ends [1 3] :order 1}
                            12 {:nodes #{2 4} :ends [2 4] :order 1}})
        edited (construction/change-bond base 10 {:order 1})
        ink? (fn [document id] (some? (drawing/bond-ink-box (drawing/bond document id))))
        error (try (e/edit-bonds base [10] {:order 1})
                   (catch cljs.core.ExceptionInfo error (ex-data error)))]
    (is (ink? base 11))
    (is (ink? edited 10))
    (is (not (ink? edited 11)))
    (is (= [11] (:unpainted-bonds error)))))

(deftest drawing-dimensions-preview-and-commit-with-local-overrides
  (let [base (-> ethanol
                 (assoc-in [:style :bond-spacing-abs] 5.5)
                 (assoc-in [:bonds 5 :style] {:bond-spacing-abs 2.25 :line-width 0.75}))
        selection #{[:bonds 4]}
        state (assoc (e/create base) :selection selection)
        draft (-> state e/begin-style-edit
                  (e/preview-style-dimension :bond-length "20 pt")
                  (e/preview-style-dimension :line-width "1.25")
                  (e/preview-style-dimension :spacing "12.5 %"))
        invalid (e/preview-style-dimension draft :spacing "12px")
        preview (e/document draft)
        applied (e/apply-style-edit draft)
        reset (-> applied e/begin-style-edit (e/preview-style-dimension :line-width "") e/apply-style-edit e/document)
        reopened (cdxml/read (cdxml/write (e/document applied)))]
    (is (= base (get-in draft [:history :present]) (e/document (e/cancel draft))))
    (is (= base (e/document invalid)))
    (is (= :spacing (get-in invalid [:style-edit :error-field])))
    (is (= invalid (e/apply-style-edit invalid)))
    (is (= (:nodes base) (:nodes preview)))
    (is (= (:bonds base) (:bonds preview)))
    (is (= (select-keys (:style preview) [:bond-length :line-width :bond-spacing :bond-spacing-abs])
           {:bond-length 20 :line-width 1.25 :bond-spacing 0.125}))
    (is (= 1.25 (:line-width (drawing/style preview (get-in preview [:bonds 4])))))
    (is (= 0.75 (:line-width (drawing/style preview (get-in preview [:bonds 5])))))
    (is (= 2.25 (drawing/bond-separation preview (get-in preview [:bonds 5]))))
    (is (= selection (:selection applied)))
    (is (= [base] (get-in applied [:history :past])))
    (is (= base (e/document (e/undo applied))))
    (is (= preview (e/document (e/redo (e/undo applied)))))
    (is (= (:style preview) (:style reopened)))
    (is (= (:line-width m/reference-style) (get-in reset [:style :line-width])))))

(deftest drag-is-one-transaction
  (let [state (-> (e/create ethanol)
                  (e/pointer-down [0 0] {})
                  (e/pointer-move [1 1] {})
                  (e/pointer-move [2 2] {}))]
    (is (empty? (get-in state [:history :past])))
    (let [fixed (get-in ethanol [:nodes 2 :pos])
          before (get-in ethanol [:nodes 1 :pos])
          after (get-in (e/document state) [:nodes 1 :pos])]
      (is (not= before after))
      (is (< (abs (- (v/distance before fixed) (v/distance after fixed))) 1e-8)))
    (is (= ethanol (e/document (e/cancel state))))
    (let [committed (e/pointer-up state [5 5] {})]
      (is (= 1 (count (get-in committed [:history :past]))))
      (is (= ethanol (e/document (e/undo committed)))))))

(deftest dragging-a-terminal-atom-preserves-the-existing-length
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [16 0]}
                                       3 {:pos [16 16]} 4 {:pos [16 36]}})
                 (m/connect 1 2))
        initial (e/create base)
        drag (e/pointer-down initial [0 0] {})
        aim [16 36]
        blocked (e/pointer-move drag aim {})
        swung (e/refresh-modifiers blocked {:align true})
        free (e/refresh-modifiers blocked {:alt true})
        early (-> initial (e/pointer-down [0 0] {:alt true}) (e/pointer-up aim {:alt true}))
        fixed-click (e/pointer-up drag [-30 0] {})
        joined (e/pointer-up drag [16 16] {})]
    (is (= base (e/document blocked)))
    (is (contains? (get-in blocked [:gesture :atom-pivot-obstacles :nodes]) 3))
    (is (nil? (get-in blocked [:gesture :join-preview])))
    (is (= [16 16] (get-in (e/document swung) [:nodes 1 :pos])))
    (is (= [16 0] (get-in (e/document swung) [:nodes 2 :pos])))
    (is (nil? (get-in swung [:gesture :join-preview])))
    (is (= aim (get-in (e/document free) [:nodes 1 :pos])))
    (is (= (e/document free) (e/document early)))
    (is (= [base] (get-in early [:history :past])))
    (is (= base (e/document (e/refresh-modifiers free {}))))
    (is (= base (e/document fixed-click)))
    (is (empty? (get-in fixed-click [:history :past])))
    (is (= [16 16] (get-in (e/document joined) [:nodes 3 :pos])))
    (is (= #{2 3 4} (set (keys (:nodes (e/document joined))))))))

(deftest dragging-an-internal-atom-moves-the-whole-molecule
  (let [base (assoc-in ethanol [:nodes 9] {:pos [90 85]})
        start (get-in base [:nodes 2 :pos])
        delta [14 27]
        end (v/translate start delta)
        held (e/pointer-down (e/create base) start {})
        preview (e/pointer-move held end {})
        placed (e/pointer-up preview end {})
        free (e/refresh-modifiers preview {:alt true})
        early (-> (e/create base) (e/pointer-down start {:alt true}) (e/pointer-up end {:alt true}))]
    (is (= #{[:nodes 2]} (:selection held)))
    (is (= (m/molecular-items base #{1 2 3}) (:selection placed)))
    (is (= (e/document preview) (e/document placed)))
    (doseq [id [1 2 3]]
      (is (= (v/translate (get-in base [:nodes id :pos]) delta)
             (get-in (e/document placed) [:nodes id :pos]))))
    (is (= (get-in base [:nodes 9]) (get-in (e/document placed) [:nodes 9])))
    (is (= (assoc-in base [:nodes 2 :pos] end) (e/document free)))
    (is (= (e/document free) (e/document early)))
    (is (= base (e/document (e/undo placed))))))

(deftest dragging-a-selection-uses-the-current-option-key
  (let [initial (e/select-molecule (e/create ethanol) [:nodes 1] false)
        start [0 0] end [21 35]
        moving (-> initial (e/pointer-down start {}) (e/pointer-move end {}))
        copying (e/refresh-modifiers moving {:alt true})
        early (-> initial (e/pointer-down start {:alt true}) (e/pointer-up end {:alt true}))
        late (e/pointer-up copying end {:alt true})
        released (e/pointer-up copying end {})]
    (is (= (e/document early) (e/document late)))
    (is (= 2 (count (m/components (e/document late)))))
    (is (= (:selection early) (:selection late)))
    (is (every? (m/all-items (e/document late)) (:selection late)))
    (is (empty? (filter (m/all-items ethanol) (:selection late))))
    (is (= (:nodes ethanol) (select-keys (:nodes (e/document late)) (keys (:nodes ethanol)))))
    (is (= (:bonds ethanol) (select-keys (:bonds (e/document late)) (keys (:bonds ethanol)))))
    (is (= (e/document moving) (e/document (e/refresh-modifiers copying {})) (e/document released)))
    (is (= [ethanol] (get-in late [:history :past])))
    (is (= ethanol (e/document (e/cancel copying)) (e/document (e/undo late))))))

(deftest moving-an-atom-selection-can-start-on-an-internal-bond
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [16 0]} 3 {:pos [24 14]}
                                       4 {:pos [75 0]} 5 {:pos [91 0]}})
                 (m/connect 1 2) (m/connect 2 3) (m/connect 4 5))
        picked (-> (e/create base) (e/pointer-down [-7 -7] {}) (e/pointer-up [31 22] {}))
        start (e/pointer-down picked [8 0] {})
        preview (e/pointer-move start [8 22] {})
        placed (e/pointer-up preview [8 22] {})]
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (:selection picked) (:selection placed)))
    (is (= [[0 22] [16 22] [24 36] [75 0] [91 0]]
           (mapv #(get-in (e/document placed) [:nodes % :pos]) (range 1 6))))
    (is (= base (e/document (e/cancel preview)) (e/document (e/undo placed))))
    (is (= 1 (count (get-in placed [:history :past]))))))

(deftest selecting-and-deleting-molecules-preserves-the-neighbouring-artwork
  (let [base (-> ethanol (assoc-in [:nodes 6] {:pos [70 0]})
                 (assoc-in [:nodes 7] {:pos [84 0] :elem :O}) (m/connect 6 7))
        initial (assoc (e/create base) :tool :bond)
        molecule (e/select-molecule initial [:bonds 4] false)
        combined (e/select-molecule molecule [:bonds 8] true)
        pointed (assoc molecule :hover [:bonds 8])
        deleted (e/delete-items pointed)
        hover-only (e/delete-items (assoc initial :hover [:bonds 8]))
        held (e/pointer-down molecule [0 0] {})]
    (is (= :select (:tool molecule)))
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (:selection molecule)))
    (is (= #{1 2 3 6 7} (m/selection-nodes base (:selection combined))))
    (is (= base (e/document combined)))
    (is (empty? (get-in combined [:history :past])))
    (is (= #{6 7} (set (keys (:nodes (e/document deleted))))))
    (is (= #{8} (set (keys (:bonds (e/document deleted))))))
    (is (= base (e/document (e/undo deleted))))
    (is (= (dissoc (:nodes base) 6) (:nodes (e/document hover-only))))
    (is (nil? (get-in (e/document hover-only) [:bonds 8])))
    (is (= held (e/delete-items held)))))

(deftest cut-applies-only-after-a-successful-current-clipboard-write
  (let [base (e/create ethanol)
        selected (assoc base :selection (m/all-items ethanol))
        pending (e/begin-cut selected)
        request (:cut-request pending)
        cut (e/finish-cut pending request true "Selection cut")
        denied (e/finish-cut pending request false "Clipboard denied")
        moved (e/commit pending (m/transform-selection ethanol (:selection pending) #(v/translate % [10 0])))
        guarded (e/finish-cut moved request true "Selection cut")
        deselected (e/finish-cut (assoc pending :selection #{}) request true "Selection cut")]
    (is (= base (e/begin-cut base)))
    (is (= pending (e/begin-cut pending)))
    (is (= ethanol (e/document pending) (e/document denied) (e/document deselected)))
    (is (= ethanol (e/document (e/undo cut))))
    (is (empty? (m/all-items (e/document cut))))
    (is (= (e/document moved) (e/document guarded)))
    (is (every? #(nil? (:cut-request %)) [cut denied guarded deselected]))
    (is (= "Clipboard denied" (:message denied)))
    (is (= "Selection copied. The drawing or selection changed before the cut." (:message guarded) (:message deselected)))))

(deftest keyboard-nudges-use-drawing-points-and-one-undo-step
  (let [unrelated {:kind :text :text "Reference" :pos [95 80]}
        drawing (-> ethanol
                    (assoc-in [:nodes 3 :label-pos] [24 3])
                    (assoc :objects {11 {:kind :arrow :from [34 10] :to [62 10] :control [48 5]}
                                     12 {:kind :text :text "MeOH" :pos [42 2]}
                                     13 unrelated}))
        [base _ group] (m/group-items drawing (disj (m/all-items drawing) [:objects 13]))
        initial (assoc (e/create base) :selection #{[:groups group]})
        preview (-> initial
                    (e/nudge "ArrowRight" [1 0] false)
                    (e/nudge "ArrowRight" [1 0] true)
                    (e/nudge "ArrowRight" [10 0] true))
        moved (e/document preview)
        committed (e/finish-nudge preview)]
    (is (empty? (get-in preview [:history :past])))
    (is (= base (get-in preview [:history :present])))
    (is (= [12 0] (get-in moved [:nodes 1 :pos])))
    (is (= [36 3] (get-in moved [:nodes 3 :label-pos])))
    (is (= {:kind :arrow :from [46 10] :to [74 10] :control [60 5]} (get-in moved [:objects 11])))
    (is (= [54 2] (get-in moved [:objects 12 :pos])))
    (is (= unrelated (get-in moved [:objects 13])))
    (is (= (:style base) (:style moved)))
    (is (= (:bonds base) (:bonds moved)))
    (is (= moved (e/document committed) (e/document (e/redo (e/undo committed)))))
    (is (= [base] (get-in committed [:history :past])))
    (is (= base (e/document (e/undo committed)) (e/document (e/cancel preview))))
    (is (= (e/document preview)
           (e/document (-> initial (assoc-in [:view :zoom] 7)
                           (e/nudge "ArrowRight" [1 0] false)
                           (e/nudge "ArrowRight" [1 0] true)
                           (e/nudge "ArrowRight" [10 0] true)))))))

(deftest a-cancelled-nudge-ignores-autorepeat-until-the-next-press
  (let [initial (assoc (e/create ethanol) :selection #{[:nodes 1]})
        active (e/nudge initial "ArrowUp" [0 -1] false)
        cancelled (e/cancel active)
        changed-key (e/nudge active "ArrowLeft" [-1 0] false)
        second (e/finish-nudge changed-key)]
    (is (= ethanol (e/document cancelled)))
    (is (= (:selection initial) (:selection cancelled)))
    (is (= cancelled (e/nudge cancelled "ArrowUp" [0 -1] true)))
    (is (= changed-key (e/nudge changed-key "ArrowUp" [0 -1] true)))
    (is (= [-1 -1] (get-in (e/document second) [:nodes 1 :pos])))
    (is (= [0 -1] (get-in (e/document (e/undo second)) [:nodes 1 :pos])))
    (is (= ethanol (e/document (e/undo (e/undo second)))))
    (is (not (e/nudge-ready? (e/create ethanol))))
    (is (not (e/nudge-ready? (assoc initial :tool :template))))))

(deftest drawing-and-joining
  (let [state (-> (e/create m/blank) (assoc :tool :bond)
                  (e/pointer-down [0 0] {}) (e/pointer-up [14 0] {}))
        doc (e/document state)]
    (is (= 2 (count (:nodes doc))))
    (is (= 1 (count (:bonds doc))))
    (is (= 1 (count (get-in state [:history :past])))))
  (let [doc (:document (construction/ring m/blank {:at [0 0] :size 6 :alternating? true}))
        bond-id (first (keys (:bonds doc)))
        fused (:document (construction/ring doc {:bond bond-id :size 6}))]
    (is (= 6 (count (:nodes doc))))
    (is (= 3 (count (filter #(= 2 (:order %)) (vals (:bonds doc))))))
    (is (= 10 (count (:nodes fused))))
    (is (= 11 (count (:bonds fused))))))

(deftest join-anchor-accepts-a-molecule-grouped-with-its-attached-caption
  (let [caption [:objects 6]
        target [:nodes 3]
        annotated (assoc-in ethanol caption {:kind :text :pos [0 30] :text "Chemical Formula: C2H6O"
                                             :analysis-basis {:atoms #{1 2 3}}})
        [grouped selection] (m/group-items annotated #{target caption})
        fixed (assoc-in grouped (conj caption :analysis-basis :page-fixed?) true)]
    (is (= 3 (e/movable-join-anchor grouped selection target)))
    (is (nil? (e/movable-join-anchor fixed selection target)))))

(deftest click-and-shortcuts-add-visible-heteroatom-bonds
  (doseq [[elem label hydrogens] [[:O "OH" 1] [:N "NH2" 2]]]
    (let [length (:bond-length m/reference-style)
          base (assoc m/blank :nodes {1 {:pos [(- length) 0]} 2 {:pos [0 0] :elem elem :label label
                                                               :hydrogen-count hydrogens}}
                      :bonds {3 {:nodes #{1 2}}})
          props {:order 1 :display :solid}
          state (assoc (e/create base) :tool :bond :hover [:nodes 2])
          click (-> state (e/pointer-down [0 0] {:alt true}) (e/pointer-up [0 0] {:alt true}))
          key-0 (e/sprout-bond state 2)
          key-1 (e/bond-shortcut state props)
          drawn (e/document click)
          [[left top] [_ bottom]] (:box (drawing/label-layout base 2))
          [x y] (get-in drawn [:nodes 4 :pos])]
      (is (= [:nodes 2] (e/hit base [(+ left 0.5) (/ (+ top bottom) 2)] 0.1)))
      (is (= drawn (e/document key-0) (e/document key-1)))
      (is (< (abs (- (mod (v/angle [x y]) 360) 60)) 1e-8)
          "a new bond leaves a horizontal incoming bond at 120 degrees")
      (is (= (dec hydrogens) (m/hydrogens drawn 2)))
      (is (= #{2 4} (get-in drawn [:bonds 5 :nodes])))
      (is (= base (e/document (e/undo click))))
      (is (= [0 0] (get-in drawn [:nodes 2 :pos])))
      (doseq [angle (range -150 180 30)
              :let [end (v/rotate-degrees [length 0] angle)
                    dragged (-> state (e/pointer-down [0 0] {}) (e/pointer-up end {}))
                    [a b] (drawing/visible-bond-axis (e/document dragged) 2 4)]]
        (is (and a b (>= (v/distance a b) (- (* 0.55 length) 1e-6))))))))

(deftest a-stereo-brush-click-reverses-an-existing-wedge
  (doseq [[display opposite] [[:wedge :wedge-end] [:hash :hash-end] [:hollow :hollow-end]]]
    (let [base (-> m/blank (assoc :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}}) (m/connect 1 2))
          properties {:order 1 :display display}
          click #(-> % (e/pointer-down [7 0] {}) (e/pointer-up [7 0] {}))
          state (assoc (e/create base) :tool :bond :bond-properties properties)
          applied (click state)
          flipped (click applied)
          undone (-> flipped e/undo (e/refresh-modifiers {}))
          redone (-> undone e/redo (e/refresh-modifiers {}))
          repointed (e/pointer-move undone [8 0] {})]
      (is (= display (get-in (e/document applied) [:bonds 3 :display])))
      (is (= opposite (get-in (e/document flipped) [:bonds 3 :display])))
      (is (= (:nodes base) (:nodes (e/document flipped))))
      (is (= (e/document applied) (e/document (click flipped)) (e/document undone)))
      (is (= (e/document flipped) (e/document redone)))
      (is (nil? (e/bond-hover-preview undone)))
      (is (nil? (e/bond-hover-preview redone)))
      (is (= (e/document flipped) (:document (e/bond-hover-preview repointed))))
      (is (= (e/document flipped) (e/document (click undone))))
      (let [shortcut (e/bond-shortcut (assoc flipped :hover [:bonds 3]) properties)]
        (is (= (e/document applied) (e/document shortcut)))))))

(deftest a-directional-brush-previews-the-closer-end-before-a-click
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [18 0]}})
                 (m/connect 2 1))
        target (fn [display document] (assoc (e/create document) :tool :bond
                                             :bond-properties {:order 1 :display display}))
        hover (fn [state point] (e/bond-hover-preview (e/pointer-move state point {})))
        click (fn [state point] (-> state (e/pointer-down point {}) (e/pointer-up point {})))
        display #(get-in % [:bonds 3 :display])]
    (doseq [[start end] [[:wedge :wedge-end] [:hash :hash-end] [:hollow :hollow-end] [:dative :dative-end]]
            [point expected] [[[13 0] start] [[8.5 0] start] [[5 0] end]]]
      (let [state (target start base)
            preview (hover state point)
            applied (click state point)
            reversed (if (= expected start) end start)
            aimed (e/pointer-move (e/create base) point {})
            shortcut (e/bond-shortcut aimed {:order 1 :display start})
            reverse-shortcut (e/bond-shortcut aimed {:order 1 :display end})
            left (e/pointer-move applied [30 20] {})
            keyboard (e/bond-shortcut applied {:order 1 :display reversed})
            swept (-> applied (e/pointer-move point {}) (e/pointer-down point {})
                      (e/pointer-move [30 20] {}) (e/pointer-up [30 20] {}))]
        (is (= 3 (:bond preview)))
        (is (= expected (display (:document preview)) (display (e/document applied)) (display (e/document shortcut))))
        (is (= reversed (display (e/document reverse-shortcut))))
        (is (= base (e/document state) (e/document (e/undo applied))))
        (is (nil? (hover applied point)))
        (is (nil? (hover keyboard point)))
        (is (nil? (e/bond-hover-preview swept)))
        (is (= reversed
               (display (:document (hover left point)))
               (display (e/document keyboard))
               (display (e/document (click applied point)))))))
    (let [edited (e/document (click (target :wedge base) [5 0]))
          hollow (target :hollow edited)]
      (is (= 1 (m/wedged-atom (get-in (e/document (click hollow [13 0])) [:bonds 3]))))
      (is (= :wedge-end (display (e/document (click (target :wedge-end base) [13 0]))))))))

(deftest drawing-bonds-snaps-at-the-same-screen-distance-at-different-zooms
  (let [base (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [48 0]}})]
    (doseq [zoom [0.5 2.5 10]]
      (let [initial (-> (e/create base) (assoc :tool :bond :selection #{[:nodes 2]}) (assoc-in [:view :zoom] zoom))
            start (e/pointer-down initial [0 0] {})
            near [48 (/ 8 zoom)]
            outside [48 (/ 12 zoom)]
            free (e/pointer-move start outside {})
            attached (e/pointer-move free near {})
            committed (e/pointer-up attached near {})]
        (is (= 3 (count (:nodes (e/document free)))))
        (is (nil? (get-in free [:gesture :connect-to])))
        (is (= 2 (get-in attached [:gesture :connect-to])))
        (is (= (:nodes base) (:nodes (e/document attached))))
        (is (= #{1 2} (get-in (e/document attached) [:bonds 3 :nodes])))
        (is (= (e/document attached) (e/document committed)))
        (is (= (:selection initial) (:selection (e/cancel attached))))
        (is (= base (e/document (e/cancel attached)) (e/document (e/undo committed))))))))

(deftest attachments-respect-foreground-ink-and-exposed-labels
  (let [panel (fn [from to] (assoc (shapes/from-corners :rectangle from to) :filled? true))
        labelled (assoc m/blank :nodes {1 {:pos [0 0]}
                                       2 {:pos [45 0] :elem :O :label "OH" :hydrogen-count 1
                                          :label-alignment :left}})
        [[left top] [right bottom]] (:box (drawing/label-layout labelled 2))
        covered (assoc labelled :objects {3 (panel [(- left 1) (- top 1)] [46 (+ bottom 1)])})
        start (-> covered e/create (assoc :tool :bond) (e/pointer-down [0 0] {}))
        exposed-label [(- right 0.25) (/ (+ top bottom) 2)]]
    (is (> (first exposed-label) 46))
    (is (nil? (get-in (e/pointer-move start [45 0] {}) [:gesture :connect-to])))
    (is (= 2 (get-in (e/pointer-move start exposed-label {}) [:gesture :connect-to])))
    (is (nil? (e/ring-target (e/create covered) [45 0])))
    (let [charge (e/arm-annotation (e/create covered) :circle-plus)]
      (is (nil? (:hover (e/pointer-move charge [45 0] {}))))
      (is (= covered (e/document (e/pointer-down charge [45 0] {}))))
      (is (= [:nodes 2] (:hover (e/pointer-move charge exposed-label {}))))
      (is (= 1 (get-in (e/document (e/pointer-down charge exposed-label {})) [:nodes 2 :charge]))))
    (let [two (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [45 0]}}
                     :objects {3 (panel [44 -3] [46 3])})
          join (fn [doc] (e/preview-join doc #{[:nodes 1]} 1 [43.5 0] 2.5 nil nil nil))]
      (is (nil? (join two)))
      (is (= 2 (:target (join (assoc-in two [:objects 3 :layer] -1))))))
    (let [bonded (-> (assoc m/blank :nodes {1 {:pos [24 0]} 2 {:pos [60 0]}})
                     (m/connect 1 2)
                     (assoc :objects {4 (panel [41 -3] [44 3])}))]
      (is (nil? (e/ring-target (e/create bonded) [42 0])))
      (is (= [:bonds 3] (e/ring-target (e/create (assoc-in bonded [:objects 4 :layer] -1)) [42 0]))))))

(deftest artwork-between-a-lone-pair-and-arrow-blocks-mark-picking
  (let [doc (assoc m/blank :nodes {1 {:pos [0 0] :elem :O}})
        marked (-> (e/create doc) (e/arm-annotation :lone-pair)
                   (e/pointer-down [0 0] {}) (e/pointer-up [0 0] {}) e/document)
        {[x y :as point] :pos} (first (drawing/atom-symbols marked 1))
        panel (assoc (shapes/from-corners :rectangle [(- x 4) (- y 4)] [(+ x 4) (+ y 4)])
                     :filled? true)
        arrow {:kind :arrow :from [(- x 20) y] :to [(+ x 20) y] :arrow-type :normal}
        covered (assoc marked :objects {2 panel 3 arrow})
        backdrop (assoc-in covered [:objects 2 :layer] -1)
        hover (fn [form] (e/hover-symbol (e/pointer-move (e/create form) point {})))]
    (is (= :lone-pair (:symbol (hover marked)) (:symbol (hover backdrop))))
    (is (= [:objects 3] (e/hit covered point 4)))
    (is (nil? (hover covered)))
    (let [erased (-> (e/create covered) e/arm-eraser (e/pointer-down point {})
                     (e/pointer-up point {}) e/document)]
      (is (= (:chemical-symbols (get-in marked [:nodes 1])) (:chemical-symbols (get-in erased [:nodes 1]))))
      (is (= {2 panel} (:objects erased))))))

(deftest a-curved-arrow-can-start-on-a-lone-pair-next-to-a-shaft
  (let [marked (assoc-in m/blank [:nodes 1]
                         {:pos [0 0] :elem :O :chemical-symbols [{:symbol :lone-pair :pair-id 1 :offset [16 0]}]})
        {[x y :as pair] :pos} (first (drawing/atom-symbols marked 1))
        arrow {:kind :arrow :from [(- x 12) (+ y 2)] :to [(+ x 12) (+ y 2)]}
        doc (assoc-in marked [:objects 2] arrow)
        curve (e/arm-arrow (e/create doc) :normal :circular)
        shaft [(+ x 4) (+ y 2)]]
    (is (= [:nodes 1] (e/target curve pair)))
    (is (= :arrow (get-in (e/pointer-down curve pair {}) [:gesture :mode])))
    (is (= [:objects 2] (e/target curve shaft)))
    (is (= :move (get-in (e/pointer-down curve shaft {}) [:gesture :mode])))))

(deftest parallel-orientation-picks-visible-bond-ink
  (let [panel (assoc (shapes/from-corners :rectangle [23 -6] [25 6]) :filled? true)
        base (-> (assoc m/blank :nodes {1 {:pos [-45 0]} 2 {:pos [-28 2]}
                                       3 {:pos [24 -18]} 4 {:pos [24 18]}})
                 (m/connect 1 2) (m/connect 3 4) (assoc-in [:objects 7] panel))
        start (fn [doc] (-> (e/create doc) (assoc-in [:view :zoom] 2.5)
                            (e/begin-bond-alignment 5) (e/set-alignment-mode :parallel)))
        draft (fn [doc point] (:alignment (e/pointer-move (start doc) point {})))
        near [26.5 0]
        shown [24 12]
        backdrop (assoc-in base [:objects 7 :layer] -1)
        neighbour (-> base (assoc-in [:nodes 8] {:pos [29 -18]})
                      (assoc-in [:nodes 9] {:pos [29 18]}) (m/connect 8 9))]
    (is (= 6 (selection/bond-at base near 4)))
    (is (nil? (:target (draft base [24 0]))))
    (is (nil? (:preview (draft base near))))
    (is (= base (e/document (e/pointer-down (start base) near {}))))
    (is (= [:bonds 6] (:target (draft base shown)) (:target (draft backdrop near))))
    (is (= [:bonds 10] (:target (draft neighbour near))))))

(deftest a-snapped-bond-drag-does-not-duplicate-an-existing-neighbour
  (let [length (get-in m/blank [:style :bond-length])
        neighbour (v/rotate-degrees [length 0] 17)
        beyond (v/scale neighbour 2.4)
        document (-> m/blank (assoc :nodes {1 {:pos [0 0]} 2 {:pos neighbour}}) (m/connect 1 2))
        initial (assoc (e/create document) :tool :bond)
        start (e/pointer-down initial [0 0] {})
        normal (e/pointer-move start beyond {})
        free (e/refresh-modifiers normal {:alt true})
        resnapped (e/refresh-modifiers free {})]
    (is (= document (e/document normal) (e/document resnapped)))
    (is (= beyond (get-in (e/document free) [:nodes 4 :pos])))
    (is (= (:history initial) (:history (e/pointer-up resnapped beyond {}))))))

(deftest a-snapped-bond-preview-reuses-only-the-same-proposed-bond
  (let [bonded (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [-14.4 0]}})
                   (m/connect 2 1))
        at [56 -1]
        colour "#435F8D"]
    (doseq [base [m/blank bonded]]
      (let [start (-> (e/create base) (assoc :tool :bond) (e/pointer-down [0 0] {}))
            preview (e/pointer-move start [50 1] {})
            steady (e/pointer-move preview at {})
            angled (e/pointer-move steady [0 56] {})
            coloured (e/pointer-move (assoc steady :drawing-colour colour) at {})
            finished (e/pointer-up steady at {})
            free (e/pointer-up steady at {:alt true})]
        (is (= (inc (count (:bonds base))) (count (:bonds (e/document preview)))))
        (is (identical? (e/document preview) (e/document steady)))
        (is (not= (e/document steady) (e/document angled)))
        (is (some #(= colour (get-in % [:style :color])) (vals (:bonds (e/document coloured)))))
        (is (= (e/document steady) (e/document finished)))
        (is (some #(= at (:pos %)) (vals (:nodes (e/document free)))))
        (is (= base (e/document (e/undo finished)) (e/document (e/undo free))))))))

(deftest a-chain-drag-onto-an-atom-uses-both-fixed-endpoints
  (let [position [46 17]
        base (-> (assoc m/blank :nodes {1 {:pos [0 0] :elem :O :label "OH" :hydrogen-count 1}
                                       2 {:pos position :elem :N :label "NH2" :hydrogen-count 2}
                                       3 {:pos [-14 0]} 4 {:pos [60 17]}})
                 (m/connect 3 1) (m/connect 2 4))
        state (assoc (e/create base) :tool :chain)
        start (e/pointer-down state [0 0] {})
        preview (e/pointer-move start position {})
        flipped (e/refresh-modifiers preview {:shift true})
        committed (e/pointer-up preview position {})
        drawing (e/document committed)
        lengths (for [[id bond] (:bonds drawing) :when (not (get-in base [:bonds id]))]
                  (apply v/distance (map #(get-in drawing [:nodes % :pos]) (m/ends bond))))]
    (is (= 2 (get-in preview [:gesture :connect-to]) (get-in flipped [:gesture :connect-to])))
    (is (= 7 (count (:nodes drawing))))
    (is (= 6 (count (:bonds drawing))))
    (is (= position (get-in drawing [:nodes 2 :pos])))
    (is (= 0 (m/hydrogens drawing 1)))
    (is (= 1 (m/hydrogens drawing 2)))
    (is (= 7 (count (m/component drawing 1))))
    (is (every? #(< (abs (- % (first lengths))) 1e-8) lengths))
    (is (not= (get-in drawing [:nodes 7 :pos]) (get-in (e/document flipped) [:nodes 7 :pos])))
    (is (= base (e/document (e/cancel preview)) (e/document (e/undo committed))))))

(deftest a-snapped-chain-preview-reuses-unchanged-geometry
  (let [start (-> (e/create m/blank) (assoc :tool :chain) (e/pointer-down [0 0] {}))
        preview (e/pointer-move start [44 0] {})
        unchanged (e/pointer-move preview [45 0.5] {})
        flipped (e/pointer-move unchanged [45 0.5] {:shift true})
        continued (e/pointer-move flipped [70 1] {})
        committed (e/pointer-up continued [70 1] {})]
    (is (= 4 (count (:bonds (e/document preview)))))
    (is (identical? (e/document preview) (e/document unchanged)))
    (is (not= (e/document unchanged) (e/document flipped)))
    (is (= 6 (count (:bonds (e/document continued)))))
    (is (= (e/document continued) (e/document committed)))
    (is (= m/blank (e/document (e/undo committed))))))

(deftest editing-status-is-a-boolean-even-during-a-drawing-preview
  (let [initial (assoc (e/create ethanol) :tool :chain)
        preview (-> initial (e/pointer-down [110 100] {}) (e/pointer-move [160 100] {}))]
    (is (false? (e/editing? initial)))
    (is (some? (get-in preview [:gesture :preview])))
    (is (true? (e/editing? preview)))
    (is (false? (e/editing? (e/cancel preview))))))

(deftest number-keys-arm-the-tool-and-change-an-existing-bond
  (let [state (e/create ethanol)
        properties {:order 2 :display :solid}
        armed (e/bond-shortcut state properties)
        id (first (sort (keys (:bonds ethanol))))
        [a b] (m/ends (get-in ethanol [:bonds id]))
        midpoint (v/scale (v/translate (get-in ethanol [:nodes a :pos]) (get-in ethanol [:nodes b :pos])) 0.5)
        drawn (-> armed (e/pointer-down midpoint {}) (e/pointer-up midpoint {}))]
    (is (= :bond (:tool armed)))
    (is (= properties (:bond-properties armed)))
    (is (= (:nodes ethanol) (:nodes (e/document drawn))))
    (is (= 2 (get-in (e/document drawn) [:bonds id :order])))))

(deftest a-whole-ring-can-preview-a-shared-atom-with-another-ring
  (let [left (construction/ring m/blank {:at [95 80] :size 5 :angle 180})
        right (construction/ring (:document left) {:at [165 80] :size 6})
        base (:document right)
        from (first (:atoms left))
        to (first (:atoms right))
        initial (assoc (e/create base) :selection (:selection left))
        held (e/pointer-down initial [95 80] {})
        preview (e/pointer-move held [164 81] {})
        joined (e/pointer-up preview [164 81] {})
        result (e/document joined)
        untouched (e/refresh-modifiers preview {:align true})]
    (is (= to (get-in preview [:gesture :join-preview :target])))
    (is (= "Release to join atoms · Alt for free placement" (e/join-status preview)))
    (is (= 11 (count (:nodes (e/document untouched)))))
    (is (= 10 (count (:nodes result))))
    (is (= 11 (count (:bonds result))))
    (is (= 4 (m/bond-order result to)))
    (is (= [165 80] (get-in result [:nodes to :pos])))
    (is (not (contains? (:nodes result) from)))
    (is (every? (fn [id] (= [70 0] (v/displacement (get-in base [:nodes id :pos])
                                                     (get-in result [:nodes id :pos]))))
                (rest (:atoms left))))
    (is (= (select-keys (:nodes base) (:atoms right)) (select-keys (:nodes result) (:atoms right))))
    (is (= result (e/document preview)))
    (is (e/selection-frame preview))
    (is (empty? (get-in preview [:history :past])))
    (is (= base (e/document (e/cancel preview)) (e/document (e/undo joined))))
    (is (= result (e/document (e/redo (e/undo joined)))))
    (is (= 1 (count (get-in joined [:history :past]))))))

(deftest a-grab-on-printed-hydrogen-follows-the-pointer-to-the-intended-atom
  (let [source [54 80]
        destination [155 110]
        fragment (-> (assoc m/blank :nodes {1 {:pos [39.6 80]}
                                           2 {:pos source :elem :O :hydrogen-count 1 :label-alignment :left}})
                     (m/connect 1 2))
        [{:keys [pos scale box]}] (drawing/label-glyphs fragment 2 #{72})
        grip (v/translate pos (v/scale (v/box-center (apply into box)) scale))
        projected (v/translate source (v/displacement grip destination))
        base (-> fragment
                 (assoc-in [:nodes 4] {:pos destination :elem :O})
                 (assoc-in [:nodes 5] {:pos projected :elem :F}))
        initial (assoc (e/create base) :selection (m/molecular-items base #{1 2}))
        held (e/pointer-down initial grip {})
        preview (e/pointer-move held destination {})]
    (is (> (* (get-in initial [:view :zoom]) (v/distance grip source)) 8))
    (is (= 4 (get-in preview [:gesture :join-preview :target])))
    (is (nil? (get-in preview [:gesture :join-preview :error])))
    (is (= base (e/document (e/cancel preview))))))

(deftest a-drop-replaces-even-a-saturated-target-label
  (let [base (-> (assoc m/blank :nodes {1 {:elem :O :pos [0 0]} 2 {:elem :F :pos [25 0]} 3 {:pos [55 0]}})
                 (m/connect 2 3))
        held (e/pointer-down (e/create base) [0 0] {})
        preview (e/pointer-move held [25 0] {})
        released (e/pointer-up preview [25 0] {})
        result (e/document released)]
    (is (= 2 (get-in preview [:gesture :join-preview :target])))
    (is (= result (e/document preview)))
    (is (= #{1 3} (set (keys (:nodes result)))))
    (is (= {:elem :O :pos [25 0]} (select-keys (get-in result [:nodes 1]) [:elem :pos])))
    (is (= #{3} (m/neighbours result 1)))
    (is (= base (e/document (e/undo released))))))

(deftest a-drop-keeps-the-host-bonds-and-takes-the-dragged-label
  (doseq [[source target order] [[{} {:elem :O} 2]
                                 [{:elem :N :hydrogen-count 2} {:elem :O} 2]
                                 [{} {:elem :N} 3]
                                 [{} {:label "R"} 1]
                                 [{:elem :N} {} 2]]]
    (let [base (-> (assoc m/blank :nodes {1 (assoc source :pos [40 80]) 2 {:pos [40 116]}
                                          3 (assoc target :pos [200 80]) 4 {:pos [236 80]}})
                   (m/connect 1 2) (m/connect 3 4 {:order order}))
          held (e/pointer-down (e/create base) [40 80] {})
          preview (e/pointer-move held [200 80] {})
          released (e/pointer-up preview [200 80] {})
          result (e/document released)]
      (is (= 1 (get-in preview [:gesture :join-preview :vertex])))
      (is (= result (e/document preview)))
      (is (= #{2 4} (m/neighbours result 1)))
      (is (= (:elem source :C) (get-in result [:nodes 1 :elem] :C)))
      (is (nil? (get-in result [:nodes 1 :label])))
      (is (= order (:order (first (m/incident-bonds result 4)))))
      (is (= [200 80] (get-in result [:nodes 1 :pos])))
      (is (= base (e/document (e/undo released)))))))

(deftest sharing-a-ring-vertex-with-a-chain-tip-bisects-the-exterior-angle
  (doseq [size (range 3 9)
          angle [0 37 150]]
    (let [{chain :atoms chain-doc :document} (construction/chain m/blank {:at [80 80] :bonds 3 :angle angle})
          {ring :atoms base :document} (construction/ring chain-doc {:at [240 80] :size size :angle 25})
          [tip neighbour] chain
          [site next-site] ring
          expected (+ 90 (/ 180 size))]
      (doseq [[from to] [[site tip] [tip site]]]
        (let [{joined :document :keys [vertex]} (templates/fit-atom-join base from to)
              position #(get-in joined [:nodes % :pos])
              direction #(v/angle (v/displacement (position vertex) (position %)))]
          (is (= (get-in base [:nodes to :pos]) (position vertex)))
          (is (= #{neighbour next-site (peek ring)} (m/neighbours joined vertex)))
          (doseq [adjacent [next-site (peek ring)]]
            (let [actual (abs (v/signed-angle (- (direction adjacent) (direction neighbour))))]
              (is (< (abs (- actual expected)) 1e-6) (str size "-ring, " from " onto " to)))))))))

(deftest a-drop-can-share-an-internal-alkene-carbon
  (let [base (-> (assoc m/blank :nodes {1 {:pos [40 80]} 2 {:pos [40 116]}
                                        3 {:pos [200 80]} 4 {:pos [236 80]} 5 {:pos [182 111]}})
                 (m/connect 1 2) (m/connect 3 4 {:order 2}) (m/connect 3 5))
        result (-> (e/create base) (e/pointer-down [40 80] {}) (e/pointer-move [200 80] {})
                   (e/pointer-up [200 80] {}) e/document)]
    (is (= #{2 4 5} (m/neighbours result 3)))
    (is (= 4 (m/bond-order result 3)))
    (is (= (select-keys (:nodes base) [3 4 5]) (select-keys (:nodes result) [3 4 5])))))

(deftest clearing-a-condensed-label-keeps-the-external-bonds
  (let [base (-> (assoc m/blank :nodes {1 {:pos [40 80]} 2 {:pos [76 80]} 3 {:pos [94 111]}})
                 (m/connect 1 2) (m/connect 2 3))
        [condensed id] (e/condense-selection base #{[:nodes 2]} "Link" 2)
        cleared (e/delete-items (assoc (e/create condensed) :hover [:nodes id]))
        result (e/document cleared)]
    (is (= 2 (count (get-in condensed [:nodes id :abbreviation :ports]))))
    (is (m/skeletal-carbon? (get-in result [:nodes id])))
    (is (= #{1 3} (m/neighbours result id)))
    (is (every? #(nil? (m/bond-port % id)) (m/incident-bonds result id)))
    (is (= condensed (e/document (e/undo cleared))))))

(deftest a-bonded-tip-can-be-dropped-onto-an-isolated-label
  (let [base (-> (assoc m/blank :nodes {1 {:pos [40 80]} 2 {:pos [40 116]} 3 {:elem :Cl :pos [200 80]}})
                 (m/connect 1 2))
        result (-> (e/create base) (e/pointer-down [40 80] {}) (e/pointer-move [200 80] {})
                   (e/pointer-up [200 80] {}) e/document)]
    (is (= #{1 2} (set (keys (:nodes result)))))
    (is (= [200 80] (get-in result [:nodes 1 :pos])))
    (is (= [200 116] (get-in result [:nodes 2 :pos])))))

(deftest hover-delete-clears-a-visible-label-then-erases-the-node
  (doseq [node [{:elem :O} {:elem :N :isotope 15 :charge 1 :hydrogen-count 3}
                {:label "R"} {:label-visibility :show} {:mol-alias "Me"}
                {:label "OMe" :label-runs [{:text "OMe"}]}]]
    (let [base (-> (assoc m/blank :nodes {1 (assoc node :pos [20 40]) 2 {:pos [56 40]} 3 {:pos [74 71]}})
                   (m/connect 1 2) (m/connect 2 3))
          before (assoc (e/create base) :hover [:nodes 1])
          cleared (e/delete-items before)
          after (e/delete-items cleared)
          doc (e/document cleared)]
      (is (m/skeletal-carbon? (get-in doc [:nodes 1])))
      (is (empty? (drawing/atom-runs doc 1)))
      (is (= (:bonds base) (:bonds doc)))
      (is (= #{2 3} (set (keys (:nodes (e/document after))))))
      (is (= doc (e/document (e/undo after))))
      (is (= base (e/document (e/undo cleared))))
      (is (= (e/document after) (e/document (e/delete-items (assoc before :selection #{[:nodes 1]}))))))))

(deftest a-primary-amine-fits-a-skeletal-vertex-and-preserves-its-substituent
  (let [base (-> (assoc m/blank :nodes {1 {:pos [54 120]}
                                        2 {:pos [85 138] :elem :N :hydrogen-count 2}
                                        3 {:pos [210 220]} 4 {:pos [241 238]}
                                        5 {:pos [272 220]} 6 {:pos [303 238]}})
                 (m/connect 1 2) (m/connect 3 4) (m/connect 4 5) (m/connect 5 6))
        position #(get-in %1 [:nodes %2 :pos])
        length (v/distance (position base 2) (position base 1))
        initial (e/create base)
        held (e/pointer-down initial (position base 2) {})
        vertex (position base 4)
        midpoint (v/scale (v/translate vertex (position base 5)) 0.5)
        preview (e/pointer-move held vertex {})
        result (e/pointer-up preview vertex {})
        edited (e/document result)]
    (is (nil? (get-in (e/pointer-move held midpoint {}) [:gesture :join-preview])))
    (is (nil? (get-in (e/refresh-modifiers preview {:alt true}) [:gesture :join-preview])))
    (is (= 2 (get-in preview [:gesture :join-preview :vertex])))
    (is (= edited (e/document preview)))
    (is (= base (e/document (e/cancel preview)) (e/document (e/undo result))))
    (is (= edited (e/document (e/redo (e/undo result)))))
    (is (= #{1 2 3 5 6} (set (keys (:nodes edited)))))
    (is (= #{1 3 5} (m/neighbours edited 2)))
    (is (zero? (m/hydrogens edited 2)))
    (is (= (set (keys (:bonds base))) (set (keys (:bonds edited)))))
    (is (= 1 (count (m/components edited))))
    (is (= 1 (count (get-in result [:history :past]))))
    (is (= vertex (position edited 2)))
    (is (= (select-keys (:nodes base) [3 5 6]) (select-keys (:nodes edited) [3 5 6])))
    (is (< (abs (- length (v/distance (position edited 2) (position edited 1)))) 1e-6))
    (doseq [neighbour [3 5]]
      (let [incoming (v/angle (v/displacement vertex (position edited 1)))
            outgoing (v/angle (v/displacement vertex (position edited neighbour)))]
        (is (< (abs (- 120 (abs (v/signed-angle (- incoming outgoing))))) 0.5))))))

(deftest terminal-join-respects-the-locked-alkene-side
  (let [rise (* 10 (js/Math.sqrt 3))
        before [30 rise]
        opposite [30 (- rise)]
        base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [20 0]}
                                        3 {:pos [-10 (- rise)] :elem :Cl}
                                        4 {:pos before :elem :F} 5 {:pos opposite :elem :F}})
                 (m/connect 1 2 {:order 2}) (m/connect 1 3) (m/connect 2 4))
        down (e/pointer-down (e/create base) before {})
        preview (e/pointer-move down opposite {})
        free (e/refresh-modifiers preview {:alt true})
        placed (e/pointer-up preview opposite {})
        position (get-in (e/document placed) [:nodes 4 :pos])]
    (is (nil? (get-in preview [:gesture :join-preview])))
    (is (< 0 (second position)))
    (is (< (abs (- 20 (v/distance position [20 0]))) 1e-8))
    (is (= (keys (:nodes base)) (keys (:nodes (e/document placed)))))
    (is (= opposite (get-in (e/document free) [:nodes 4 :pos])))
    (is (= base (e/document (e/undo placed))))
    (let [crossed (assoc-in base [:bonds 6 :display] :wavy)
          other (update base :bonds dissoc 7)]
      (is (nil? (arrange/rotation-limits crossed 2 4 30)))
      (is (nil? (arrange/rotation-limits other 2 4 30))))))

(deftest live-modifiers-switch-between-joining-aligning-and-free-placement
  (let [base (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [25 1]}})
        aim [24 1]
        drag (-> (e/create base) (e/pointer-down [0 0] {}) (e/pointer-move aim {}))
        free (e/refresh-modifiers drag {:alt true})
        aligned (e/refresh-modifiers drag {:align true})
        constrained (e/refresh-modifiers drag {:shift true})
        placed (e/pointer-up free aim {:alt true})
        early (-> (e/create base) (e/pointer-down [0 0] {:alt true}) (e/pointer-up aim {:alt true}))
        join-restored (e/refresh-modifiers free {})
        horizontal (-> (assoc-in base [:nodes 2 :pos] [25 0]) e/create
                       (e/pointer-down [0 0] {}) (e/pointer-move aim {:shift true}))]
    (is (= 2 (get-in drag [:gesture :join-preview :target]) (get-in horizontal [:gesture :join-preview :target])))
    (is (= (e/document drag) (e/document join-restored)))
    (is (= [24 1] (get-in (e/document free) [:nodes 1 :pos])))
    (is (= [25 1] (get-in (e/document aligned) [:nodes 1 :pos])))
    (is (= [24 0] (get-in (e/document constrained) [:nodes 1 :pos])))
    (is (= [0 1] (mapv :axis (get-in aligned [:gesture :guides]))))
    (is (every? #(nil? (get-in % [:gesture :join-preview])) [free aligned constrained]))
    (is (every? #(empty? (get-in % [:history :past])) [drag free aligned constrained join-restored]))
    (is (= 2 (count (:nodes (e/document placed)))))
    (is (= (e/document placed) (e/document early)))
    (is (= 1 (count (get-in placed [:history :past]))))
    (is (= base (e/document (e/undo placed))))))

(deftest a-free-ring-appears-at-its-preview-and-fuses-onto-the-targeted-bond
  (let [initial (assoc (e/create m/blank) :tool :ring)
        centre [45 45]
        hovered (e/pointer-move initial centre {})
        points (:points (e/ring-preview hovered))
        placed (-> hovered (e/pointer-down centre {}) (e/pointer-up centre {}))
        doc (e/document placed)
        [a b] (take 2 points)
        midpoint (v/scale (v/translate a b) 0.5)
        fuse-aim (v/translate midpoint (v/displacement centre midpoint))
        fused (-> placed (e/pointer-down midpoint {}) (e/pointer-up fuse-aim {}))]
    (is (< (v/distance centre (v/scale (reduce v/translate points) (/ 1 6))) 1e-8))
    (is (= (set points) (into #{} (map :pos) (vals (:nodes doc)))))
    (is (= 10 (count (:nodes (e/document fused)))))
    (is (= 11 (count (:bonds (e/document fused)))))
    (is (= doc (e/document (e/undo fused))))))

(deftest a-ring-hover-reuses-the-layout-while-its-target-and-settings-match
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0]}})
                 (m/connect 1 2))
        state (e/arm-ring (e/create base) 6 false)
        aim [7.2 0]
        revision (atom 0)]
    (with-redefs [raster-ink/revision #(deref revision)]
      (let [hover (e/pointer-move state aim {})
            first-layout (e/ring-preview hover)
            same-layout (e/ring-preview (e/pointer-move hover [7.8 0] {}))
            alternating (e/ring-preview (e/pointer-move hover aim {:shift true}))
            pentagon (e/ring-preview (e/arm-ring hover 5 false))
            restored (e/ring-preview hover)]
        (is (= 6 (count (:points first-layout))))
        (is (identical? first-layout same-layout))
        (is (seq (:double-strokes alternating)))
        (is (= 5 (count (:points pentagon))))
        (is (= first-layout restored))
        (swap! revision inc)
        (let [refreshed (e/ring-preview hover)]
          (is (= restored refreshed))
          (is (not (identical? restored refreshed))))
        (let [draft (-> hover (e/pointer-down aim {}) (e/pointer-move [7.2 18] {}))
              unchanged (e/pointer-move draft [7.8 18] {})]
          (is (identical? (e/document draft) (e/document unchanged)))
          (swap! revision inc)
          (let [refreshed (e/pointer-move unchanged [7.8 18] {})]
            (is (not (identical? (e/document unchanged) (e/document refreshed))))
            (is (= (e/document unchanged) (e/document refreshed)))))))))

(deftest an-element-brush-targets-a-single-atom-or-adds-one-at-the-click
  (let [initial (assoc (e/create ethanol) :tool :element :element-tool :N
                       :selection (m/all-items ethanol))
        atom (get-in ethanol [:nodes 1 :pos])
        preview (e/pointer-down initial atom {})
        replaced (e/pointer-up preview atom {})
        blank [90 90]
        added (-> replaced (e/pointer-down blank {}) (e/pointer-up blank {}))]
    (is (identical? (:history initial) (:history preview)))
    (is (= :N (get-in (e/document preview) [:nodes 1 :elem])))
    (is (= :N (get-in (e/document replaced) [:nodes 1 :elem])))
    (is (= (dissoc (:nodes ethanol) 1) (dissoc (:nodes (e/document replaced)) 1)))
    (is (= {:pos blank :elem :N} (get-in (e/document added) [:nodes (m/next-id ethanol)])))
    (is (= (e/document replaced) (e/document (e/undo added))))))

(deftest an-element-sweep-uses-the-whole-segment-at-fit-scale
  (let [initial (-> (e/create ethanol)
                    (assoc :tool :element :element-tool :N)
                    (assoc-in [:view :zoom] 0.2))
        from [-18 0] to [42 0]
        preview (-> initial (e/pointer-down from {}) (e/pointer-move to {}))
        edited (e/pointer-up preview to {})
        empty-sweep (-> initial (e/pointer-down [0 90] {}) (e/pointer-up [30 90] {}))
        elements (fn [state] (mapv #(get-in (e/document state) [:nodes % :elem] :C) [1 2 3]))]
    (is (= [:N :C :N] (elements preview) (elements edited)))
    (is (identical? (:history initial) (:history preview)))
    (is (= ethanol (e/document (e/cancel-gesture preview)) (e/document (e/undo edited))))
    (is (identical? (:history initial) (:history empty-sweep)))
    (is (= (:bonds ethanol) (:bonds (e/document edited))))
    (is (= 3 (count (:nodes (e/document edited)))))))

(deftest a-second-finger-cancels-an-active-element-sweep
  (let [initial (assoc (e/create ethanol) :tool :element :element-tool :N :selection #{[:nodes 2]})
        painted (-> initial (touch/press 1 [29 50] {}) (touch/move 1 [116 50] {}))
        navigation (touch/press painted 2 [145 90] {})
        finished (-> navigation (touch/release 1 [116 50] {}) (touch/release 2 [145 90] {}))]
    (is (= :N (get-in (e/document painted) [:nodes 1 :elem])))
    (is (= :navigate (get-in navigation [:touch :mode])))
    (is (= ethanol (e/document navigation) (e/document finished)))
    (is (= (:selection initial) (:selection finished)))
    (is (identical? (:history initial) (:history finished)))))

(deftest an-element-sweep-keeps-condensed-linker-attachments
  (let [chain (-> m/blank
                  (assoc :nodes {1 {:pos [0 0]} 2 {:pos [14 0]} 3 {:pos [28 0]} 4 {:pos [42 0]}})
                  (m/connect 1 2) (m/connect 2 3) (m/connect 3 4))
        [base id] (e/condense-selection chain #{[:nodes 2] [:nodes 3]} "Link" nil)
        initial (assoc (e/create base) :tool :element :element-tool :N)
        from [-14 0] to [58 0]
        preview (-> initial (e/pointer-down from {}) (e/pointer-move to {}))
        result (e/document (e/pointer-up preview to {}))]
    (is (= #{id} (get-in preview [:gesture :blocked])))
    (is (= [:N :N] (mapv #(get-in result [:nodes % :elem]) [1 4])))
    (is (= (get-in base [:nodes id :abbreviation]) (get-in result [:nodes id :abbreviation])))
    (is (= (:bonds base) (:bonds result)))))

(deftest text-edits-the-pointed-atom-or-opens-a-caption
  (let [initial (assoc (e/create ethanol) :tool :text :selection (m/all-items ethanol))
        atom (get-in ethanol [:nodes 1 :pos])
        opened (e/pointer-down initial atom {})
        edited (-> opened (e/change-atom-field :label "15N") e/apply-atom-edit)
        caption (e/pointer-down edited [60 55] {})
        overlaid (e/pointer-down initial atom {:alt true})]
    (is (= 1 (get-in opened [:atom-edit :id])))
    (is (= :text (:tool edited)))
    (is (= [:N 15] ((juxt :elem :isotope) (get-in (e/document edited) [:nodes 1]))))
    (is (= #{[:nodes 1]} (:selection edited)))
    (is (= (:bonds ethanol) (:bonds (e/document edited))))
    (is (= ethanol (e/document (e/undo edited))))
    (is (= [60 55] (get-in caption [:text-edit :caption :pos])))
    (is (= atom (get-in overlaid [:text-edit :caption :pos])))))

(deftest text-conditions-preview-with-clearance-and-commit-with-their-reaction-role
  (let [step {:reactants [[1]] :products [[2]] :arrows [3] :id 5}
        base (assoc m/blank :nodes {1 {:pos [150 10]} 2 {:pos [10 10]}}
                     :objects {3 {:kind :arrow :from [135 10] :to [25 10]}}
                     :schemes {4 [step]})
        start (assoc (e/create base) :tool :text)
        opened (e/pointer-down start [80 10] {})
        preview (e/change-caption-text opened "Heat")
        id (get-in preview [:text-edit :id])
        on-side (fn [document side] (get-in document [:schemes 4 0 side]))
        box (fn [document id] (drawing/bounds document [] [id]))
        placed (e/apply-caption preview)
        placed-document (e/document placed)
        extra (-> placed (e/pointer-down [80 10] {}) (e/change-caption-text "NH₄Cl"))
        new-id (get-in extra [:text-edit :id])
        below (e/change-condition-side extra :below)
        below-document (e/document (e/apply-caption below))
        free (e/pointer-down start [80 10] {:alt true})
        ambiguous (update-in base [:schemes 4] conj (assoc step :id 6))]
    (is (= base (e/document preview)) "Draft text is painted only by the inline editor")
    (is (= base (e/document (e/cancel preview))))
    (is (= base (e/document (e/undo placed))))
    (is (= [{:object id}] (on-side placed-document :above)))
    (is (< (peek (box placed-document id)) 5))
    (is (= placed-document (e/document extra)))
    (is (< (peek (box (e/document (e/apply-caption extra)) new-id)) (second (box placed-document id))))
    (is (= placed-document (e/document below)))
    (is (= (box placed-document id) (box below-document id)))
    (is (> (second (box below-document new-id)) 15))
    (is (= [{:object id}] (on-side below-document :above)))
    (is (= [{:object new-id}] (on-side below-document :below)))
    (is (nil? (get-in free [:text-edit :condition])))
    (is (nil? (e/condition-target ambiguous [:objects 3])))))

(deftest straight-and-curved-arrows-constrain-the-actual-endpoint
  (doseq [shape [nil :circular]]
    (let [base (assoc m/blank :nodes {1 {:pos [5 5]}})
          aim [70 36]
          initial (e/arm-arrow (e/create base) :normal shape)
          armed (e/pointer-down initial [20 20] {})
          drag (e/pointer-move armed aim {})
          snapped (v/displacement [20 20] (get-in (e/document drag) [:objects 2 :to]))
          free (e/refresh-modifiers drag {:align true})
          preview (e/refresh-modifiers drag {:shift true})
          finished (e/pointer-up preview aim {:shift true})]
      (is (< (abs (+ 15 (v/angle snapped))) 1e-9))
      (is (< (abs (- (v/distance [20 20] aim) (v/len snapped))) 1e-9))
      (is (= aim (get-in (e/document free) [:objects 2 :to])))
      (is (= base (e/document (e/refresh-modifiers armed {:shift true}))))
      (is (= [70 20] (get-in (e/document preview) [:objects 2 :to])))
      (is (= (e/document preview) (e/document finished)))
      (is (= (:nodes base) (:nodes (e/document finished))))
      (is (= (e/document drag) (e/document (e/refresh-modifiers preview {}))))
      (is (= (some? shape) (boolean (get-in (e/document finished) [:objects 2 :arc]))))
      (is (= base (e/document (e/cancel preview)) (e/document (e/undo finished)))))))

(deftest a-curve-can-be-drawn-and-dragged-across-its-chord
  (let [initial (-> (e/create m/blank) (e/arm-arrow :normal :circular) (assoc :curve-bend -20))
        placed (-> initial (e/pointer-down [20 40] {}) (e/pointer-up [80 40] {}))
        bend-point (fn [state] (:point (last (arrows/handles (get-in (e/document state) [:objects 1])))))
        bend (bend-point placed)
        reshaped (-> placed (e/pointer-down bend {}) (e/pointer-up [50 57] {}))]
    (is (= #{[:objects 1]} (:selection placed)))
    (is (< (second bend) 40 (second (bend-point reshaped))))
    (is (= (e/document placed) (e/document (e/undo reshaped))))))

(deftest a-bezier-fishhook-snaps-with-clearance-and-keeps-its-head
  (let [donor [24 0] acceptor [6 -3.5]
        initial (-> (e/create ethanol) (e/arm-arrow :fishhook :circular) (assoc :curve-bend 32))
        preview (-> initial (e/pointer-down donor {:alt true}) (e/pointer-move acceptor {:alt true}))
        placed (e/pointer-up preview acceptor {:alt true})
        arrow (get-in (e/document placed) [:objects 6])]
    (is (= [donor acceptor] (get-in preview [:gesture :curve-contacts])))
    (is (= :half-left (arrows/head-shape arrow)))
    (is (= 1 (count (:beziers arrow))))
    (is (> (v/distance donor (:from arrow)) 1.6))
    (is (> (v/distance acceptor (:to arrow)) 1.6))
    (is (= ethanol (e/document (e/undo placed))))))

(deftest a-crowded-mechanism-arrow-can-recover-without-an-extra-edit
  (let [from [30 40] to [35 40] clear [55 30]
        base (assoc m/blank :nodes {1 {:pos from :elem :O} 2 {:pos to :elem :O}})
        selected #{[:nodes 1]}
        initial (-> (e/create base) (e/arm-arrow :normal :circular)
                    (assoc :curve-bend 0 :selection selected))
        blocked (-> initial (e/pointer-down from {}) (e/pointer-move to {}))
        released (e/pointer-up blocked to {})
        recovered (e/pointer-move blocked clear {})
        placed (e/pointer-up recovered clear {})]
    (is (= [from to] (get-in blocked [:gesture :curve-contacts])))
    (is (some? (get-in blocked [:gesture :curve-error])))
    (is (= (:history initial) (:history released)))
    (is (= selected (:selection released)))
    (is (nil? (get-in recovered [:gesture :curve-error])))
    (is (= {:from {:item [:nodes 1]}} (get-in (e/document placed) [:objects 3 :anchors])))
    (is (= clear (get-in (e/document placed) [:objects 3 :to])))
    (is (= [base] (get-in placed [:history :past])))))

(deftest an-attached-curve-tries-other-clear-bends-before-blocking
  (let [from [20 50] to [100 50]
        base (assoc m/blank :nodes {1 {:pos from :elem :O} 2 {:pos to :elem :O}})
        draw (fn [doc bend]
               (-> (e/create doc) (e/arm-arrow :normal :circular)
                   (assoc :curve-bend bend)
                   (e/pointer-down from {}) (e/pointer-move to {})))
        arrow (fn [state id] (get-in (e/document state) [:objects id]))
        preferred (arrow (draw base 28) 3)
        opposite (arrow (draw base -28) 3)
        panel (fn [curve]
                (let [mid (:point (last (arrows/handles curve)))]
                  (assoc (shapes/from-corners :rectangle (v/translate mid [-2 -2]) (v/translate mid [2 2]))
                         :filled? true)))
        foreground (assoc-in base [:objects 3] (panel preferred))
        background (assoc-in foreground [:objects 3 :layer] -1)
        both-sides (assoc-in foreground [:objects 4] (panel opposite))
        blocked-doc (assoc-in base [:objects 3]
                              (assoc (shapes/from-corners :rectangle [54 -15] [66 116]) :filled? true))
        rerouted (draw foreground 28)
        adjusted (arrow (draw both-sides 28) 5)
        blocked (draw blocked-doc 28)]
    (is (= preferred (arrow (draw background 28) 4)))
    (is (= "foreground artwork" (get-in rerouted [:gesture :curve-rerouted-around])))
    (is (= opposite (arrow rerouted 4)))
    (is (= {:from {:item [:nodes 1]} :to {:item [:nodes 2]}} (:anchors opposite)))
    (is (and adjusted (not (#{preferred opposite} adjusted))))
    (is (= (:anchors preferred) (:anchors adjusted)))
    (is (empty? (drawing/foreground-artwork-contact both-sides (drawing/arrow-paint-regions both-sides adjusted))))
    (is (= #{[:objects 3]} (get-in blocked [:gesture :curve-obstacles])))
    (is (nil? (arrow blocked 5)))
    (is (= blocked-doc (e/document (e/pointer-up blocked to {}))))))

(deftest reversing-an-arrow-keeps-its-curve-and-moving-head
  (let [from [24 20] to [89 45]
        control [73 10]
        prototype {:kind :arrow :head :half-left :from from :to to}]
    (doseq [arrow [(assoc prototype :arc (arrows/arc-through from control to))
                   (assoc prototype :control control :control2 [85 9])
                   (-> prototype (assoc :control control) (arrows/editable-bezier true)
                       (assoc-in [:outer-controls :to] [86 37]))]
            :let [base (assoc-in m/blank [:objects 1] arrow)
                  initial (assoc (e/create base) :selection #{[:objects 1]})
                  reversed (e/reverse-arrow initial)
                  result (get-in (e/document reversed) [:objects 1])]]
      (is (= [to from :half-left] ((juxt :from :to :head) result)))
      (is (= #{[:objects 1]} (:selection reversed)))
      (is (= [base] (get-in reversed [:history :past])))
      (is (= base (e/document (e/undo reversed)) (e/document (e/reverse-arrow reversed))))
      (when (:outer-controls arrow)
        (is (= {:from [86 37] :to from} (:outer-controls result))))
      (doseq [t [0 0.17 0.5 0.82 1]]
        (is (< (v/distance (curves/point (arrows/path arrow) t)
                           (curves/point (arrows/path result) (- 1 t))) 1e-8))))))

(deftest arrow-handles-move-from-their-original-position
  (let [base (assoc m/blank :nodes {1 {:pos [5 5]}}
                    :objects {2 {:kind :arrow :from [20 20] :to [80 30] :arrow-type :normal}})
        initial (assoc (e/create base) :selection #{[:objects 2]})
        aim [94 39]
        drag (-> initial (e/pointer-down [79 31] {:alt true}) (e/pointer-move aim {:alt true}))
        preview (e/refresh-modifiers drag {:shift true})
        placed (e/pointer-up preview aim {:shift true})]
    (is (= [95 38] (get-in (e/document drag) [:objects 2 :to])))
    (is (= [95 30] (get-in (e/document placed) [:objects 2 :to])))
    (is (= (:nodes base) (:nodes (e/document placed))))
    (is (= base (e/document (e/cancel preview)) (e/document (e/undo placed))))))

(def linked-arrow-artwork
  (assoc m/blank
         :nodes {1 {:pos [15 80]} 2 {:pos [110 80]} 3 {:pos [210 80]}
                 4 {:pos [64 30] :elem :N} 5 {:pos [78 30]}}
         :bonds {6 {:nodes #{4 5} :ends [4 5]}}
         :objects {10 {:kind :arrow :from [40 80] :to [93 80]}
                   11 {:kind :arrow :from [133 80] :to [193 80]}
                   12 {:kind :text :text "MeOH, H₂O" :pos [63 56] :text-anchor "middle"}
                   13 {:kind :text :text "Workup" :pos [115 115]}}
         :schemes {20 [{:id 21 :arrows [10] :reactants [[1]] :products [[2]]
                        :above [{:object 12} {:atoms [4 5]}] :below [{:object 13}]}
                       {:id 22 :arrows [11] :reactants [[2]] :products [[3]] :below [{:object 13}]}]}))

(deftest reversing-a-linked-arrow-reverses-participants-and-atom-pairs
  (let [base (assoc-in linked-arrow-artwork [:schemes 20 0 :manual-map] [[1 2]])
        initial (assoc (e/create base) :selection #{[:objects 10]})
        reversed (e/reverse-arrow initial)
        result (e/document reversed)
        [step next] (get-in result [:schemes 20])]
    (is (= [[2]] (:reactants step)))
    (is (= [[1]] (:products step)))
    (is (= [[2 1]] (:manual-map step)))
    (is (= (get-in base [:schemes 20 1]) next))
    (is (= (select-keys (:objects base) [12 13]) (select-keys (:objects result) [12 13])))
    (is (= base (e/document (e/undo reversed))))
    (let [parallel (assoc-in base [:schemes 20 0 :arrows] [10 11])
          selected (assoc initial :history (:history (e/create parallel)))]
      (is (= parallel (e/document (e/reverse-arrow selected)))))))

(deftest dragged-and-nudged-arrows-carry-exclusive-conditions
  (let [base linked-arrow-artwork
        initial (e/create base)
        delta [12 7]
        armed (e/pointer-down initial [65 80] {})
        preview (e/pointer-move armed [77 87] {})
        committed (e/pointer-up preview [77 87] {})
        doc (e/document committed)
        selected (assoc initial :selection #{[:objects 10]})
        nudged (e/document (e/finish-nudge (e/nudge selected "ArrowRight" [1 0] false)))
        grouped (assoc base :groups {25 #{[:objects 12] [:objects 13]}})
        grouped-preview (-> (e/create grouped) (e/pointer-down [65 80] {}) (e/pointer-move [77 87] {}) e/document)]
    (is (= doc (e/document preview)))
    (is (= [52 87] (get-in doc [:objects 10 :from])))
    (is (= delta (v/displacement (get-in base [:objects 12 :pos]) (get-in doc [:objects 12 :pos]))))
    (is (= [76 37] (get-in doc [:nodes 4 :pos])))
    (is (= [90 37] (get-in doc [:nodes 5 :pos])))
    (is (= [64 56] (get-in nudged [:objects 12 :pos])))
    (is (= (:selection selected) (:selection committed)))
    (is (= (select-keys (:objects base) [11 13]) (select-keys (:objects doc) [11 13])))
    (is (= (get-in base [:objects 12]) (get-in grouped-preview [:objects 12])))
    (is (= (:schemes base) (:schemes doc)))
    (is (= base (e/document (e/cancel preview)) (e/document (e/undo committed))))))

(deftest arrow-endpoint-edits-preserve-condition-placement-and-honor-alt
  (let [base linked-arrow-artwork
        items #{[:objects 12] [:nodes 4] [:nodes 5]}
        [before-x before-y] (arrange/center (arrange/bounds base items))
        initial (assoc (e/create base) :selection #{[:objects 10]})
        shape (e/pointer-down initial [93 80] {})
        stretched (e/document (e/pointer-move shape [123 80] {}))
        [after-x after-y] (arrange/center (arrange/bounds stretched items))
        tilt (e/pointer-move shape [123 100] {})
        tilted (e/document tilt)
        free (e/document (e/refresh-modifiers tilt {:alt true}))
        placed (e/pointer-up tilt [123 100] {})
        bent (-> initial (e/pointer-down [66.5 80] {}) (e/pointer-move [66.5 65] {}) e/document)
        gap (fn [doc] (- (second (drawing/bounds doc [] [10])) (last (arrange/bounds doc items))))]
    (is (< (abs (- (/ (- before-x 40) 53) (/ (- after-x 40) 83))) 1e-8))
    (is (< (abs (- before-y after-y)) 1e-8))
    (is (= [123 100] (get-in tilted [:objects 10 :to]) (get-in free [:objects 10 :to])))
    (is (= (get-in base [:objects 12]) (get-in free [:objects 12])))
    (is (not= (get-in base [:objects 12 :pos]) (get-in tilted [:objects 12 :pos])))
    (is (= (get-in base [:objects 13]) (get-in tilted [:objects 13])))
    (is (= tilted (e/document placed)))
    (is (= base (e/document (e/undo placed))))
    (is (some? (get-in bent [:objects 10 :arc])))
    (is (< (get-in bent [:objects 12 :pos 1]) (get-in base [:objects 12 :pos 1])))
    (is (< (abs (- (gap base) (gap bent))) 1e-8))))

(deftest deleted-items-leave-the-selection
  (let [state (assoc (e/create ethanol) :selection #{[:nodes 2]} :hover [:bonds 4])
        result (e/commit state (m/delete-selection ethanol #{[:nodes 2]}))]
    (is (empty? (:selection result)))
    (is (nil? (:hover result)))))

(deftest panning-uses-screen-movement
  (let [state (-> (e/create ethanol)
                  (e/pointer-down [0 0] {:pan true :client [100 100]})
                  (e/pointer-move [10 10] {:client [125 125]})
                  (e/pointer-move [10 10] {:client [150 150]}))]
    (is (= -40 (get-in state [:view :x])))
    (is (= -40 (get-in state [:view :y])))
    (is (empty? (get-in state [:history :past])))))

(deftest panning-during-a-bond-drag-keeps-its-endpoint-on-the-pointer
  (let [initial (assoc (e/create m/blank) :tool :bond)
        free {:alt true}
        drawn (-> initial (e/pointer-down [100 100] free) (e/pointer-move [140 100] free))
        panned (-> drawn e/begin-drag-pan (e/pointer-move [170 70] free))
        resumed (e/release-space panned)
        placed (e/pointer-up panned [150 115] free)
        cancelled (e/cancel-gesture panned)]
    (is (= {:x -50 :y 10 :zoom 2.5} (:view panned) (:view resumed) (:view cancelled)))
    (is (= [140 100] (e/pointer-position panned) (e/pointer-position resumed)))
    (is (= (e/document drawn) (e/document panned) (e/document resumed) (e/document placed)))
    (is (= m/blank (e/document cancelled) (e/document (e/undo placed))))
    (is (identical? (:history initial) (:history panned) (:history cancelled)))
    (is (= {:x -60 :y -5 :zoom 2.5} (:view placed) (:view (e/undo placed))))
    (is (nil? (get-in resumed [:gesture :drag-pan])))
    (is (nil? (:gesture placed)))))

(deftest panning-to-reveal-an-anchored-ring-keeps-its-free-angle
  (let [base (-> (assoc m/blank :nodes {1 {:pos [95 50]} 2 {:pos [81 50]}})
                 (m/connect 1 2))
        state (-> (e/create base) (assoc :view {:x 0 :y 0 :zoom 1} :size [100 100])
                  (e/arm-ring 6 false))
        free {:alt true}
        aimed (-> state (e/pointer-down [95 50] free)
                  (assoc-in [:gesture :pointer-id] 1)
                  (e/pointer-move [98 40] free))
        panned (e/pan-drag-at-edge aimed [30 0])
        pointer (e/pointer-position panned)
        accepted (e/pointer-up panned pointer free)
        moved (e/pointer-move panned (v/translate pointer [-4 10]) free)]
    (is (pos? (first (e/drag-edge-direction aimed))))
    (is (> (first pointer) 98))
    (is (= [98 40] (:pointer-offset panned)))
    (is (= (e/document aimed) (e/document panned) (e/document accepted)))
    (is (not= (e/document panned) (e/document moved)))
    (is (= base (e/document (e/undo accepted))))))

(deftest only-a-single-drawing-touch-pans-at-the-edge
  (let [initial (-> (e/create m/blank)
                    (assoc :view {:x 0 :y 0 :zoom 1} :size [100 100])
                    e/arm-chain)
        pressed (touch/press initial 1 [15 50] {})
        dragged (touch/move pressed 1 [99 50] {})
        panned (e/pan-drag-at-edge dragged [60 0])
        committed (touch/release panned 1 [99 50] {})
        navigating (touch/press panned 2 [45 35] {})
        ended (-> navigating (touch/release 1 [99 50] {}) (touch/release 2 [45 35] {}))]
    (is (nil? (e/drag-edge-direction pressed)))
    (is (pos? (first (e/drag-edge-direction dragged))))
    (is (> (count (:bonds (e/document panned))) (count (:bonds (e/document dragged)))))
    (is (= (e/document panned) (e/document committed)))
    (is (= m/blank (e/document (e/undo committed))))
    (is (nil? (e/drag-edge-direction committed)))
    (is (= :navigate (get-in navigating [:touch :mode])))
    (is (nil? (e/drag-edge-direction navigating)))
    (is (= (:view panned) (:view navigating) (:view ended)))
    (is (= m/blank (e/document navigating) (e/document ended)))
    (is (identical? (:history initial) (:history ended)))))

(deftest fitted-view-centres-the-drawing-in-the-real-viewport
  (let [{:keys [x y zoom]} (e/fitted-view [10 20 610 1020] [900 740])]
    (is (= 0.66 zoom))
    (is (< (abs (- 310 (+ x (/ 900 (* 2 zoom))))) 1e-8))
    (is (< (abs (- 520 (+ y (/ 740 (* 2 zoom))))) 1e-8)))
  (is (pos? (:zoom (e/fitted-view [0 0 0 0] [30 30]))))
  (let [{:keys [zoom] :as view} (e/fitted-view [10 20 250 44] [280 36])]
    (is (< 0.5 zoom 0.6))
    (is (= [130 32] (e/view-point view [140 18])))))

(deftest fitting-beside-an-overlay-keeps-as-much-zoom-as-possible
  (let [bounds [0 0 150 135]
        size [280 93]
        regular (e/fitted-view bounds size)
        clear (e/fitted-views-beside-control bounds size regular [162 35])
        wide (e/fitted-views-beside-control bounds size regular [266 35])]
    (is (= (:zoom regular) (:zoom (first clear))))
    (is (< (:zoom (first wide)) (:zoom regular)))
    (is (every? #(<= 0 (:zoom %) (:zoom regular)) (concat clear wide)))
    (is (empty? (e/fitted-views-beside-control bounds size regular size)))))

(deftest framing-exact-spacing-respects-the-original-and-manual-views
  (let [base (-> (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [30 20]}
                                      3 {:pos [20 42]} 4 {:pos [30 42]}})
                 (m/connect 1 2) (m/connect 3 4))
        view {:x 0 :y 0 :zoom 1}
        initial (assoc (e/create base) :view view :size [100 80] :selection (m/all-items base))
        opened (e/begin-spacing-edit initial :y)
        wide-gap (e/preview-spacing-edit opened "150")
        resized (e/change-view wide-gap (:view wide-gap) [72 63] true)
        shrank-gap (e/preview-spacing-edit wide-gap "22")
        invalid (e/preview-spacing-edit wide-gap "-1")
        manual (update (:view wide-gap) :x + 6)
        panned (e/change-view wide-gap manual (:size wide-gap))
        edited (e/preview-spacing-edit panned "200")]
    (is (= view (:view opened) (:view shrank-gap) (:view invalid)))
    (is (< (get-in resized [:view :zoom]) (get-in wide-gap [:view :zoom]) (:zoom view)))
    (is (= view (:view (e/cancel wide-gap)) (:view (e/cancel resized))))
    (is (= manual (:view edited) (:view (e/cancel edited))))
    (is (= base (e/document (e/cancel wide-gap)) (e/document invalid)))
    (is (= (e/document wide-gap) (e/document (e/apply-transform-edit wide-gap))))))

(deftest framing-an-exact-transform-respects-resize-and-manual-navigation
  (let [base (-> (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [80 20]}})
                 (m/connect 1 2))
        view {:x 0 :y 0 :zoom 2}
        initial (assoc (e/create base) :view view :size [220 100] :selection (m/all-items base))
        opened (e/begin-transform-edit initial)
        preview (e/preview-transform-edit opened :x "450")
        resized (e/change-view preview (:view preview) [90 80] true)
        manual (update (:view preview) :y + 12)
        panned (e/change-view preview manual (:size preview))
        invalid (e/preview-transform-edit panned :x "")
        repaired (e/preview-transform-edit invalid :x "460")]
    (is (= view (:view opened)))
    (is (= (:zoom view) (get-in preview [:view :zoom])))
    (is (> (get-in preview [:view :x]) 350))
    (is (< (get-in resized [:view :zoom]) (:zoom view)))
    (is (= view (:view (e/cancel preview)) (:view (e/cancel resized))))
    (is (= manual (:view invalid) (:view repaired) (:view (e/cancel repaired))))
    (is (= base (e/document invalid) (e/document (e/cancel repaired))))
    (is (= (e/document preview) (e/document (e/apply-transform-edit preview))))))

(deftest changing-the-view-targets-the-artwork-now-under-the-pointer
  (let [doc (-> (assoc m/blank :nodes {1 {:pos [0 10]} 2 {:pos [20 10]}
                                      3 {:pos [60 10]} 4 {:pos [80 10]}})
                (m/connect 1 2) (m/connect 3 4))
        initial (assoc (e/create doc) :view {:x 0 :y 0 :zoom 2.5} :size [400 300])
        hovering (e/pointer-move initial [10 10] {})
        changed (e/change-view hovering {:x 60 :y 0 :zoom 2.5} (:size initial))
        anchor (e/pointer-position changed)
        zoomed (e/change-view changed (e/zoomed-view changed anchor 2) (:size changed))
        away (-> zoomed e/pointer-leave (e/change-view (:view initial) (:size initial)))]
    (is (= [:bonds 5] (:hover hovering)))
    (is (= [:bonds 6] (:hover changed) (:hover zoomed)))
    (is (= [70 10] anchor (:cursor zoomed)))
    (is (= (:pointer-offset hovering) (:pointer-offset changed) (:pointer-offset zoomed)))
    (is (= [80 60] (e/view-center away)))
    (is (every? nil? ((juxt :pointer-offset :cursor :hover) away)))
    (is (= (:history initial) (:history changed) (:history zoomed) (:history away)))))

(deftest releasing-a-pan-retargets-the-pointer-in-the-final-view
  (let [picked (-> (e/create ethanol)
                   (assoc :view {:x 0 :y 0 :zoom 2.5} :selection #{[:nodes 3]})
                   (e/pointer-move [6 0] {}))
        pan (e/pointer-down picked [6 0] {:pan true :client [100 100]})
        moved (e/pointer-move pan [14 8] {:client [120 120]})
        finished (e/pointer-up moved [6 0] {:client [120 120]})]
    (is (= [6 0] (:cursor finished)))
    (is (= [:bonds 4] (:hover picked) (:hover finished)))
    (is (= (:selection picked) (:selection finished)))
    (is (= (:history picked) (:history finished)))))

(deftest asynchronous-imports-wait-for-edits-and-keep-submission-order
  (let [first-token (js-obj)
        second-token (js-obj)
        position [180 60]
        fragment (assoc-in ethanol [:nodes 3 :elem] :N)
        base (assoc (e/create ethanol) :tool :bond)
        queued (-> base
                   (e/enqueue-import {:token first-token :pos position :cursor [180 60] :preview? true})
                   (e/enqueue-import {:token second-token :pos [240 60] :cursor [240 60]})
                   (e/receive-import second-token {:fragment fragment}))
        drawing (-> queued (e/pointer-down [80 70] {}) (e/pointer-move [96 70] {}))
        reading (e/receive-import drawing first-token {:fragment ethanol})
        completed (e/pointer-up reading [96 70] {})
        preview (e/place-ready-import completed)
        placed (e/place-template preview position)
        appended (e/place-ready-import placed)
        cancelled (e/cancel-imports queued)]
    (is (= queued (e/place-ready-import queued)))
    (is (= reading (e/place-ready-import reading)))
    (is (= 3 (count (:bonds (e/document completed)))))
    (is (e/import-placement? preview))
    (is (= preview (e/place-ready-import preview)))
    (is (= 5 (count (:bonds (e/document placed)))))
    (is (= 7 (count (:bonds (e/document appended)))))
    (is (empty? (:pending-imports appended)))
    (is (= (e/document placed) (e/document (e/undo appended))))
    (is (= cancelled (e/receive-import cancelled first-token {:fragment ethanol})))))

(deftest ordinary-paste-uses-the-last-confirmed-placement-until-the-pointer-moves
  (let [position [130 95]
        ready (e/arm-import (assoc (e/create m/blank) :cursor position) ethanol position)
        placed (e/place-template ready position)
        paste (fn [state point]
                (let [token (js-obj)]
                  (-> state
                      (e/enqueue-import {:token token :pos point :cursor point :paste? true})
                      (e/receive-import token {:fragment ethanol})
                      e/place-ready-import)))
        repeat (paste placed position)
        elsewhere (paste repeat [240 130])]
    (is (= position (get-in placed [:last-insert :pos])))
    (is (not (v/boxes-intersect? (arrange/bounds (e/document placed) (:selection placed))
                                (arrange/bounds (e/document repeat) (:selection repeat)))))
    (is (= [240 130] (get-in elsewhere [:last-insert :pos])))
    (is (= (e/document placed) (e/document (e/undo repeat))))))

(deftest reusable-template-placement
  (let [style (assoc m/reference-style :bond-length 20 :color "#21773F")
        template (templates/find-template :oxane-chair style)
        fragment (:fragment template)
        base (assoc m/blank :style style)
        active (-> (e/create base) (e/arm-template template))
        ghost (e/pointer-move active [70 75] {})
        dragged (-> ghost (e/pointer-down [70 75] {}) (e/pointer-move [70 90] {}))
        placed (e/pointer-up dragged [70 90] {})
        [expected selection] (templates/place base fragment [70 75] -90)]
    (is (< (abs (- 20 (m/median-bond-length fragment))) 1e-9))
    (is (= "#21773F" (get-in fragment [:style :color])))
    (is (= 3 (count (filter #(= :bold (:display %)) (vals (:bonds fragment))))))
    (is (= base (e/document ghost) (e/document (e/cancel dragged))))
    (is (= [70 75] (:template-point ghost)))
    (is (empty? (get-in dragged [:history :past])))
    (is (= expected (e/document dragged) (e/document placed)))
    (is (= selection (:selection placed)))
    (is (= :select (:tool placed)))
    (is (= 1 (count (get-in placed [:history :past]))))
    (is (= base (e/document (e/undo placed))))
    (is (= expected (e/document (e/redo (e/undo placed)))))))

(deftest imported-placement-keeps-history-and-source-style-until-commit
  (let [base ethanol
        fragment (-> ethanol
                     (update :style assoc :bond-length 20 :line-width 1.5 :font "Arial" :font-size 12)
                     (assoc-in [:bonds 4 :style] {:color "#21773F" :bond-spacing-abs 3.2})
                     (assoc-in [:objects 10] {:kind :text :pos [0 25] :text "Sample" :wrap-width 120
                                              :style {:line-spacing 18}
                                              :runs [{:text "Sam" :font "Arial" :size 16 :face 1}
                                                     {:text "ple" :size 8 :color "#E54438"}]})
                     (assoc-in [:objects 11] {:kind :arrow :arrow-type :equilibrium :from [50 0] :to [105 0]
                                              :shaft-spacing 4.5 :style {:line-width 2 :head-length 11.26}}))
        initial (assoc (e/create base) :selection #{[:nodes 1]})
        aim [65 55]
        preview (e/arm-import initial fragment aim)
        matched (e/toggle-import-style preview)
        styled (get-in matched [:template :fragment])
        candidate (e/rotate-template matched 15)
        placed (e/place-template candidate [100 100])
        inserted (e/document placed)
        [expected] (templates/place-import base styled aim 15)
        restored (e/disarm-template candidate)]
    (is (= base (e/document preview) (e/document matched) (e/document restored)))
    (is (= (:selection initial) (:selection restored)))
    (is (= :select (:tool restored)))
    (is (empty? (get-in restored [:history :past])))
    (is (= (:template preview) (dissoc (:template (e/toggle-import-style matched)) :matched?)))
    (is (< (abs (- (* (m/median-bond-length fragment) (/ (get-in base [:style :bond-length]) 20))
                  (m/median-bond-length styled))) 1e-9))
    (is (= (get-in base [:style :line-width]) (:line-width (drawing/style styled (get-in styled [:bonds 4])))))
    (is (nil? (:bond-spacing-abs (drawing/style styled (get-in styled [:bonds 4])))))
    (is (= "#21773F" (get-in styled [:bonds 4 :style :color])))
    (is (= [{:text "Sam" :font "Helvetica" :size (* 16 (/ 10 12)) :face 1}
            {:text "ple" :font "Helvetica" :size (* 8 (/ 10 12)) :color "#E54438"}]
           (get-in styled [:objects 10 :runs])))
    (is (= 100 (get-in styled [:objects 10 :wrap-width])))
    (is (= 15 (get-in styled [:objects 10 :style :line-spacing])))
    (let [ratio (/ (get-in base [:style :line-width]) 2)]
      (is (= (* 11.26 ratio) (get-in styled [:objects 11 :style :head-length])))
      (is (= (* 4.5 ratio) (get-in styled [:objects 11 :shaft-spacing]))))
    (is (= expected inserted))
    (is (= aim (get-in placed [:last-insert :pos])))
    (is (= 1 (count (get-in placed [:history :past]))))
    (is (= base (e/document (e/undo placed))))
    (is (= inserted (e/document (e/redo (e/undo placed)))))))

(deftest imported-molecules-snap-on-shift-and-can-still-place-freely
  (let [template (:fragment (templates/find-template :norbornane m/default-style))
        target (get-in ethanol [:nodes 1 :pos])
        active (e/arm-import (e/create ethanol) template [75 33])
        free (e/pointer-move active target {})
        snap (e/refresh-modifiers free {:shift true})
        bypass (e/refresh-modifiers snap {:shift true :alt true})
        pointed-drop (e/arm-import (e/create ethanol) template target {:client [110 120]})
        blank-drop (e/arm-import (e/create ethanol) template [75 33] {:client [75 33]})
        token (js-obj)
        delayed (-> (e/create ethanol)
                    (e/enqueue-import {:token token :pos target :preview? true :drop-modifiers {:shift true :alt true}})
                    (e/refresh-modifiers {:shift false :alt false})
                    (e/receive-import token {:fragment template})
                    e/place-ready-import)
        released (e/refresh-modifiers pointed-drop {})
        drop-bypass (e/refresh-modifiers released {:alt true})
        drop-return (e/refresh-modifiers drop-bypass {:alt false})
        resized (e/change-view drop-return (:view drop-return) [900 580])
        attached (e/place-template snap target)
        click (-> active (e/pointer-down target {:shift true}) (e/pointer-up target {:shift true}))
        collection (-> template (assoc-in [:objects 90] {:kind :text :text "Ring" :pos [0 22]}))
        artwork (-> (e/arm-import (e/create ethanol) collection target) (e/pointer-move target {:shift true}))]
    (is (nil? (:template-preview free)))
    (is (nil? (:template-preview bypass)))
    (is (nil? (:template-preview (e/pointer-move blank-drop target {}))))
    (is (nil? (:template-preview drop-bypass)))
    (is (= (get-in snap [:template-preview :document])
           (get-in pointed-drop [:template-preview :document])
           (get-in released [:template-preview :document])
           (get-in drop-return [:template-preview :document])
           (get-in resized [:template-preview :document])
           (get-in delayed [:template-preview :document])))
    (is (nil? (:template-preview artwork)))
    (is (some? (get-in snap [:template-preview :attachment])))
    (is (= ethanol (e/document snap)))
    (is (= (e/document attached) (e/document click)))
    (is (= 1 (count (m/components (e/document attached)))))
    (is (= 2 (count (m/components (e/document (e/place-template bypass target))))))
    (is (= ethanol (e/document (e/undo attached))))))

(deftest an-import-join-site-substitutes-hydrogen-and-respects-live-alt
  (let [source (assoc-in ethanol [:nodes 3 :hydrogen-count] 1)
        host (get-in ethanol [:nodes 1 :pos])
        away [85 65]
        initial (e/create ethanol)
        armed (e/choose-template-site (e/arm-import initial source away) [:nodes 3])
        miss (-> armed (e/pointer-down away {}) (e/pointer-up away {}))
        joined (-> armed (e/pointer-down host {}) (e/pointer-up host {}))
        drawing (e/document joined)
        oxygen (first (keep (fn [[id node]] (when (= 0 (:hydrogen-count node)) id)) (:nodes drawing)))
        place-freely (fn [start-modifiers]
                       (-> armed (e/pointer-down host start-modifiers)
                           (e/pointer-move away {:alt true}) (e/pointer-up away {:alt true}) e/document))]
    (is (= ethanol (e/document armed) (e/document miss)))
    (is (e/import-placement? miss))
    (is (= 2 (count (m/neighbours drawing oxygen))))
    (is (= (:selection joined) (m/all-items drawing)))
    (is (= ethanol (e/document (e/undo joined))))
    (is (= (place-freely {}) (place-freely {:alt true})))
    (is (= 2 (count (m/components (place-freely {})))))))

(deftest explicit-template-sites-prevent-accidental-free-placement
  (let [template (templates/find-template :decalin m/default-style)
        base (-> m/blank
                 (assoc :nodes {1 {:pos [70 55]} 2 {:pos [70 71]} 4 {:pos [170 50] :elem :O}})
                 (m/connect 1 2))
        aim [70 63]
        away [120 90]
        armed (-> (e/create base) (e/arm-template template) (e/choose-template-site [:bonds 20]))
        missing (e/pointer-move armed away {})
        click (-> missing (e/pointer-down away {}) (e/pointer-up away {}))
        wrong-kind (-> armed (e/pointer-down [170 50] {}) (e/pointer-up [170 50] {}))
        free (e/place-template missing away {:alt true})
        aborted-bypass (-> missing (e/pointer-down away {:alt true}) (e/pointer-up away {}))
        fused (-> missing (e/pointer-down away {}) (e/pointer-move aim {}) (e/pointer-up aim {}))
        shared (-> (e/create base) (e/arm-template template) e/toggle-template-sharing (e/pointer-move away {}))
        automatic (e/choose-template-site armed nil)]
    (is (not (e/template-free-placement? missing)))
    (is (not (e/template-free-placement? shared)))
    (is (e/template-free-placement? (e/refresh-modifiers missing {:alt true})))
    (doseq [blocked [click wrong-kind aborted-bypass (e/place-template missing away) (e/place-template shared away)]]
      (is (= base (e/document blocked)))
      (is (empty? (get-in blocked [:history :past])))
      (is (= :template (:tool blocked))))
    (is (re-find #"destination bond" (:message wrong-kind)))
    (is (= 3 (count (m/components (e/document free)))))
    (is (= 2 (count (m/components (e/document fused)))))
    (is (= 11 (count (:bonds (e/document fused)))))
    (is (= base (e/document (e/undo free)) (e/document (e/undo fused))))
    (is (e/template-free-placement? automatic))
    (is (= (e/document free) (e/document (e/place-template automatic away))))))

(deftest template-snap-previews-the-connection-and-commits-once
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [25 65] :elem :C} 2 {:pos [40 65] :elem :O}})
                 (m/connect 1 2))
        template (-> (templates/find-template :oxane-chair (assoc m/default-style :bond-length 18))
                     (update :fragment (fn [fragment]
                                         (-> (m/style-items fragment (m/all-items fragment) {:color "#21773F"})
                                             cdxml/write cdxml/read))))
        active (e/arm-template (e/create base) template)
        aim [40 65]
        hovered (e/pointer-move active aim {})
        preview (get-in hovered [:template-preview :document])
        drag (-> active (e/pointer-down [90 36] {}) (e/pointer-move aim {}))
        attached (e/pointer-up drag aim {})
        keyboard (e/place-template hovered aim)
        rotated (e/rotate-template hovered 30)
        free (-> active (e/pointer-down [90 36] {:alt true}) (e/pointer-up aim {:alt true}))
        written (assoc-in base [:nodes 2 :hydrogen-count] 1)
        substituted (-> (e/arm-template (e/create written) template)
                        (e/pointer-move aim {}))
        [blocked other] (m/add-atom base [47 55])
        blocked (m/connect blocked 2 other)
        blocked-state (-> (e/arm-template (e/create blocked) template)
                          (e/pointer-down aim {}) (e/pointer-up aim {}))
        bond (get-in hovered [:template-preview :attachment])
        anchor (first (disj (get-in preview [:bonds bond :nodes]) 2))
        reopened (cdxml/read (cdxml/write preview))]
    (is (= base (e/document hovered) (e/document (e/cancel drag))))
    (is (= preview (e/document attached) (e/document keyboard)))
    (is (not= preview (get-in rotated [:template-preview :document])))
    (is (= 1 (count (m/components preview))))
    (is (= 2 (count (m/components (e/document free)))))
    (is (contains? (:selection attached) [:bonds bond]))
    (is (< (abs (- (get-in base [:style :bond-length]) (v/distance aim (get-in preview [:nodes anchor :pos])))) 1e-8))
    (is (= "#21773f" (get-in template [:fragment :nodes 1 :style :color])
           (get-in preview [:nodes anchor :style :color]) (get-in reopened [:nodes anchor :style :color])))
    (is (seq (:cdx-imports preview)))
    (is (= (m/components preview) (m/components reopened)))
    (is (= (get-in preview [:bonds bond :nodes]) (get-in reopened [:bonds bond :nodes])))
    (is (= 1 (count (get-in attached [:history :past]))))
    (is (= base (e/document (e/undo attached))))
    (is (= preview (e/document (e/redo (e/undo attached)))))
    (is (= {2 1} (get-in substituted [:template-preview :replaced-hydrogens])))
    (is (= 0 (get-in (e/document (e/place-template substituted aim)) [:nodes 2 :hydrogen-count])))
    (is (= written (e/document (e/undo (e/place-template substituted aim)))))
    (is (= blocked (e/document blocked-state)))
    (is (re-find #"no room" (:message blocked-state)))))

(deftest template-fusion-previews-both-sides-and-reuses-the-host-edge
  (let [base (-> m/blank (assoc :nodes {1 {:pos [80 54]} 2 {:pos [80 74]}})
                 (m/connect 1 2 {:style {:color "#E54438"}}))
        template (assoc (templates/find-template :decalin m/default-style) :edge 20)
        active (e/arm-template (e/create base) template)
        aim [80 64]
        preview (e/pointer-move active aim {})
        flipped (e/rotate-template preview 15)
        drag (-> active (e/pointer-down aim {}) (e/pointer-move [102 64] {}))
        result (e/pointer-up drag [102 64] {})
        doc (e/document result)
        from-opposite-side (-> active (e/pointer-down [53 64] {}) (e/pointer-up aim {}))
        free (-> active (e/pointer-down [104 48] {:alt true}) (e/pointer-up aim {:alt true}))
        grouped-host (first (m/group-items base (m/all-items base)))
        fragment (:fragment template)
        grouped-template (first (m/group-items fragment (m/all-items fragment)))
        grouped (:document (templates/fuse grouped-host grouped-template 3 {:edge 20 :side :left}))]
    (is (= [:bonds 3] (get-in preview [:template-preview :target])))
    (is (not= (get-in preview [:template-preview :side]) (get-in flipped [:template-preview :side])))
    (is (= base (e/document preview) (e/document (e/cancel drag))))
    (is (= 10 (count (:nodes doc))))
    (is (= 11 (count (:bonds doc))))
    (is (= (get-in base [:bonds 3]) (get-in doc [:bonds 3])))
    (is (= (:nodes base) (select-keys (:nodes doc) [1 2])))
    (is (every? #(> (first (:pos %)) 80) (vals (dissoc (:nodes doc) 1 2))))
    (is (every? #(< (first (:pos %)) 80) (vals (dissoc (:nodes (e/document from-opposite-side)) 1 2))))
    (is (< (abs (- 20 (m/median-bond-length doc))) 1e-8))
    (is (= 8 (count (filter #(= :nodes (first %)) (:selection result)))))
    (is (= 2 (count (m/components (e/document free)))))
    (is (= 2 (count (:groups grouped))))
    (is (groups/valid? (:groups grouped) (m/all-items grouped)))
    (is (= 1 (count (get-in result [:history :past]))))
    (is (= base (e/document (e/undo result))))
    (is (= doc (e/document (e/redo (e/undo result)))))))


(deftest bridge-drag-click-and-keyboard-share-a-preview-and-one-undo-step
  (let [{:keys [document atoms]} (construction/ring m/blank {:at [50 65] :size 6})
        [a b] [(atoms 0) (atoms 3)]
        points (mapv #(get-in document [:nodes % :pos]) [a b])
        [from to] points
        initial (e/arm-bridge (e/create document))
        drag (e/pointer-down initial from {})
        preview (e/pointer-move drag to {})
        flipped (e/pointer-move preview to {:shift true})
        finished (e/pointer-up preview to {})
        picked (-> initial (e/pointer-down from {}) (e/pointer-up from {}) (e/pointer-move to {}))
        reviewed (-> picked (e/pointer-down to {}) (e/pointer-up to {}) e/pointer-leave)
        mirrored (e/bridge-option reviewed :bridge-flip? true)
        pinned (e/arm-bridge (assoc (e/create document) :selection #{[:nodes a] [:nodes b]}))
        switched (e/bridge-option pinned :bridge-element :O)
        oxygen (e/document (e/place-bridge switched))]
    (is (= document (e/document drag) (e/document (e/cancel-bridge preview)) (e/document pinned) (e/document reviewed)))
    (is (not (e/editing? initial)))
    (is (every? e/editing? [drag picked reviewed pinned]))
    (is (not (e/editing? finished)))
    (is (= :bridge (:tool finished) (:tool (e/place-bridge reviewed))))
    (is (not= (e/document preview) (e/document flipped)))
    (is (= [a b] (mapv (:bridge reviewed) [:start :end])))
    (is (= (e/document flipped) (e/document (e/place-bridge mirrored))))
    (is (= (e/document finished) (e/document (e/place-bridge picked)) (e/document (e/place-bridge reviewed))
           (e/document (e/place-bridge pinned))))
    (is (= (e/document finished) (e/document preview)))
    (is (empty? (get-in preview [:history :past])))
    (is (= 1 (count (get-in finished [:history :past]))))
    (is (= (m/all-items (e/document finished)) (:selection finished)))
    (is (= document (e/document (e/undo finished))))
    (is (= (e/document finished) (e/document (e/redo (e/undo finished)))))
    (is (= 1 (count (filter #(= :O (:elem %)) (vals (:nodes oxygen))))))))
