(ns molsketch-cljs.construction-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn near? [a b] (< (v/distance a b) 1e-8))

(deftest a-linear-cumulene-centre-remains-visible-after-native-export
  (let [length (:bond-length m/default-style)
        alkene (-> m/blank
                   (assoc :nodes {1 {:pos [0 0]} 2 {:pos [length 0]} 3 {:pos [(* 2 length) 0]}})
                   (m/connect 1 2 {:order 2})
                   (m/connect 2 3))
        save-cdx #(-> % chemdraw/write-binary cdx/read chemdraw/read)
        save-cdxml #(-> % cdxml/write cdxml/read)
        normal (fn [document] (apply str (map :text (drawing/atom-runs document 2))))]
    (doseq [base [alkene (save-cdx alkene) (save-cdxml alkene)]]
      (let [id (construction/edge-id base 2 3)
            allene (construction/change-bond base id {:order 2})]
        (is (= "" (normal base)))
        (is (= "" (normal (update-in allene [:nodes 3 :pos 1] + 3))))
        (is (= "middle" (:anchor (drawing/label-layout allene 2))))
        (is (= "C" (normal allene)))
        (doseq [reopened [(save-cdx allene) (save-cdxml allene)]]
          (is (= :show (get-in reopened [:nodes 2 :label-visibility])))
          (is (= "C" (get-in reopened [:nodes 2 :label])))
          (is (= "middle" (:anchor (drawing/label-layout reopened 2)))))))))

(deftest batch-bond-order-uses-each-atoms-final-valence
  (let [atoms (range 1 7)
        nodes (into {} (map (fn [id] [id {:pos (v/rotate-degrees [14.4 0] (* 60 id))
                                          :elem :C :hydrogen-count 1}]) atoms))
        ring (reduce (fn [document id]
                       (m/connect document id (inc (mod id 6)) {:order (if (odd? id) 1 2)}))
                     (assoc m/blank :nodes nodes) atoms)
        ids (sort (keys (:bonds ring)))
        aromatic (construction/change-bonds ring (set ids) {:order 1.5})]
    (is (= aromatic (construction/change-bonds ring (reverse ids) {:order 1.5})))
    (is (= (repeat 6 1.5) (map (comp :order (:bonds aromatic)) ids)))
    (is (= (repeat 6 3) (map #(m/bond-order aromatic %) atoms)))
    (is (= nodes (:nodes aromatic)))))

(deftest ring-drag-reuses-the-drawing-within-a-snap
  (let [base (-> (assoc m/blank :nodes {1 {:pos [30 30]} 2 {:pos [44.4 30]}})
                 (m/connect 1 2))
        started (-> (editor/create base)
                    (editor/arm-ring 6 true)
                    (editor/pointer-down [37.2 30] {}))
        above (editor/pointer-move started [37.2 14] {})
        still-above (editor/pointer-move above [38 12] {})
        below (editor/pointer-move still-above [37.2 46] {})
        smaller (editor/change-gesture-ring below 5 {})
        placed (editor/pointer-up smaller [37.2 48] {})]
    (is (= 6 (count (:bonds (editor/document above)))))
    (is (identical? (editor/document above) (editor/document still-above)))
    (is (not= (:nodes (editor/document above)) (:nodes (editor/document below))))
    (is (= 5 (count (:bonds (editor/document placed)))))
    (is (= (editor/document smaller) (editor/document placed)))
    (is (= base (editor/document (editor/undo placed))))))

(deftest branch-shortcut-matches-native-terminal-and-open-sector-geometry
  (let [base (assoc-in m/blank [:style :bond-length] 14.4)]
    (doseq [[centre neighbours native]
            [[[99.4 110] [[85 110]] [[106.6 97.53] [106.6 122.47]]]
             [[192.47 110.2] [[180 103] [204.94 103]] [[185.27 122.67] [199.67 122.67]]]
             [[120 180] [[100 180] [140 180]] [[127.2 167.53] [112.8 167.53]]]
             [[100 100] [] [[100 114.4]]]]
            :let [[document id] (m/add-atom base centre)
                  document (reduce (fn [doc point]
                                     (let [[doc neighbour] (m/add-atom doc point)]
                                       (m/connect doc id neighbour))) document neighbours)
                  endpoints (construction/branch-positions document id)]]
      (is (= (count native) (count endpoints)))
      (is (every? #(< % 0.002) (map v/distance endpoints native))))))

(deftest branching-replaces-two-written-hydrogens-with-one-history-entry
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]}
                                        2 {:pos [14.4 0] :elem :N :hydrogen-count 2}})
                 (m/connect 1 2))
        start (assoc (editor/create base) :hover [:nodes 2] :drawing-colour "#21773F")
        branched (editor/branch-shortcut start)
        result (editor/document branched)
        additions (dissoc (:bonds result) 3)]
    (is (= 2 (count additions)))
    (is (= 0 (m/hydrogens result 2)))
    (is (nil? (get-in result [:nodes 2 :charge])))
    (is (every? #(= "#21773F" (get-in % [:style :color])) (vals additions)))
    (is (= base (editor/document (editor/undo branched))))
    (is (= result (editor/document (editor/redo (editor/undo branched)))))))

(deftest terminal-sprouts-test-the-spaced-bond-against-painted-artwork
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]}
                                        2 {:pos [14.4 0] :elem :O :style {:font-size 30}}})
                 (m/connect 1 2))
        [preferred alternate] (m/sprout-positions base 2 1)
        properties {:order 1 :display :solid}
        candidate (construction/extend-bond base 2 preferred properties true)
        endpoint #(get-in %2 [:nodes (m/next-id %1) :pos])
        first-end (endpoint base candidate)
        second-end (endpoint base (construction/extend-bond base 2 alternate properties true))
        ;; The panel crosses the extra visible length after the O label is spaced.
        near-tip (fn [end]
                   (assoc (shapes/from-corners :rectangle (v/translate end [-0.4 -0.4])
                                              (v/translate end [0.4 0.4])) :filled? true))
        panel (near-tip first-end)
        foreground (assoc-in base [:objects 6] panel)
        background (assoc-in foreground [:objects 6 :layer] -1)
        blocked (assoc-in foreground [:objects 7] (near-tip second-end))
        bond (construction/edge-id candidate 2 (m/next-id base))
        [left top right bottom] (drawing/bond-ink-box (drawing/bond candidate bond))
        frame (shapes/from-corners :rectangle [(- left 1) (- top 1)] [(+ right 1) (+ bottom 1)])
        result #(endpoint % (construction/sprout-bond % 2 properties))
        point (get-in base [:nodes 2 :pos])
        start (-> (editor/create blocked) (assoc :tool :bond) (editor/pointer-move point {}))
        hover (editor/bond-hover-preview start)
        denied (editor/bond-shortcut start properties)
        allowed (editor/bond-shortcut start properties true)]
    (is (< 1 (v/distance preferred first-end)))
    (is (near? second-end (result foreground)))
    (is (near? first-end (result background)))
    (is (near? first-end (result blocked)))
    (is (near? first-end (result (assoc-in base [:objects 6] frame))))
    (is (seq (get-in hover [:bond-collision :obstacles :objects])))
    (is (= blocked (editor/document denied)))
    (is (= (:history start) (:history denied)))
    (is (near? first-end (endpoint blocked (editor/document allowed))))
    (is (= blocked (editor/document (editor/undo allowed))))))

(deftest regular-ring-geometry-and-explicit-attachments
  (doseq [length [(get-in m/blank [:style :bond-length]) 30]
          size (concat (range 3 13) [18 32 construction/max-ring-size])
          angle [0 37 90 -180]]
    (let [before (assoc-in m/blank [:style :bond-length] length)
          {:keys [document atoms bonds]} (construction/ring before {:at [7 11] :size size :angle angle})
          points (mapv #(get-in document [:nodes % :pos]) atoms)]
      (is (= size (count atoms) (count bonds)))
      (is (near? [7 11] (first points)))
      (is (every? #(< (abs (- length (apply v/distance %))) 1e-8) (partition 2 1 (conj points (first points)))))
      (is (every? #(= 2 (count (m/neighbours document %))) atoms))))
  (let [before (assoc m/blank :nodes {1 {:pos [0 0] :elem :C}})
        separate (:document (construction/ring before {:at [0 0] :allow-overlap? true}))
        attached (:document (construction/ring before {:atom 1}))]
    (is (thrown-with-msg? js/Error #"would touch an atom"
                          (construction/ring before {:at [0 0]})))
    (is (= 7 (count (:nodes separate))))
    (is (= 2 (count (m/components separate))))
    (is (= 6 (count (:nodes attached))))
    (is (= 1 (count (m/components attached))))))

(deftest a-custom-ring-size-keeps-its-shared-edge
  (let [before (-> m/blank
                   (assoc :nodes {1 {:pos [12 15]} 2 {:pos [24 20]}})
                   (m/connect 1 2))
        seam (first (keys (:bonds before)))
        options {:bond seam :side :left :size 18}
        {:keys [document atoms bonds]} (construction/ring before options)
        points (mapv #(get-in document [:nodes % :pos]) atoms)]
    (is (= 18 (count atoms) (count bonds)))
    (is (= [1 2] (subvec atoms 0 2)))
    (is (= (get-in before [:bonds seam]) (get-in document [:bonds seam])))
    (is (= [[12 15] [24 20]] (subvec points 0 2)))
    (is (every? #(< (abs (- 13 (apply v/distance %))) 1e-8)
                (partition 2 1 (conj points (first points)))))
    (doseq [invalid [2 18.5 (inc construction/max-ring-size)]]
      (is (thrown-with-msg? js/Error #"between 3 and 64 atoms"
                            (construction/ring before (assoc options :size invalid)))))))

(deftest fused-and-spiro-rings-preserve-existing-chemistry
  (let [{base :document atoms :atoms bonds :bonds} (construction/ring m/blank {:at [0 0] :alternating? true})]
    (doseq [bond (take 2 bonds)]
      (let [side (construction/preferred-side base bond 6)
            {fused :document} (construction/ring base {:bond bond :side side :alternating? true})]
        (is (= 10 (count (:nodes fused))))
        (is (= 11 (count (:bonds fused))))
        (is (= (get-in base [:bonds bond]) (get-in fused [:bonds bond])))
        (is (= 5 (count (filter #(= 2 (:order %)) (vals (:bonds fused))))))
        (is (every? #(<= (m/bond-order fused %) 4) (keys (:nodes fused))))))
    (is (thrown-with-msg? js/Error #"no room" (construction/ring base {:atom (first atoms) :size 5 :alternating? true}))))
  (let [{base :document atoms :atoms} (construction/ring m/blank {:at [0 0]})
        {spiro :document} (construction/ring base {:atom (first atoms) :size 5 :alternating? true})]
    (is (= 10 (count (:nodes spiro))))
    (is (= 11 (count (:bonds spiro))))
    (is (= 4 (m/bond-order spiro (first atoms))))
    (is (= 2 (count (filter #(= 2 (:order %)) (vals (:bonds spiro))))))))

(deftest fused-rings-reuse-the-connected-edges-of-a-bay
  (let [length (get-in m/blank [:style :bond-length])
        h (* length (/ (js/Math.sqrt 3) 2))
        seam-at (fn [document position]
                  (some (fn [[id bond]]
                          (let [[a b] (mapv #(get-in document [:nodes % :pos]) (m/ends bond))]
                            (when (near? position (v/scale (v/translate a b) 0.5)) id))) (:bonds document)))
        initial (:document (construction/ring m/blank {:at [(- length) 0] :alternating? true}))
        fuse (fn [document position & [side]]
               (construction/ring document {:bond (seam-at document position) :side side :alternating? true}))
        second (:document (fuse initial [0 (- h)]))
        base (:document (fuse second [(* 0.75 length) (* -2.5 h)]))
        bay [(* 1.5 length) (- h)]
        middle [(* 0.75 length) (* -1.5 h)]
        outcomes (for [seam [middle [(* 0.75 length) (* -0.5 h)] [(* 1.5 length) (* -2 h)]]]
                   (fuse base seam (construction/side-toward base (seam-at base seam) bay)))]
    (doseq [{:keys [document seams points shared]} outcomes]
      (is (= 3 (count seams)))
      (is (= 16 (count (:nodes document))))
      (is (= 19 (count (:bonds document))))
      (is (= {1 11, 2 8} (frequencies (map :order (vals (:bonds document))))))
      (is (= (:nodes base) (select-keys (:nodes document) (keys (:nodes base)))))
      (is (= (:bonds base) (select-keys (:bonds document) (keys (:bonds base)))))
      (is (every? #(<= (m/bond-order document %) 4) (keys (:nodes document))))
      (let [free-position (some (fn [[point id]] (when-not id point)) (map vector points shared))
            [crowded] (m/add-atom base free-position)
            bond (seam-at base middle)
            side (construction/side-toward base bond bay)]
        (is (thrown-with-msg? js/Error #"(enclose|touch)" (construction/ring crowded {:bond bond :side side})))))))

(deftest ring-layout-refuses-an-existing-outline
  (let [options {:at [20 55] :angle 37}
        {base :document [bond] :bonds} (construction/ring m/blank options)
        side (construction/preferred-side base bond 6)
        inward {:bond bond :side (if (= :left side) :right :left)}
        jittered (update options :at v/translate [0.31 -0.34])]
    (doseq [candidate [options jittered inward]]
      (is (thrown-with-msg? js/Error #"already occupies" (construction/ring-layout base candidate)))
      (is (thrown-with-msg? js/Error #"already occupies" (construction/ring base candidate))))
    (is (= 2 (count (m/components (:document (construction/ring base (update options :at v/translate [32 0])))))))
    (let [open (update base :bonds dissoc bond)]
      (is (thrown-with-msg? js/Error #"would touch an atom"
                            (construction/ring-layout open options)))
      (is (seq (:points (construction/ring-layout open (assoc options :allow-overlap? true))))))))

(deftest different-ring-sizes-respect-the-occupied-side-of-a-fusion-edge
  (let [{base :document [seam] :bonds} (construction/ring m/blank {:at [0 0]})
        inside (construction/side-toward base seam [14 0])
        outside (if (= inside :left) :right :left)]
    (doseq [size [5 7]
            :let [options {:bond seam :size size}]]
      (is (= outside (construction/preferred-side base seam size)))
      (is (thrown-with-msg? js/Error #"already bounds a ring"
                            (construction/ring base (assoc options :side inside))))
      (is (= (+ 5 size)
             (count (get-in (construction/ring base (assoc options :side inside :allow-overlap? true))
                            [:document :bonds]))
             (count (get-in (construction/ring base options) [:document :bonds])))))))

(deftest adding-a-ring-does-not-count-crossings-on-its-existing-seam
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0]}
                                        3 {:pos [7.2 -2]} 4 {:pos [7.2 2]}})
                 (m/connect 1 2)
                 (m/connect 3 4))
        bond (construction/edge-id base 1 2)]
    (doseq [side [:left :right]]
      (is (= 7 (count (get-in (construction/ring base {:bond bond :side side}) [:document :bonds])))))))

(deftest fused-rings-avoid-an-atom-in-their-face-or-on-a-new-edge
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0]}}) (m/connect 1 2))
        seam (construction/edge-id base 1 2)
        options {:bond seam :side :left}
        points (construction/fused-points base seam 6 :left)
        midpoint (fn [a b] (v/scale (v/translate a b) 0.5))]
    (doseq [[position obstruction] [[(midpoint (points 0) (points 4)) :enclosed-atoms]
                                    [(midpoint (points 3) (points 4)) :colliding-atoms]]
            :let [[crowded oxygen] (m/add-atom base position {:elem :O})]]
      (is (= :right (construction/preferred-side crowded seam 6)))
      (is (= (construction/fused-points base seam 6 :right)
             (:points (construction/ring-layout crowded {:bond seam}))))
      (try
        (construction/ring-layout crowded options)
        (is false "The explicitly aimed ring should report its obstruction")
        (catch :default error
          (is (= #{oxygen} (get-in (ex-data error) [:ring-collision obstruction])))))
      (let [overlaid (:document (construction/ring crowded (assoc options :allow-overlap? true)))]
        (is (= position (get-in overlaid [:nodes oxygen :pos])))
        (is (= 6 (count (:bonds overlaid))))))))

(deftest a-free-ring-can-surround-an-atom-while-keeping-its-edges-clear
  (let [options {:at [0 0]}
        points (:points (construction/ring-layout m/blank options))
        centre (v/box-center (v/points-box points))
        on-edge (v/scale (v/translate (points 2) (points 3)) 0.5)
        [base guest] (m/add-atom m/blank centre {:elem :Cl :label "Cl" :label-alignment :center})
        [crowded edge-atom] (m/add-atom base on-edge {:elem :O})
        [labelled offset-atom] (m/add-atom base [60 60]
                                          {:elem :Cl :label "Cl" :label-pos (v/translate on-edge [-1 2])
                                           :label-box [(v/translate on-edge [-2 -2]) (v/translate on-edge [2 2])]})]
    (is (= points (:points (construction/ring-layout base options))))
    (doseq [[document atom] [[crowded edge-atom] [labelled offset-atom]]]
      (is (= #{atom}
             (try (construction/ring-layout document options)
                  (catch :default error (get-in (ex-data error) [:ring-collision :colliding-atoms]))))))
    (let [{:keys [document]} (construction/ring crowded (assoc options :allow-overlap? true))]
      (is (= 6 (count (:bonds document))))
      (is (= [centre on-edge] (mapv #(get-in document [:nodes % :pos]) [guest edge-atom]))))))

(deftest automatic-atom-ring-placement-avoids-nearby-bonds
  (let [{base :document [junction] :atoms}
        (construction/ring (assoc-in m/blank [:style :bond-length] 36) {:at [0 0] :angle 180})
        add-blocker (fn [document [from to]]
                      (let [[document a] (m/add-atom document from)
                            [document b] (m/add-atom document to)]
                        (m/connect document a b)))
        crowded (add-blocker base [[49 -50] [49 -14]])
        blocked (add-blocker crowded [[49 -10] [49 50]])]
    (doseq [anchor [:atom :attach-to]
            :let [options {anchor junction :size 5}]]
      (is (every? true? (map near?
                             (:points (construction/ring-layout base (assoc options :angle 0)))
                             (:points (construction/ring-layout base options)))))
      (is (thrown-with-msg? js/Error #"would cross" (construction/ring-layout crowded (assoc options :angle 0))))
      (let [explicit (construction/ring-layout crowded (assoc options :angle -30))
            automatic (construction/ring-layout crowded options)]
        (is (every? true? (map near? (:points explicit) (:points automatic))))
        (is (= (boolean (:link explicit)) (boolean (:link automatic))))))
    (is (thrown-with-msg? js/Error #"would cross" (construction/ring-layout blocked {:atom junction :size 5})))))

(deftest attached-rings-keep-their-new-edges-clear-of-foreground-artwork
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0]}}) (m/connect 1 2))
        bond (construction/edge-id base 1 2)
        side (construction/preferred-side base bond 6)
        other ({:left :right :right :left} side)
        panel-at (fn [a b]
                   (let [centre (v/scale (v/translate a b) 0.5)]
                     (assoc (shapes/from-corners :rectangle (v/translate centre [-1 -1])
                                                (v/translate centre [1 1])) :filled? true)))
        points (construction/fused-points base bond 6 side)
        panel (panel-at (points 3) (points 4))
        foreground (assoc-in base [:objects 8] panel)
        background (assoc-in foreground [:objects 8 :layer] -1)
        seam-only (assoc-in base [:objects 8] (panel-at [0 0] [14.4 0]))
        options {:bond bond}
        explicit (assoc options :side side)
        linked (construction/ring-layout base {:attach-to 2})
        over-link (assoc-in base [:objects 8] (apply panel-at (:link linked)))
        alternate (construction/ring-layout over-link {:attach-to 2})]
    (is (= {:overlapping-artwork #{8}}
           (try (construction/ring-layout foreground explicit)
                (catch :default error (select-keys (:ring-collision (ex-data error)) [:overlapping-artwork])))))
    (is (= (construction/fused-points base bond 6 other) (:points (construction/ring-layout foreground options))))
    (is (= points (:points (construction/ring-layout foreground (assoc explicit :allow-overlap? true)))))
    (is (= points (:points (construction/ring-layout background options))))
    (is (= points (:points (construction/ring-layout seam-only options))))
    (is (not= (:link linked) (:link alternate)))
    (is (= (:link linked)
           (:link (construction/ring-layout over-link {:attach-to 2 :allow-overlap? true}))))))

(deftest aromatic-placement-checks-the-rendered-ink-inside-the-ring
  (async done
    (let [panel (fn [point]
                  (shapes/from-corners :rectangle (v/translate point [-0.45 -0.45])
                                       (v/translate point [0.45 0.45])))
          obstruction (fn [document options]
                        (try (construction/ring document options)
                             (catch :default error (:ring-collision (ex-data error)))))
          [a b] [1 2]
          host (-> (assoc m/blank :nodes {a {:pos [0 0]} b {:pos [14.4 0]}}) (m/connect a b))
          seam (construction/edge-id host a b)
          options {:bond seam :side :left :alternating? true}
          candidate (construction/ring host options)
          {strokes :double-strokes} (construction/ring-interior-ink host candidate)
          [_ {:keys [x1 x2 y1 y2]}] (first strokes)
          frame (panel [(/ (+ x1 x2) 2) (/ (+ y1 y2) 2)])
          occupied (assoc-in host [:objects 8] frame)
          blocked (obstruction occupied options)
          benzene (:document (construction/ring m/blank {:at [0 0] :alternating? true}))]
      (is (= #{8} (:overlapping-artwork blocked)))
      (is (seq (:double-strokes blocked)))
      (is (= (construction/fused-points host seam 6 :right)
             (:points (construction/ring occupied (dissoc options :side)))))
      (is (= (:points candidate)
             (:points (construction/ring occupied (assoc options :allow-overlap? true)))))
      (-> (chemistry/aromatic-depiction benzene #{} :circle)
          (.then (fn [{host :document}]
                   (let [seam (first (sort (keep (fn [[id bond]] (when (= 2 (:order bond)) id)) (:bonds host))))
                         options {:bond seam :side (construction/preferred-side host seam 6) :alternating? true}
                         draft (construction/ring host options)
                         [_ {:keys [cx cy r]} :as circle] (:circle (construction/ring-interior-ink host draft))
                         point [(+ cx r) cy]
                         id (m/next-id host)
                         occupied (assoc-in host [:objects id] (panel point))
                         blocked (obstruction occupied options)]
                     (is (some? circle))
                     (is (= #{id} (:overlapping-artwork blocked)))
                     (is (= circle (:circle blocked)))
                     (is (= (:points draft)
                            (:points (construction/ring (assoc-in host [:objects id] (panel [cx cy])) options)))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest new-bonds-see-the-ink-of-unrelated-mechanism-arrows
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/new-bond-beside-mechanism.cdxml" "utf8"))
        [id arrow] (first (:objects document))
        marks (fn [from to]
                (let [[candidate a] (m/add-atom document from)
                      [candidate b] (m/add-atom candidate to)
                      candidate (construction/draw-bond candidate a b {})]
                  (drawing/bond-paint-regions candidate (construction/edge-id candidate a b))))
        crossing (marks [191 60] [191 89])
        in-clear-space (marks [175 84] [188 84])
        free (update-in document [:objects id :anchors] dissoc :from)
        [kind anchor] (get-in arrow [:anchors :from :item])
        moving (update document kind dissoc anchor)]
    (is (= #{id} (drawing/mechanism-arrow-contact document crossing #{})))
    (is (empty? (drawing/mechanism-arrow-contact document in-clear-space #{})))
    (is (empty? (drawing/mechanism-arrow-contact document crossing
                                                 (drawing/arrow-participant-atoms document (:anchors arrow)))))
    (is (empty? (drawing/mechanism-arrow-contact free crossing #{})))
    (is (empty? (drawing/mechanism-arrow-contact moving crossing #{})))))

(deftest alternating-rings-honour-explicit-hydrogens
  (let [before (assoc m/blank :nodes {1 {:elem :N :hydrogen-count 1 :pos [0 0]}})
        {document :document} (construction/ring before {:atom 1 :size 5 :alternating? true})]
    (is (= 2 (m/bond-order document 1)))
    (is (= 1 (get-in document [:nodes 1 :hydrogen-count])))
    (is (= 2 (count (filter #(= 2 (:order %)) (vals (:bonds document))))))))

(deftest ring-attachments-replace-only-the-explicit-hydrogens-needed
  (let [position [14.3984375 0]
        before (-> (assoc m/blank :nodes {1 {:pos [0 0]}
                                        2 {:pos position :elem :N :isotope 15 :hydrogen-count 2}})
                   (m/connect 1 2))
        shared (construction/ring before {:atom 2 :size 5})]
    (is (= {2 2} (:replaced-hydrogens shared)))
    (is (= [3 0 15 position]
           (let [document (:document shared)
                 node (get-in document [:nodes 2])]
             [(m/bond-order document 2) (:hydrogen-count node) (:isotope node) (:pos node)])))
    (let [alcohol (assoc-in before [:nodes 2] {:pos position :elem :O :hydrogen-count 1})
          hovered (-> (editor/create alcohol)
                      (editor/arm-ring 5 false)
                      (editor/pointer-move position {}))
          preview (editor/ring-preview hovered)
          placed (-> hovered (editor/pointer-down position {}) (editor/pointer-up position {}))
          shortcut (editor/graft-ring (dissoc hovered :hover) 5 false false)
          linked (editor/graft-ring (assoc hovered :ring-atom-mode :link) 5 false false)
          document (editor/document placed)]
      (is (nil? (:link preview)))
      (is (= {2 1} (:replaced-hydrogens preview)))
      (is (= 3 (m/bond-order document 2)))
      (is (= 1 (get-in document [:nodes 2 :charge])))
      (is (= 0 (get-in document [:nodes 2 :hydrogen-count])))
      (is (= document (editor/document shortcut)))
      (is (every? (comp empty? :selection) [placed shortcut linked]))
      (is (= 2 (m/bond-order (editor/document linked) 2)))
      (is (nil? (get-in (editor/document linked) [:nodes 2 :charge])))
      (is (= alcohol (editor/document (editor/undo placed))))))
  (let [{before :document [seam] :bonds} (construction/ring m/blank {:at [0 0]})
        ends (m/ends (get-in before [:bonds seam]))
        labelled (reduce #(assoc-in %1 [:nodes %2 :hydrogen-count] 2) before ends)
        {fused :document :keys [replaced-hydrogens]} (construction/ring labelled {:bond seam :size 5})]
    (is (= (zipmap ends [1 1]) replaced-hydrogens))
    (is (= (get-in labelled [:bonds seam]) (get-in fused [:bonds seam])))
    (doseq [id ends]
      (is (= 3 (m/bond-order fused id)))
      (is (= 1 (get-in fused [:nodes id :hydrogen-count]))))))

(deftest covalent-bond-addition-uses-the-supported-ionic-valence
  (doseq [[node orders expected-charge]
          [[{:elem :N} [2 1] 1]
           [{:elem :N} [1.5 1.5] 1]
           [{:elem :N :hydrogen-count 1} [1.5 1.5] 0]
           [{:elem :N :hydrogen-count 1} [1 1] 0]
           [{:elem :N} [1 1 1] 1]
           [{:elem :N :hydrogen-count 1 :charge 1} [2 1] 1]
           [{:elem :O :hydrogen-count 1} [1] 0]
           [{:elem :O} [1 1] 1]
           [{:elem :B} [1 1 1] -1]]]
    (let [ids (range 2 (+ 2 (count orders)))
          nodes (into {1 (assoc node :pos [0 0])} (map #(vector % {:pos [(* 14 %) 10]})) ids)
          document (reduce (fn [doc [id order]] (m/connect doc 1 id {:order order}))
                           (assoc m/blank :nodes nodes) (map vector ids orders))
          [document carbon] (m/add-atom document [-14 0])
          bonded (construction/draw-bond document 1 carbon {})]
      (is (= expected-charge (get-in bonded [:nodes 1 :charge] 0)) (str node " " orders))
      (is (= 0 (m/hydrogens bonded 1)) (str node " " orders))))
  (let [before (-> (assoc m/blank :nodes {1 {:elem :N :pos [0 0]}
                                         2 {:pos [-14 0]} 3 {:pos [14 0]} 4 {:pos [0 14]}
                                         5 {:elem :Cu :charge 1 :pos [0 -14]}})
                   (m/connect 1 2) (m/connect 1 3) (m/connect 1 4))
        multiple (construction/change-bond before 6 {:order 2})
        dative (construction/draw-bond before 1 5 {:display :dative})]
    (is (= [1 0] [(get-in multiple [:nodes 1 :charge]) (m/hydrogens multiple 1)]))
    (is (= [nil 1 3] [(get-in dative [:nodes 1 :charge]) (get-in dative [:nodes 5 :charge])
                      (m/bond-order dative 1)]))))

(deftest carbon-tip-joins-apply-the-receiving-atoms-covalent-valence
  (doseq [[node orders charge] [[{:elem :N} [2 1] 1]
                                [{:elem :N} [1.5 1.5] 1]
                                [{:elem :N :hydrogen-count 1} [1.5 1.5] 0]
                                [{:elem :N} [1 1 1] 1]
                                [{:elem :O} [1 1] 1]
                                [{:elem :O :hydrogen-count 1} [1] 0]
                                [{:elem :B} [1 1 1] -1]]]
    (let [base (assoc m/blank :nodes {1 {:pos [-50 0]} 2 (assoc node :pos [0 0]) 3 {:pos [-64 0]}})
          [drawing _] (reduce (fn [[document x] order]
                                (let [[document atom] (m/add-atom document [x 10])]
                                  [(m/connect document 2 atom {:order order}) (+ x 14)]))
                              [(m/connect base 1 3) 14] orders)
          joined (construction/join-atoms drawing 1 2)
          [drawing atom] (m/add-atom drawing [-14 0])
          drawn (construction/draw-bond drawing 2 atom {})]
      (is (= charge (get-in joined [:nodes 2 :charge] 0) (get-in drawn [:nodes 2 :charge] 0)))
      (is (zero? (m/hydrogens joined 2)))
      (is (= [0 0] (get-in joined [:nodes 2 :pos])))))
  (let [base (assoc m/blank :nodes {1 {:pos [-45 0]} 2 {:pos [0 0] :elem :N :charge 1}
                                  3 {:pos [-59 0]} 4 {:pos [14 0]} 5 {:pos [0 14]}
                                  6 {:pos [0 -14]} 7 {:pos [-14 0]}})
        saturated (reduce #(m/connect %1 2 %2) (m/connect base 1 3) [4 5 6 7])]
    (is (thrown-with-msg? js/Error #"valence" (construction/join-atoms saturated 1 2)))))

(deftest covalent-ion-labels-survive-the-chemdraw-resave
  (async done
    (let [browser (cdxml/read (fs/readFileSync "test/fixtures/transfer/oxonium-and-pyridinium.cdxml" "utf8"))
          native (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/oxonium-and-pyridinium.cdx")))
          charges (fn [document]
                    (sort (for [[id {:keys [elem charge]}] (:nodes document) :when (pos? (or charge 0))]
                            [elem charge (m/hydrogens document id) (m/bond-order document id)])))]
      (is (= [[:N 1 0 4] [:O 1 0 3]] (charges browser) (charges native)))
      (-> (js/Promise.all #js [(chemistry/write-smiles browser) (chemistry/write-smiles native)])
          (.then (fn [smiles]
                   (is (= ["C[O+]1CCCC1.C[n+]1ccccc1" "C[O+]1CCCC1.C[n+]1ccccc1"] (vec smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-linked-ring-preserves-both-rings-and-adds-one-single-bond
  (let [{base :document [host] :atoms} (construction/ring m/blank {:at [30 55] :alternating? true})
        options {:attach-to host :alternating? true :angle -150}
        {:keys [points link]} (construction/ring-layout base options)
        {:keys [document atoms bonds selection attachment]} (construction/ring base options)]
    (is (= (:nodes base) (select-keys (:nodes document) (keys (:nodes base)))))
    (is (= (:bonds base) (select-keys (:bonds document) (keys (:bonds base)))))
    (is (= [host (first atoms)] (m/ends (get-in document [:bonds attachment]))))
    (is (= 1 (get-in document [:bonds attachment :order])))
    (is (contains? selection [:bonds attachment]))
    (is (= 6 (count bonds) (count atoms)))
    (is (= 3 (count (filter #(= 2 (get-in document [:bonds % :order])) bonds))))
    (is (= [(get-in base [:nodes host :pos]) (first points)] link))
    (is (< (abs (- (get-in base [:style :bond-length]) (apply v/distance link))) 1e-8))
    (is (thrown-with-msg? js/Error #"no room" (construction/ring document options)))))

(deftest ring-drags-preview-the-final-transaction
  (let [state (assoc (editor/create m/blank) :tool :ring :ring-size 5)
        down (editor/pointer-down state [40 50] {})
        moved (editor/pointer-move down [40 10] {})
        committed (editor/pointer-up moved [40 10] {})]
    (is (= 5 (count (:nodes (editor/document down)))))
    (is (empty? (get-in moved [:history :past])))
    (is (= (editor/document moved) (editor/document committed)))
    (is (= 1 (count (get-in committed [:history :past]))))
    (is (= m/blank (editor/document (editor/cancel moved))))
    (is (= m/blank (editor/document (editor/undo committed)))))
  (let [before (:document (construction/ring m/blank {:at [0 0]}))
        bond (first (sort (keys (:bonds before))))
        [a b] (m/ends (get-in before [:bonds bond]))
        middle (v/scale (v/translate (get-in before [:nodes a :pos]) (get-in before [:nodes b :pos])) 0.5)
        state (assoc (editor/create before) :tool :ring)
        down (editor/pointer-down state middle {})
        above (editor/pointer-move down (v/translate middle [0 -60]) {})
        below (editor/pointer-move above (v/translate middle [0 60]) {})]
    (is (not= (:nodes (editor/document above)) (:nodes (editor/document below))))
    (is (= 10 (count (:nodes (editor/document below)))))
    (is (= before (editor/document (editor/cancel below))))))

(deftest invalid-ring-preview-preserves-the-document-and-selection
  (let [before (:document (construction/ring m/blank {:at [0 0] :alternating? true}))
        state (assoc (editor/create before) :tool :ring :ring-atom-mode :share :selection #{[:nodes 1]})
        invalid (editor/pointer-down state [0 0] {})
        released (editor/pointer-up invalid [0 0] {})]
    (is (re-find #"no room" (:message invalid)))
    (is (= before (editor/document released)))
    (is (= (:selection state) (:selection released)))
    (is (empty? (get-in released [:history :past])))))

(deftest automatic-ring-placement-switches-between-a-shared-atom-and-a-single-bond
  (doseq [alternating? [false true]]
    (let [before (:document (construction/ring m/blank {:at [45 45] :alternating? alternating?}))
          point [45 45]
          hovered (-> (editor/create before)
                      (assoc :tool :ring :alternating alternating?)
                      (editor/pointer-move point {}))
          layout (editor/ring-preview hovered)
          placed (-> hovered (editor/pointer-down point {}) (editor/pointer-up point {}))
          shortcut (editor/graft-ring hovered 6 alternating? false)]
      (is (= alternating? (some? (:link layout))))
      (is (= (if alternating? 12 11) (count (:nodes (editor/document placed)))))
      (is (= (editor/document placed) (editor/document shortcut)))
      (is (empty? (:selection placed)))
      (is (empty? (:selection shortcut)))
      (is (= before (editor/document (editor/undo placed)))))))

(deftest hovered-ring-previews-the-new-double-bond-strokes
  (let [{benzene :document [seam] :bonds} (construction/ring m/blank {:at [20 40] :alternating? true})
        [a b] (map #(get-in benzene [:nodes % :pos]) (m/ends (get-in benzene [:bonds seam])))
        midpoint (v/scale (v/translate a b) 0.5)]
    (doseq [[base point count-strokes] [[m/blank [60 70] 2] [benzene midpoint 1]]]
      (let [hovered (-> (editor/create base) (editor/arm-ring 5 false) (editor/pointer-move point {}))
            preview (editor/ring-preview (editor/refresh-modifiers hovered {:shift true}))
            placed (-> hovered (editor/pointer-down point {:shift true}) (editor/pointer-up point {:shift true})
                       editor/document)
            strokes (for [[id bond] (sort-by key (:bonds placed))
                          :when (and (= 2 (:order bond)) (nil? (get-in base [:bonds id])))]
                      (second (drawing/bond-primitives (drawing/bond placed id))))]
        (is (nil? (:double-strokes (editor/ring-preview hovered))))
        (is (= count-strokes (count strokes)))
        (is (= strokes (:double-strokes preview)))
        (is (= base (editor/document hovered)))))))

(deftest constructed-rings-have-the-expected-chemical-identities
  (async done
    (let [{benzene :document bonds :bonds} (construction/ring m/blank {:at [0 0] :alternating? true})
          cyclo (:document (construction/ring m/blank {:at [0 0]}))
          spiro (:document (construction/ring cyclo {:atom 1 :size 5}))
          pyrrole (:document (construction/ring (assoc m/blank :nodes {1 {:elem :N :hydrogen-count 1 :pos [0 0]}})
                                                {:atom 1 :size 5 :alternating? true}))
          cases [[benzene "c1ccccc1"] [spiro "C1CCC2(CC1)CCCC2"] [pyrrole "c1cc[nH]c1"]
                 [(:document (construction/ring benzene {:bond (first bonds) :alternating? true})) "c1ccc2ccccc2c1"]
                 [(:document (construction/ring benzene {:bond (second bonds) :alternating? true})) "c1ccc2ccccc2c1"]]]
      (-> (js/Promise.all
           (clj->js (for [[document smiles] cases]
                      (-> (js/Promise.all #js [(chemistry/write-smiles document) (chemistry/canonical-smiles smiles)])
                          (.then (fn [values] (is (= (aget values 0) (aget values 1)))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest regular-chain-geometry
  (doseq [angle [0 30 -165 88.2] flip? [false true]]
    (let [points (construction/chain-points [7 11] 6 30 angle flip?)
          expected (v/translate [7 11] (v/rotate-degrees [(* 90 (js/Math.sqrt 3)) 0] angle))]
      (is (= 7 (count points)))
      (is (near? expected (peek points)))
      (is (every? #(< (abs (- 30 (apply v/distance %))) 1e-8) (partition 2 1 points)))))
  (is (near? [(* 15 (js/Math.sqrt 3)) -15]
             (peek (construction/chain-points [0 0] 1 30 0 true)))))

(deftest building-and-joining-reuse-their-anchors
  (let [end [(* 90 (js/Math.sqrt 3)) 0]
        before (assoc m/blank :nodes {1 {:elem :O :pos [0 0]} 2 {:elem :N :pos end}}
                      :objects {3 {:kind :text :pos [20 80] :text "Keep me"}})
        {:keys [document atoms selection]} (construction/chain before {:atom 1 :bonds 6 :join 2})]
    (is (= [1 2] [(first atoms) (peek atoms)]))
    (is (= 7 (count (:nodes document))))
    (is (= 6 (count (:bonds document))))
    (is (= 7 (count (m/component document 1))))
    (is (= (:objects before) (:objects document)))
    (is (= 1 (m/hydrogens document 1)))
    (is (= 2 (m/hydrogens document 2)))
    (is (not (selection [:objects 3])))
    (is (= 13 (count selection)))))

(deftest a-fitted-chain-uses-the-open-angles-at-both-fixed-atoms
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [50 0] :elem :N}
                                       3 {:pos [0 14]} 4 {:pos [50 14]}})
                 (m/connect 1 3) (m/connect 2 4))
        build (fn [options]
                (let [{:keys [document atoms]} (construction/chain base (merge {:atom 1 :join 2 :bonds 4} options))]
                  (mapv #(get-in document [:nodes % :pos]) atoms)))
        [start first-bend _ last-bend end :as points] (build {})
        lengths (map #(apply v/distance %) (partition 2 1 points))]
    (is (= [0 0] start))
    (is (= [50 0] end))
    (is (every? #(< (abs (- (first lengths) %)) 1e-8) lengths))
    (doseq [[origin bend] [[start first-bend] [end last-bend]]]
      (is (< (abs (+ 0.5 (v/inner-product [0 1] (v/normalize (v/displacement origin bend) 1)))) 1e-8)))
    (is (= [points (mapv (fn [[x y]] [x (- y)]) points)]
           (sort-by #(second (% 1)) (map build [{:flip? false} {:flip? true}]))))))

(deftest fitted-chains-prefer-equally-spaced-straight-alkyne-attachments
  (let [axis (v/rotate-degrees [1 0] 31)
        pos #(v/translate [20 18] (v/scale axis %))
        base (-> m/blank
                 (assoc :nodes {1 {:pos (pos 0)} 2 {:pos (pos 52)} 3 {:pos (pos -14)} 4 {:pos (pos 66)}})
                 (m/connect 1 3 {:order 3})
                 (m/connect 2 4 {:order 3}))
        one-end (m/edit-bond base (construction/edge-id base 2 4) {:order 1})
        build (fn [document options]
                (let [{:keys [document atoms]} (construction/chain document (merge {:atom 1 :join 2 :bonds 4} options))]
                  (mapv #(get-in document [:nodes % :pos]) atoms)))
        direction (fn [a b] (v/normalize (v/displacement a b) 1))]
    (doseq [[document joined-ends] [[base 2] [one-end 1]]
            phase [false true]
            :let [[start second-point _ penultimate end :as points] (build document {:flip? phase})
                  lengths (map #(apply v/distance %) (partition 2 1 points))]]
      (is (every? #(< (abs (- (first lengths) %)) 1e-8) lengths))
      (is (= [(pos 0) (pos 52)] [start end]))
      (is (near? axis (direction start second-point)))
      (when (= 2 joined-ends) (is (near? axis (direction penultimate end)))))
    (let [[start elbow & _] (build base {:free-angle? true})
          [start-short elbow-short] (build base {:bonds 2})]
      (is (not (near? axis (direction start elbow))))
      (is (not (near? axis (direction start-short elbow-short)))))
    (let [[_ _ middle] (build base {:flip? false})
          [_ _ opposite] (build base {:flip? true})
          crowded (assoc-in base [:nodes 9 :pos] middle)]
      (is (not (near? middle opposite)))
      (is (near? opposite ((build crowded {}) 2))))))

(deftest fitted-chains-avoid-crossings-and-coincident-atoms
  (let [base (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [50 0]}})
        options {:atom 1 :join 2 :bonds 4}
        positions (fn [{:keys [document atoms]}] (mapv #(get-in document [:nodes % :pos]) atoms))
        initial (positions (construction/chain base options))
        other-side (mapv (fn [[x y]] [x (- y)]) initial)
        [x y :as apex] (initial 1)
        midpoint (v/scale apex 0.5)]
    (doseq [[a b] [[(v/translate midpoint [0 -2]) (v/translate midpoint [0 2])]
                    [(v/translate apex [0 -2]) (v/translate apex [0 2])]
                    [apex (v/scale apex 1.5)]]
            :let [obstructed (-> base (assoc-in [:nodes 10 :pos] a) (assoc-in [:nodes 11 :pos] b) (m/connect 10 11))]]
      (is (= other-side (positions (construction/chain obstructed options))))
      (is (thrown-with-msg? js/Error #"Chain would cross the existing structure"
                            (construction/chain obstructed (assoc options :flip? false))))
      (is (= initial (positions (construction/chain obstructed (assoc options :flip? false :allow-crossings? true)))))
      (is (= initial (positions (construction/chain obstructed (assoc options :alternate? true :allow-crossings? true))))))
    (let [blocked (-> base (assoc-in [:nodes 10 :pos] apex) (assoc-in [:nodes 11 :pos] [x (- y)]))]
      (is (thrown-with-msg? js/Error #"Chain would cross the existing structure"
                            (construction/chain blocked options))))))

(deftest chain-clearance-follows-moved-obstacles-with-the-same-ids
  (let [base (-> (assoc m/blank :nodes {1 {:pos [6 -30]} 2 {:pos [6 -24]}}) (m/connect 1 2))
        layout {:at [0 0] :bonds 2 :flip? false}
        moved (-> base (assoc-in [:nodes 1 :pos] [6 1]) (assoc-in [:nodes 2 :pos] [6 7]))
        coincident (assoc-in base [:nodes 1 :pos] (second (construction/chain-points [0 0] 2
                                                                         (:bond-length m/default-style) 0 false)))]
    (is (= 3 (count (:bonds (:document (construction/chain base layout))))))
    (is (thrown-with-msg? js/Error #"Chain would cross the existing structure" (construction/chain moved layout)))
    (is (thrown-with-msg? js/Error #"Chain would cross the existing structure" (construction/chain coincident layout)))
    (is (= 3 (count (:bonds (:document (construction/chain base layout))))))))

(deftest an-open-chain-avoids-a-coincident-terminal-atom
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [-14.4 0]}}) (m/connect 1 2))
        options {:atom 1 :angle 30 :flip? false :keep-first? true :auto-flip? true :bonds 4}
        points (fn [document options]
                 (let [{:keys [document atoms]} (construction/chain document options)]
                   (mapv #(get-in document [:nodes % :pos]) atoms)))
        ordinary (points base options)
        mirrored (points base (construction/flip-chain options))
        crowded (assoc-in base [:nodes 10 :pos] (peek ordinary))]
    (is (near? (ordinary 1) (mirrored 1)))
    (is (not (near? (peek ordinary) (peek mirrored))))
    (is (= mirrored (points crowded options)))
    (is (thrown-with-msg? js/Error #"Chain would cross the existing structure"
                          (points crowded (assoc options :alternate? true))))
    (is (= ordinary (points crowded (assoc options :alternate? true :allow-crossings? true))))
    (is (thrown-with-msg? js/Error #"Chain would cross the existing structure"
                          (points (assoc-in crowded [:nodes 11 :pos] (peek mirrored)) options)))))

(deftest a-chain-detects-a-label-with-its-atom-off-the-bond-axis
  (let [[document water] (m/add-atom m/blank [45 -9.8] {:elem :O :style {:font-size 18}})
        options {:at [0 0] :bonds 4 :flip? false}]
    (doseq [placement [options (assoc options :allow-overlap? true)]]
      (try
        (construction/chain document placement)
        (is false "The preferred zigzag passes through the water label")
        (catch :default error
          (let [collision (:chain-collision (ex-data error))]
            (is (= #{water} (:overlapping-labels collision)))
            (is (empty? (:colliding-atoms collision)))))))
    (is (= 4 (count (:bonds (:document (construction/chain document (assoc options :allow-crossings? true)))))))))

(deftest extending-a-terminal-chain-preserves-its-zigzag
  (let [{first-doc :document ids :atoms} (construction/chain m/blank {:at [0 0] :bonds 3})
        {extended :document more :atoms} (construction/chain first-doc {:atom (peek ids) :bonds 4})
        points (mapv #(get-in extended [:nodes % :pos]) (into ids (rest more)))
        expected (construction/chain-points [0 0] 7 (get-in first-doc [:style :bond-length]) 0 false)]
    (is (every? true? (map near? points expected))))
  (let [before (assoc m/blank :nodes {1 {:elem :O :pos [0 0]}})
        state (assoc (editor/create before) :tool :chain :selection #{[:nodes 1]})
        cancelled (-> state (editor/pointer-down [80 80] {}) (editor/pointer-move [180 80] {}) editor/cancel)]
    (is (= (:selection state) (:selection cancelled)))
    (is (= before (editor/document cancelled)))))

(deftest growing-preview-is-one-cancellable-edit
  (let [length (get-in m/blank [:style :bond-length])
        before (assoc (editor/create m/blank) :tool :chain :selection #{})
        end [(* 2 (js/Math.sqrt 3) length) 0]
        drag (-> before (editor/pointer-down [0 0] {})
                 (editor/pointer-move [(* 3 (js/Math.sqrt 3) length) 0] {}) (editor/pointer-move end {}))
        committed (editor/pointer-up drag end {})]
    (is (= 5 (count (:nodes (editor/document drag)))))
    (is (= 4 (count (:bonds (editor/document drag)))))
    (is (empty? (get-in drag [:history :past])))
    (is (= m/blank (editor/document (editor/cancel drag))))
    (is (= 1 (count (get-in committed [:history :past]))))
    (is (= 9 (count (:selection committed))))
    (is (= m/blank (editor/document (editor/undo committed))))
    (is (= (editor/document committed) (editor/document (editor/redo (editor/undo committed)))))
    (is (= m/blank (editor/document (-> before (editor/pointer-down [0 0] {}) (editor/pointer-up [0 0] {})))))))

(deftest drag-modifiers-and-endpoint-snapping
  (doseq [[dx dy :as toward] [[100 30] [100 -30] [-100 30] [-10 -100]]]
    (let [{:keys [bonds angle]} (construction/drag-parameters [0 0] toward 30 true false)
          [x y] (peek (construction/chain-points [0 0] (* 2 bonds) 30 angle false))]
      (is (< (abs (- (* x dy) (* y dx))) 1e-8))
      (is (pos? (+ (* x dx) (* y dy))))))
  (let [start [0 0] end [105 37]
        snapped (construction/drag-parameters start end 30 false false)
        free (construction/drag-parameters start end 30 true true)]
    (is (= -30 (:angle snapped)))
    (is (> (abs (- (:angle snapped) (:angle free))) 5))
    (is (:flip? free))
    (is (= 128 (:bonds (construction/drag-parameters start [100000 0] 30 false false)))))
  (let [length (get-in m/blank [:style :bond-length])
        end [(* (/ 104 30) length) 0]
        before (assoc m/blank :nodes {1 {:elem :O :pos [0 0]} 2 {:elem :N :pos [(+ (first end) 1) 1]}})
        committed (-> (editor/create before) (assoc :tool :chain)
                      (editor/pointer-down [1 0] {}) (editor/pointer-up end {}))
        after (editor/document committed)]
    (is (= 5 (count (:nodes after))))
    (is (= 4 (count (:bonds after))))
    (is (= #{1 2} (set (filter #{1 2} (m/component after 1)))))))

(deftest invalid-construction-leaves-no-partial-chain
  (doseq [bonds [0 129 1.5 nil]]
    (is (thrown? js/Error (construction/chain m/blank {:at [0 0] :bonds bonds}))))
  (is (thrown? js/Error (construction/chain m/blank {:atom 9 :bonds 2}))))

(deftest joining-protects-explicit-chemistry-and-bond-orders
  (let [document (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [45 20]} 3 {:pos [32 30]}})
        double (-> document (m/connect 1 3 {:order 2}) (m/connect 2 3))
        directed (m/connect document 1 3 {:display :wedge})]
    (is (thrown-with-msg? js/Error #"multiple" (construction/join-atoms double 1 2)))
    (is (thrown-with-msg? js/Error #"tetrahedral" (construction/join-atoms directed 1 2)))
    (let [full (-> document (m/connect 1 3) (assoc-in [:nodes 2 :elem] :O) (assoc-in [:nodes 2 :hydrogen-count] 2))]
      (is (thrown-with-msg? js/Error #"valence" (construction/join-atoms full 1 2))))
    (let [source (assoc-in document [:nodes 1 :isotope] 13)]
      (is (thrown-with-msg? js/Error #"different chemical properties" (construction/join-atoms source 1 2))))
    (let [source (-> document (m/connect 1 3) (assoc-in [:nodes 2 :elem] :O))
          result (construction/join-atoms source 1 2)]
      (is (= :O (get-in result [:nodes 2 :elem])))
      (is (= #{2 3} (:nodes (first (vals (:bonds result)))))))))

(deftest joining-hydroxyls-shares-oxygen-and-replaces-written-hydrogen
  (let [base (-> (assoc m/blank :nodes {1 {:pos [55 44] :elem :O :hydrogen-count 1}
                                       2 {:pos [100 58] :elem :O :hydrogen-count 1}
                                       3 {:pos [43 50]} 4 {:pos [88 58]}})
                 (m/connect 1 3)
                 (m/connect 2 4))]
    (doseq [document [base (update-in base [:nodes 1] dissoc :hydrogen-count)]]
      (let [joined (construction/join-atoms document 1 2)]
        (is (= #{2 3 4} (set (keys (:nodes joined)))))
        (is (= #{3 4} (set (m/neighbours joined 2))))
        (is (= [100 58] (get-in joined [:nodes 2 :pos])))
        (is (= 0 (get-in joined [:nodes 2 :hydrogen-count])))))
    (let [document (assoc-in base [:nodes 1 :hydrogen-count] 0)]
      (is (thrown-with-msg? js/Error #"different chemical properties"
                            (construction/join-atoms document 1 2))))))

(deftest a-terminal-placeholder-preserves-the-stereobond-at-its-neighbour
  (let [nodes {1 {:pos [37.6 60]} 2 {:pos [52 60]}
               3 {:pos [96 85] :elem :N :hydrogen-count 2} 4 {:pos [110.4 85]}}
        base (-> (assoc m/blank :nodes nodes) (m/connect 3 4))]
    (doseq [display [:wedge :hash :hollow :wedge-end :hash-end :hollow-end]
            :let [end? (#{:wedge-end :hash-end :hollow-end} display)
                  document (m/connect base (if end? 2 1) (if end? 1 2) {:display display})
                  id (construction/edge-id document 1 2)
                  joined (construction/join-atoms document 2 3)
                  bond (get-in joined [:bonds id])]]
      (is (= display (:display bond)))
      (is (= 1 (m/wedged-atom bond)))
      (is (= #{1 3} (:nodes bond)))
      (is (= (get-in nodes [3 :pos]) (get-in joined [:nodes 3 :pos])))
      (is (= 1 (m/hydrogens joined 3)))
      (is (not (construction/join-placeholder? document 1)))
      (is (not (construction/join-placeholder? (assoc-in document [:bonds id :query-order] :any) 2))))))

(deftest a-join-refreshes-the-implicit-hydrogens-of-an-imported-formula
  (let [original (-> (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [35 20]}
                                            3 {:pos [55 22] :elem :O :style {:color "#3B7E88"}}})
                     (m/connect 1 2))
        imported (-> original chemdraw/write-binary cdx/read chemdraw/read)
        joined (construction/join-atoms imported 1 3)
        text #(apply str (map :text (drawing/atom-runs % 3)))]
    (is (= "OH2" (text imported)))
    (is (nil? (get-in imported [:nodes 3 :hydrogen-count])))
    (is (= "OH" (text joined)))
    (is (= 1 (m/hydrogens joined 3)))
    (is (= "#3b7e88" (:color (drawing/style joined (get-in joined [:nodes 3])))))))

(deftest removing-bond-valence-refreshes-imported-formulas
  (let [carbonyl (m/connect (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [35 20] :elem :O}})
                            1 2 {:order 2})
        imported (-> carbonyl chemdraw/write-binary cdx/read chemdraw/read)
        alcohol (construction/change-bond imported 3 {:order 1})
        explicit (assoc-in alcohol [:nodes 2 :hydrogen-count] 1)
        assert-water (fn [document]
                       (is (= "OH2" (apply str (map :text (drawing/atom-runs document 2)))))
                       (is (= 2 (m/hydrogens document 2))))]
    (is (= "OH" (apply str (map :text (drawing/atom-runs alcohol 2)))))
    (assert-water (construction/delete-items alcohol #{[:nodes 1]}))
    (let [erased (construction/delete-items explicit #{[:bonds 3]} {:prune-carbons? true})]
      (assert-water erased)
      (is (= 2 (get-in erased [:nodes 2 :hydrogen-count])))
      (is (= #{2} (set (keys (:nodes erased))))))))

(deftest a-native-join-writes-one-connection-table
  (async done
    (let [moving (construction/ring m/blank {:at [96 84] :size 5 :angle 180})
          fixed (construction/ring (:document moving) {:at [174 84] :size 6})
          from (first (:atoms moving))
          to (first (:atoms fixed))
          tree (chemdraw/write (:document fixed))
          binary #(chemdraw/read (cdx/read (cdx/write %)))
          inputs [(binary tree) (cdxml/read (cdxml/write (:document fixed)))]
          [inserted _ ids] (m/append-document m/blank (peek inputs) [0 0])
          joined (conj (mapv #(construction/join-atoms % from to) inputs)
                       (construction/join-atoms inserted (ids [:nodes from]) (ids [:nodes to])))
          results (mapv chemdraw/write joined)
          fragment-path (chemdraw/fragment-containing tree 0x8004 from)
          annotated (chemdraw/read (assoc-in tree (conj fragment-path :properties 0x4001) [7 9]))
          annotated-output (chemdraw/write (construction/join-atoms annotated from to))
          restyled (chemdraw/read (assoc-in tree (conj fragment-path :properties 0x807) (cdx/coordinate 1.3)))
          restyled-output (chemdraw/write (construction/join-atoms restyled from to))]
      (doseq [output results]
        (let [fragments (filter #(= 0x8003 (:tag %)) (source/objects output))]
          (is (= 1 (count fragments)))
          (is (= {0x8004 10, 0x8005 11} (frequencies (map :tag (:children (first fragments))))))))
      (is (:cross-fragment-edits annotated-output))
      (is (:cross-fragment-edits restyled-output))
      (is (some #(= [7 9] (get-in % [:properties 0x4001])) (source/objects annotated-output)))
      (-> (js/Promise.all #js [(chemistry/canonical-smiles "C1CCC2(CC1)CCCC2")
                               (chemistry/write-smiles (binary (first results)))
                               (chemistry/write-smiles (cdxml/read (cdxml/write (peek joined))))])
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-chain-links-respect-source-fragment-ownership
  (let [read-pair (fn [link style]
                 (cdxml/read
                  (str "<CDXML><page id='1'><fragment id='2'>"
                       "<n id='3' p='0 30'/><n id='4' p='14.4 30'/><b id='5' B='3' E='4'/>"
                       link "</fragment><fragment id='10'" style ">"
                       "<n id='11' p='51.8 30'/><n id='12' p='66.2 30'/><b id='13' B='11' E='12'/>"
                       "</fragment></page></CDXML>")))
        join #(-> (editor/build-chain % {:atom 4 :join 11 :bonds 3}) :document chemdraw/write)
        fragments #(filter (fn [object] (= 0x8003 (:tag object))) (source/objects %))
        joined (join (read-pair "" ""))
        [table] (fragments joined)
        owned (set (map :id (filter #(= 0x8004 (:tag %)) (:children table))))
        styled (join (read-pair "" " LineWidth='1.35'"))
        old-link (-> (read-pair "<b id='6' B='4' E='11'/>" "") (m/sprout 3) chemdraw/write)]
    (is (= 1 (count (fragments joined))))
    (is (= {0x8004 6, 0x8005 5} (frequencies (map :tag (:children table)))))
    (is (every? owned (mapcat source/references (filter #(= 0x8005 (:tag %)) (:children table)))))
    (is (= 2 (count (fragments styled))))
    (is (:cross-fragment-edits styled))
    (is (= 2 (count (fragments old-link))))
    (is (not (:cross-fragment-edits old-link)))))


(deftest regular-bridge-routes-retain-the-host-and-mirror-cleanly
  (let [{:keys [document atoms]} (construction/ring m/blank {:at [50 65] :size 6})
        ends [(atoms 0) (atoms 3)]
        upper (bridges/bridge document {:ends ends})
        lower (bridges/bridge document {:ends ends :flip? true})
        after (:document upper)
        pos #(get-in %1 [:nodes %2 :pos])
        [x y] (pos after (first (:atoms upper)))
        [mx my] (pos (:document lower) (first (:atoms lower)))
        centre (second (pos document (first ends)))
        [disconnected obstacle] (m/add-atom document [x y])
        blocked (m/connect disconnected (atoms 5) obstacle)
        routed (bridges/bridge blocked {:ends ends})
        twice (bridges/bridge after {:ends ends})
        saturated (assoc-in document [:nodes (first ends) :elem] :O)]
    (is (= :left (:side upper)))
    (is (= :right (:side lower) (:side routed) (:side twice)))
    (is (every? #(= 4 (m/bond-order (:document twice) %)) ends))
    (is (thrown-with-msg? js/Error #"room for a single bond" (bridges/bridge (:document twice) {:ends ends})))
    (is (< (abs (- x mx)) 1e-8))
    (is (< (abs (- (+ y my) (* 2 centre))) 1e-8))
    (is (< 0.33 (/ (- centre y) (get-in document [:style :bond-length])) 0.36))
    (is (= (:nodes document) (select-keys (:nodes after) (keys (:nodes document)))))
    (is (= (:bonds document) (select-keys (:bonds after) (keys (:bonds document)))))
    (is (= (set ends) (m/neighbours after (first (:atoms upper)))))
    (is (thrown-with-msg? js/Error #"room for a single bond" (bridges/bridge saturated {:ends ends})))
    (is (thrown-with-msg? js/Error #"two single bonds" (bridges/bridge document {:ends ends :elements [:F]})))))

(deftest connect-drawn-rings-through-a-fitted-heteroatom-link
  (let [length (get-in m/blank [:style :bond-length])
        {left :atoms first-ring :document} (construction/ring m/blank {:at [0 0] :alternating? true})
        gap (* length (js/Math.sqrt 3))
        {right :atoms document :document} (construction/ring first-ring {:at [(+ (* 2 length) gap) 0]
                                                                         :alternating? true})
        endpoints [(left 3) (right 0)]
        options {:ends endpoints :elements [:O]}
        {linked :document atoms :atoms :keys [link?]} (bridges/bridge document options)
        opposite (bridges/bridge document (assoc options :flip? true))
        oxygen (first atoms)
        pos #(get-in %1 [:nodes %2 :pos])
        [x y] (pos linked oxygen)
        [opposite-x opposite-y] (pos (:document opposite) oxygen)
        [wall top] (m/add-atom document [x -200])
        [wall bottom] (m/add-atom wall [x 200])
        wall (m/connect wall top bottom)
        chain (bridges/bridge document {:ends endpoints :length 2 :elements [:O :N]})
        chain-points (mapv #(pos (:document chain) %) (into [(first endpoints)] (conj (:atoms chain) (second endpoints))))
        chain-lengths (map (partial apply v/distance) (partition 2 1 chain-points))]
    (is link?)
    (is (= :O (get-in linked [:nodes oxygen :elem])))
    (is (= (set endpoints) (m/neighbours linked oxygen)))
    (is (= 2 (count (m/components document))))
    (is (= 1 (count (m/components linked))))
    (is (= (:nodes document) (select-keys (:nodes linked) (keys (:nodes document)))))
    (is (= (:bonds document) (select-keys (:bonds linked) (keys (:bonds document)))))
    (is (< (abs (- x opposite-x)) 1e-8))
    (is (< (abs (+ y opposite-y)) 1e-8))
    (is (< y 0 opposite-y))
    (is (every? #(< (abs (- length (v/distance (pos linked %) [x y]))) 1e-8) endpoints))
    (is (= [:O :N] (mapv #(get-in (:document chain) [:nodes % :elem]) (:atoms chain))))
    (is (< (- (apply max chain-lengths) (apply min chain-lengths)) 1e-8))
    (is (thrown-with-msg? js/Error #"No clear path" (bridges/bridge wall options)))))

(deftest a-bridge-uses-svg-ink-and-allows-an-explicit-overlap
  (let [{:keys [document atoms]} (construction/ring m/blank {:at [50 65] :size 6})
        options {:ends [(atoms 0) (atoms 3)] :elements [:O] :side :left}
        graphic (fn [fill]
                  (first (svg-artwork/from-source
                          (str "<svg xmlns='http://www.w3.org/2000/svg' width='100pt' height='100pt' viewBox='0 0 100 100'>"
                               "<rect x='2' y='2' width='96' height='96' stroke='#61745E' fill='" fill "'/></svg>"))))
        frame (assoc-in document [:objects 100] (graphic "none"))
        solid (assoc-in document [:objects 100] (graphic "#61745E"))
        bridge-positions (fn [{:keys [document atoms]}]
                           (mapv #(get-in document [:nodes % :pos]) atoms))
        geometry (bridge-positions (bridges/bridge document options))]
    (is (= geometry (bridge-positions (bridges/bridge frame options))))
    (is (thrown-with-msg? js/Error #"Bridge would overlap foreground artwork" (bridges/bridge solid options)))
    (is (thrown-with-msg? js/Error #"Bridge would overlap foreground artwork" (bridges/bridge solid (dissoc options :side))))
    (is (= geometry (bridge-positions (bridges/bridge solid (assoc options :allow-overlap? true)))))))

(deftest fitted-aryl-links-retain-their-chemistry-in-native-saves
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/aryl-ether-links.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/aryl-ether-links-resaved.cdx") cdx/read chemdraw/read)
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/aryl-ether-links-resaved.cdxml" "utf8"))
        elements #(update-vals (:nodes %) :elem)
        connectivity #(into #{} (map (juxt :nodes :order)) (vals (:bonds %)))
        pos #(get-in %1 [:nodes %2 :pos])]
    (is (= 20 (count (:nodes source))))
    (is (= 22 (count (:bonds source))))
    (is (= (elements source) (elements binary) (elements xml)))
    (is (= (connectivity source) (connectivity binary) (connectivity xml)))
    (doseq [doc [binary xml]
            :let [anchor (first (sort (keys (:nodes source))))
                  shift (v/displacement (pos source anchor) (pos doc anchor))]]
      (is (every? (fn [[id node]] (< (v/distance (v/translate (:pos node) shift) (pos doc id)) 0.008))
                  (:nodes source))))))

(deftest bridging-an-imported-nitrogen-updates-hydrogens-and-keeps-its-colour
  (doseq [explicit? [false true]]
    (let [{:keys [document atoms]} (construction/ring m/blank {:at [50 65] :size 6})
          n (atoms 0)
          host (cond-> (-> document (assoc-in [:nodes n :elem] :N)
                           (assoc-in [:nodes n :style :color] "#21773F"))
                 explicit? (assoc-in [:nodes n :hydrogen-count] 1))
          host (cdxml/read (cdxml/write host))
          {changed :document :keys [replaced-hydrogens]} (bridges/bridge host {:ends [n (atoms 3)]})
          glyph (fn [document] (apply str (map :text (drawing/atom-runs document n))))
          restored (cdxml/read (cdxml/write changed))]
      (is (= "NH" (glyph host)))
      (is (= "N" (glyph changed) (glyph restored)))
      (is (= (if explicit? {n 1} {}) replaced-hydrogens))
      (is (= 0 (m/hydrogens changed n) (m/hydrogens restored n)))
      (is (= "#21773f" (get-in (drawing/label-layout changed n) [:style :color])
             (get-in (drawing/label-layout restored n) [:style :color]))))))

(deftest bridging-retains-explicit-hydrogen-when-valence-has-room
  (let [{:keys [document atoms]} (construction/ring m/blank {:at [50 65] :size 6})
        [head opposite] [(atoms 0) (atoms 3)]
        labelled (assoc-in document [:nodes head :hydrogen-count] 1)
        {changed :document :keys [replaced-hydrogens]} (bridges/bridge labelled {:ends [head opposite]})]
    (is (empty? replaced-hydrogens))
    (is (= 1 (get-in changed [:nodes head :hydrogen-count])))
    (is (= 3 (m/bond-order changed head)))))

(deftest native-resave-retains-the-browser-authored-nitrogen-bridge
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/explicit-bridgeheads.cdxml" "utf8"))
        native (cdxml/read (fs/readFileSync "test/fixtures/native/explicit-bridgeheads-native.cdxml" "utf8"))
        connectivity #(update-vals (:bonds %) (juxt :nodes :order))
        nitrogen-ids (set (keep (fn [[id node]] (when (= :N (:elem node)) id)) (:nodes native)))]
    (is (= (set (keys (:nodes source))) (set (keys (:nodes native)))))
    (is (= 7 (count (:nodes native))))
    (is (= 8 (count (:bonds native))))
    (is (= (connectivity source) (connectivity native)))
    (is (= #{1 4} nitrogen-ids))
    (is (every? #(= [3 0] [(m/bond-order native %) (get-in native [:nodes % :hydrogen-count])])
                nitrogen-ids))
    (is (every? (fn [[id node]]
                  (< (v/distance (:pos node) (get-in source [:nodes id :pos])) 0.004))
                (:nodes native)))))
