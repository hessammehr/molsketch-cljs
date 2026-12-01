(ns molsketch-cljs.arrows-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-arc :as arc]
            [molsketch-cljs.formats.cdx-arrow-curves :as arrow-curves]
            [molsketch-cljs.formats.cdx-reactions :as native-reactions]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn near? [a b] (< (abs (- a b)) 0.001))
(defn near-point? [a b] (< (v/distance a b) 0.001))

(deftest pick-visible-radical-ink-and-skip-a-hidden-nearer-candidate
  (let [radical (fn [pos electron]
                  {:pos pos :radical 2 :chemical-symbols [{:symbol :electron :offset [0 -8] :electron-id electron}]})
        panel (assoc (shapes/from-corners :rectangle [9.85 9.8] [10.35 10.69]) :filled? true)
        base (assoc m/blank :nodes {1 (radical [10 18] 7) 2 (radical [11.2 18] 8)})
        covered (assoc-in base [:objects 3] panel)
        pointed [10.2 10.75]
        rim [9.5 10]
        anchor #(select-keys (:anchor %) [:item :electron-id])]
    (is (= {:item [:nodes 1] :electron-id 7} (anchor (mechanism-arrows/mark-at base pointed 2.5 true))))
    (is (= {:item [:nodes 2] :electron-id 8} (anchor (mechanism-arrows/mark-at covered pointed 2.5 true))))
    (is (= {:item [:nodes 1] :electron-id 7} (anchor (mechanism-arrows/mark-at covered rim 2.5 true))))
    (is (= rim (:visible-point (mechanism-arrows/mark-at covered rim 2.5 true))))
    (is (nil? (mechanism-arrows/mark-at covered [10 10] 2.5 true)))
    (is (nil? (mechanism-arrows/mark-at covered rim 2.5 false)))))

(deftest a-free-tip-keeps-clear-of-its-electron-attachment-label
  (let [donor {:pos [0 0] :elem :O
               :chemical-symbols [{:symbol :lone-pair :pair-id 1 :offset [-9 0]}]}
        arrow {:kind :arrow :from [-9 0] :to [42 0]
               :anchors {:from {:item [:nodes 1] :pair-id 1}}}
        document (assoc m/blank :nodes {1 donor 2 {:pos [22 0] :elem :O}} :objects {3 arrow})
        clear (assoc-in document [:objects 3] (assoc arrow :from [-9 -16] :to [42 -16]))
        both (assoc-in arrow [:anchors :to] {:item [:nodes 2]})]
    (is (= #{[:nodes 1]} (mechanism-arrows/obstructions document arrow)))
    (is (= #{[:nodes 1]} (mechanism-arrows/obstructions document both {:arrow-id 3})))
    (is (empty? (mechanism-arrows/obstructions document arrow {:candidates {:nodes #{2}} :base document})))
    (is (empty? (mechanism-arrows/obstructions document (dissoc arrow :anchors))))
    (is (thrown-with-msg? js/Error #"cross an atom label"
                          (mechanism-arrows/check-arrow-clearance clear document)))
    (is (nil? (mechanism-arrows/check-arrow-clearance document (assoc-in document [:nodes 2 :pos] [26 0]))))))

(deftest a-free-tip-keeps-clear-of-its-attached-bond-and-supporting-label
  (let [document (assoc m/blank :style m/reference-style
                        :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0] :elem :O} 3 {:pos [25 4.5] :elem :O}}
                        :bonds {4 {:nodes #{1 2} :ends [1 2] :order 2 :double-side 0}})
        arrow (m/with-arrow-anchors {:kind :arrow :from [2 -3] :to [32 7]}
                                   {:from {:item [:bonds 4] :fraction 0.14}})
        marks (drawing/arrow-paint-regions document arrow)]
    (is (contains? (drawing/atom-label-contact document marks #{} #{3}) 3))
    (is (= #{[:bonds 4] [:nodes 2]} (mechanism-arrows/obstructions document arrow)))
    (is (= #{[:nodes 2]} (mechanism-arrows/obstructions document arrow {:candidates {:nodes #{2 3}}})))
    (is (= #{[:bonds 4]} (mechanism-arrows/obstructions document arrow {:candidates {:bonds #{4}}})))))

(deftest a-chem-draw-resave-keeps-a-near-junction-pi-attachment
  (let [before (cdxml/read (fs/readFileSync "test/fixtures/transfer/mechanism-pi-junction.cdxml" "utf8"))
        after (-> (fs/readFileSync "test/fixtures/native/mechanism-pi-junction.cdx") cdx/read chemdraw/read)
        arrow #(first (filter (comp #{:arrow} :kind) (vals (:objects %))))
        source (arrow before)
        restored (arrow after)
        anchors (mapv #(get-in % [:anchors :from]) [source restored])]
    (is (= 3 (count (:bonds before)) (count (:bonds after))))
    (is (= [:bonds 3] (:item (first anchors)) (:item (peek anchors))))
    (is (near? (:fraction (first anchors)) (:fraction (peek anchors))))
    (is (every? #(< (v/distance (source %) (restored %)) 0.008) [:from :to]))
    (is (empty? (mechanism-arrows/obstructions after restored)))))

(deftest arrow-presets-keep-chemical-direction-when-changing-to-retrosynthesis
  (let [arrow (assoc (editor/arrow-draft :normal [72 80] [170 80])
                     :control [96 65] :control2 [145 63] :line-type :dash :style {:color "#1F8688"})
        step {:id 6 :reactants [[1]] :products [[2]] :arrows [3]
              :above [{:object 4}] :atom-map [[1 2]] :manual-map [[1 2]]}
        document (assoc m/blank :nodes {1 {:pos [52 80] :elem :O} 2 {:pos [191 80] :elem :O}}
                        :objects {3 arrow 4 {:kind :text :pos [104 48] :text "EtOH"}}
                        :schemes {5 [step]})
        retro (reaction-geometry/set-arrow-type document 3 :retrosynthetic)
        equilibrium (reaction-geometry/set-arrow-type retro 3 :equilibrium)
        changed (get-in retro [:objects 3])
        paired (get-in equilibrium [:objects 3])]
    (is (= (:schemes document) (:schemes retro) (:schemes equilibrium)))
    (is (= (curves/reverse-path (arrows/path arrow)) (arrows/path changed)))
    (is (= (arrows/path arrow) (arrows/path paired)))
    (is (= (:style arrow) (:style changed) (:style paired)))
    (is (= :dash (:line-type changed) (:line-type paired)))
    (is (= [:half-left :half-left] ((juxt arrows/head-shape arrows/tail-shape) paired)))
    (is (thrown-with-msg? js/Error #"style is unavailable" (reaction-geometry/set-arrow-type document 3 :fishhook)))
    (let [free (dissoc document :schemes)
          anchored (assoc-in free [:objects 3 :anchors :from] {:item [:nodes 1]})]
      (is (= (arrows/path arrow) (arrows/path (get-in (reaction-geometry/set-arrow-type free 3 :retrosynthetic) [:objects 3]))))
      (is (thrown-with-msg? js/Error #"style is unavailable" (reaction-geometry/set-arrow-type anchored 3 :equilibrium))))))

(deftest arrow-paint-uses-the-current-document-line-width
  (let [arrow {:kind :arrow :from [0 0] :to [40 0] :head :none}
        narrow (assoc-in m/blank [:style :line-width] 1)
        wide (assoc-in narrow [:style :line-width] 6)
        obstacle {:box [8 2 10 2.5]}
        contact? (fn [document]
                   (boolean (some #(drawing/ink-contact? % obstacle)
                                  (drawing/arrow-paint-regions document arrow))))]
    (is (= [false true false] (mapv contact? [narrow wide narrow])))))

(def attached-arrow-drawing
  (merge m/blank
         {:nodes {1 {:pos [0 0] :elem :O} 2 {:pos [10 5]} 3 {:pos [30 5]}}
          :bonds {4 {:nodes #{2 3} :ends [2 3] :order 2}}
          :objects {5 (arrows/set-handle {:kind :arrow :arrow-type :normal :from [4 -1] :to [18 3]
                                         :anchors {:from {:item [:nodes 1]} :to {:item [:bonds 4] :fraction 0.4}}}
                                        :bend [11 -4])}}))

(deftest both-equilibrium-shafts-and-heads-reflect-with-their-arrow
  (let [style m/reference-style
        base {:kind :arrow :arrow-type :equilibrium :from [40 60] :to [140 85]
              :equilibrium-ratio 2.4 :shaft-spacing 5.7
              :head :half-left :tail :half-right :no-go :cross}
        ink (fn [arrow]
              (let [{:keys [shafts heads]} (arrows/layout arrow style)]
                (mapv #(vec (mapcat identity %)) (concat (map :path shafts) (map :contour heads)))))
        decoration (fn [arrow] (mapcat identity (mapcat identity (:decoration (arrows/layout arrow style)))))]
    (doseq [arrow [base
                   (assoc base :line-type :wavy)
                   (arrows/set-handle base :bend [96 45])
                   (assoc base :control [65 30] :control2 [110 158])]
            reflect [(fn [[x y]] [(- 170 x) y]) (fn [[x y]] [x (- 150 y)])]]
      (let [mirrored (m/transform-object arrow reflect)
            expected (mapv #(mapv reflect %) (ink arrow))
            actual (ink mirrored)
            marks (decoration mirrored)]
        (is (= (reflect (:from arrow)) (:from mirrored)))
        (is (= (reflect (:to arrow)) (:to mirrored)))
        (is (= (:equilibrium-ratio arrow) (:equilibrium-ratio mirrored)))
        (is (= [:half-right :half-left] ((juxt :head :tail) mirrored)))
        (is (= (mapv count expected) (mapv count actual)))
        (is (every? true? (map near-point? (mapcat identity expected) (mapcat identity actual))))
        (is (every? (fn [point] (some #(near-point? point %) marks)) (map reflect (decoration arrow))))
        (is (= arrow (m/transform-object mirrored reflect)))))))

(deftest mechanism-ends-follow-their-targets-through-edits
  (let [document attached-arrow-drawing
        original (get-in document [:objects 5])
        move #(v/translate % [3 -7])
        arrow #(get-in % [:objects 5])
        moved (arrow (m/transform-selection document #{[:nodes 1]} move))
        pivoted (arrow (m/transform-selection document #{[:nodes 3]} #(v/translate % [0 10])))
        reflect (fn [[x y]] [(- x) y])
        mirrored (arrow (m/transform-selection document #{[:nodes 1] [:bonds 4]} reflect))
        independent (arrow (m/transform-selection document #{[:objects 5]} move))
        [copy _ ids] (m/append-document document document [40 10])]
    (is (= (move (:from original)) (:from moved)))
    (is (= (:to original) (:to moved)))
    (is (= (:anchors original) (:anchors moved)))
    (is (near? (get-in original [:arc :angle]) (get-in moved [:arc :angle])))
    (is (near-point? (v/translate [18 9] (v/normalize [10 -20] 2)) (:to pivoted)))
    (is (= (m/transform-object original reflect) mirrored))
    (is (= original (arrow (m/transform-selection document #{[:objects 5]} identity))))
    (is (nil? (:anchors independent)))
    (is (nil? (:anchors (arrow (m/selected-document document #{[:objects 5]})))))
    (is (= {:to (get-in original [:anchors :to])}
           (:anchors (arrow (m/delete-selection document #{[:nodes 1]})))))
    (is (= {:from {:item [:nodes (ids [:nodes 1])]}
            :to {:item [:bonds (ids [:bonds 4])] :fraction 0.4}}
           (get-in copy [:objects (ids [:objects 5]) :anchors])))
    (is (= (get-in original [:anchors :from]) (get-in (arrows/reverse-direction original) [:anchors :to])))))

(deftest mechanism-attachments-survive-editable-formats
  (doseq [[write read] [[native/write native/read] [svg/write svg/read] [cdxml/write cdxml/read]
                        [chemdraw/write-binary (comp chemdraw/read cdx/read)]]]
    (let [loaded (read (write attached-arrow-drawing))
          anchor (get-in loaded [:objects 5 :anchors])
          deleted (read (write (m/delete-selection loaded #{[:nodes 1]})))]
      (is (= [:nodes 1] (get-in anchor [:from :item])))
      (is (= [:bonds 4] (get-in anchor [:to :item])))
      (is (near? 0.4 (get-in anchor [:to :fraction])))
      (is (nil? (get-in deleted [:objects 5 :anchors :from])))
      (is (= [:bonds 4] (get-in deleted [:objects 5 :anchors :to :item]))))))

(deftest widening-attached-bond-ink-refits-only-that-arrow-end
  (let [base attached-arrow-drawing
        original (get-in base [:objects 5])
        wide (assoc-in base [:bonds 4 :style :bond-spacing-abs] 6)
        edited (mechanism-arrows/reflow-edited-ink base wide)
        refitted (get-in edited [:objects 5])
        narrowed (mechanism-arrows/reflow-edited-ink edited (assoc edited :bonds (:bonds base)))
        slim (get-in narrowed [:objects 5])]
    (is (= (:from original) (:from refitted) (:from slim)))
    (is (= 18 (first (:to refitted)) (first (:to slim))))
    (is (< (second (:to refitted)) (second (:to original))))
    (is (< (second (:to refitted)) (second (:to slim))))
    (is (= (:anchors original) (:anchors refitted) (:anchors slim)))
    (is (near? (get-in original [:arc :angle]) (get-in refitted [:arc :angle])))))

(deftest transforming-two-attachments-uses-the-same-clearance-for-either-anchor-order
  (let [drawing (assoc m/blank :nodes {1 {:pos [24 80] :elem :O :isotope 18}
                                      2 {:pos [82 83] :elem :N :isotope 15}})
        tail (mechanism-arrows/atom-contact drawing [:nodes 1])
        head (mechanism-arrows/atom-contact drawing [:nodes 2])
        arc (arrows/set-handle {:kind :arrow :arrow-type :normal :from [24 80] :to [82 83]} :bend [48 68])
        selection #{[:nodes 1] [:nodes 2]}]
    (doseq [arrow [arc (arrows/editable-bezier arc true)]]
      (let [tailed (mechanism-arrows/attach-end drawing arrow :from tail)
            arrow (mechanism-arrows/attach-end drawing tailed :to head)
            {:keys [from to]} (:anchors arrow)
            first-tail (assoc-in drawing [:objects 3] (assoc arrow :anchors (array-map :from from :to to)))
            first-head (assoc-in drawing [:objects 3] (assoc arrow :anchors (array-map :to to :from from)))
            scale #(get-in (arrange/scale % selection 0.54 [54 81]) [:objects 3])
            fitted (scale first-tail)
            other (scale first-head)]
        (is (< (v/distance (:from fitted) (:from other)) 0.0001) (str (:from fitted) " vs " (:from other)))
        (is (< (v/distance (:to fitted) (:to other)) 0.0001) (str (:to fitted) " vs " (:to other)))
        (is (not= (select-keys arrow [:from :to]) (select-keys fitted [:from :to])))
        (is (= (:anchors arrow) (:anchors fitted) (:anchors other)))))))

(deftest scaling-protects-mechanism-attachments-to-painted-bonds
  (let [document (-> (assoc m/blank :nodes {1 {:pos [50 80]} 2 {:pos [50 60] :elem :O :isotope 18}
                                           3 {:pos [110 80]} 4 {:pos [110 60] :elem :O :isotope 17}})
                     (m/connect 1 2 {:order 2})
                     (m/connect 3 4 {:order 2}))
        from {:item [:bonds 5] :fraction 0.5}
        to {:item [:bonds 6] :fraction 0.5}
        curve (arrows/set-handle {:kind :arrow :arrow-type :normal :from [52 70] :to [108 70]} :bend [80 63])
        tailed (mechanism-arrows/attach-end document curve :from (mechanism-arrows/attached-contact document (:from curve) from))
        fitted (mechanism-arrows/attach-end document tailed :to (mechanism-arrows/attached-contact document (:to tailed) to))
        drawing (assoc-in document [:objects 7] fitted)
        items (m/all-items drawing)
        scaled (arrange/scale drawing items 0.7 [80 70] {:allow-overlap? true})]
    (is (= {:from from :to to} (:anchors fitted) (get-in scaled [:objects 7 :anchors])))
    (is (thrown-with-msg? js/Error #"The mechanism arrow would cross an atom label"
                          (arrange/scale drawing items 0.7 [80 70])))
    (is (thrown-with-msg? js/Error #"Leave more space" (arrange/scale drawing items 0.02 [80 70])))
    (is (thrown-with-msg? js/Error #"Leave more space" (arrange/transform drawing items {:factor 0.02})))))

(deftest nudging-toward-a-fixed-arrow-end-keeps-the-last-clear-position
  (let [drawing (assoc-in attached-arrow-drawing [:nodes 1 :pos 1] 3)
        state (assoc (editor/create drawing) :selection #{[:nodes 1]})
        blocked (editor/nudge state "ArrowRight" [18 0] false)
        first-step (editor/nudge state "ArrowRight" [4 0] false)
        edge (editor/nudge first-step "ArrowRight" [14 0] true)
        finished (editor/finish-nudge edge)]
    (is (= drawing (editor/document blocked) (editor/document (editor/finish-nudge blocked))))
    (is (str/includes? (:message blocked) "Leave more space"))
    (is (= [4 3] (get-in (editor/document edge) [:nodes 1 :pos])))
    (is (= (editor/document first-step) (editor/document edge) (editor/document finished)))
    (is (str/includes? (:message edge) "Leave more space"))
    (is (= drawing (editor/document (editor/undo finished))))))

(deftest chemdraw-resaved-mechanism-attachments-resolve-renumbered-arrows
  (let [path "test/fixtures/native/mechanism-attachments-roundtrip"]
    (doseq [document [(cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
                      (-> (fs/readFileSync (str path ".cdx")) cdx/read chemdraw/read)]]
      (let [arrows (:objects document)
            moved (:objects (m/transform-selection document #{[:bonds 10]} #(v/translate % [-12 -2])))]
        (is (= #{18 19} (set (keys arrows))))
        (is (= {:from {:item [:nodes 9]} :to {:item [:nodes 1]}} (get-in arrows [18 :anchors])))
        (is (= [:bonds 3] (get-in arrows [19 :anchors :from :item])))
        (is (near? 0.5 (get-in arrows [19 :anchors :from :fraction])))
        (is (= [:nodes 2] (get-in arrows [19 :anchors :to :item])))
        (is (= (v/translate (get-in arrows [18 :from]) [-12 -2]) (get-in moved [18 :from])))
        (is (= (arrows 19) (moved 19)))))))

(deftest native-resave-cannot-turn-an-explicit-standalone-arrow-into-a-reaction
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/mechanism-label-reflow.cdx"))
        native (chemdraw/read tree)
        [id arrow] (first (:objects native))
        product (vec (sort (keys (:nodes native))))
        authored (assoc native :schemes {30 [{:id 31 :arrows [id] :reactants [] :products [product]}]})
        authored-roundtrip (chemdraw/read (chemdraw/write authored))]
    (is (= 1 (count (filter #(= 0x800e (:tag %)) (source/objects tree)))))
    (is (empty? (:schemes native)))
    (is (= {:to {:item [:nodes 2]}} (:anchors arrow)))
    (is (near? 87.2 (get-in arrow [:arc :angle])))
    (is (not-any? #(#{0x800d 0x800e} (:tag %)) (source/objects (chemdraw/write native))))
    (is (= [product] (get-in authored-roundtrip [:schemes 30 0 :products])))
    (is (= (:anchors arrow) (get-in authored-roundtrip [:objects id :anchors])))))

(deftest native-resave-keeps-an-unchanged-partly-detached-arrow-standalone
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/erased-mechanism.cdx"))
        document (chemdraw/read tree)
        [arrow] (vals (:objects document))
        moved (-> tree
                  (assoc-in (conj (:cdx-path arrow) :properties 0x207)
                            (chemdraw/point3 (v/translate (:to arrow) [1 0])))
                  chemdraw/read)]
    (is (= 1 (count (filter #(= 0x800e (:tag %)) (source/objects tree)))))
    (is (empty? (:schemes document)))
    (is (= {:to {:item [:nodes 4]}} (:anchors arrow)))
    (is (= [:circle-minus] (mapv :symbol (get-in document [:nodes 2 :chemical-symbols]))))
    (is (not-any? #(#{0x800d 0x800e} (:tag %)) (source/objects (chemdraw/write document))))
    (is (= 1 (count (:schemes moved))))))

(deftest adding-a-substituent-refits-the-overlapping-arrowhead
  (let [crowded (-> (fs/readFileSync "test/fixtures/native/erased-mechanism.cdx") cdx/read chemdraw/read)
        sparse (update crowded :bonds dissoc 10)
        fitted (mechanism-arrows/reflow-edited-ink sparse crowded)
        [old] (vals (:objects sparse))
        [arrow] (vals (:objects fitted))
        atom (get-in crowded [:nodes 4 :pos])]
    (is (not (near-point? (:to old) (:to arrow))))
    (is (< (v/distance atom (:to arrow)) (/ (get-in crowded [:style :bond-length]) 2)))
    (is (= (:from old) (:from arrow)))
    (is (= (:anchors old) (:anchors arrow)))
    (is (= (:nodes crowded) (:nodes fitted)))
    (is (= (:bonds crowded) (:bonds fitted)))
    (is (= arrow (mechanism-arrows/fit-attached-heads fitted arrow)))))

(deftest cubic-geometry-and-bounds
  (let [arch [[0 0] [0 10] [10 10] [10 0]]
        [a b] (curves/split arch 0.3)
        points (curves/bounds-points [arch])]
    (is (near-point? [5 7.5] (curves/at arch 0.5)))
    (is (near-point? (curves/at arch 0.15) (curves/at a 0.5)))
    (is (near-point? (curves/at arch 0.65) (curves/at b 0.5)))
    (is (near? 7.5 (apply max (map second points))))))

(deftest curved-arrow-hit-testing-follows-the-curve
  (let [object {:kind :arrow :from [0 0] :control [40 80] :to [80 0]}
        document (assoc m/blank :objects {1 object})]
    (is (= [:objects 1] (editor/hit document [40 40] 2)))
    (is (nil? (editor/hit document [40 0] 2)))
    (is (> (nth (drawing/bounds document) 3) 39))))

(deftest dashed-arrow-picking-respects-butt-caps-and-curve-length
  (let [arrow {:kind :arrow :from [0 0] :to [80 0] :arrow-type :none :line-type :dash
               :style {:hash-spacing 4 :line-width 3}}
        hit (fn [shape point] (editor/hit (assoc m/blank :objects {1 shape}) point 0.1))
        curved (assoc arrow :control [40 55])
        path (arrows/path curved)
        lengths (curves/cumulative-lengths path)
        at #(curves/point path (curves/length-parameter lengths %))]
    (is (= [:objects 1] (hit arrow [3.95 0])))
    (is (nil? (hit arrow [4.25 0])) "The shaft ends at the dash's butt cap")
    (is (nil? (hit arrow [7.75 0])))
    (is (= [:objects 1] (hit arrow [8.05 0])))
    (is (= [:objects 1] (hit curved (at 10))))
    (is (nil? (hit curved (at 14))))))

(deftest dashed-shafts-start-with-ink-at-the-head-in-either-direction
  (doseq [arrow-type [:normal :fishhook :equilibrium]
          bend [nil [52 72] [52 89]]
          :let [from [42 80] to [61 80]
                arrow (assoc (editor/arrow-draft arrow-type from to) :line-type :dash)
                arrow (cond-> arrow bend (assoc :arc (arrows/arc-through from bend to)))
                document (assoc m/blank :objects {1 arrow})
                style (drawing/style document arrow)]
          {:keys [path dash-length]} (filter :dash-length (arrows/ink-paths arrow style))]
    (let [lengths (curves/cumulative-lengths path)
          at #(curves/point path (curves/length-parameter lengths %))]
      (is (= [:objects 1] (editor/hit document (at (* 0.5 dash-length)) 0.06)))
      (is (nil? (editor/hit document (at (* 1.5 dash-length)) 0.06))))))

(deftest dashed-arrow-phase-survives-native-curve-group-transfer
  (let [arrow (assoc (editor/arrow-draft :normal [40 60] [72 60]) :line-type :dash)
        fixtures [(assoc arrow :arc (arrows/arc-through (:from arrow) [56 69] (:to arrow)))
                  (assoc arrow :head :none :tail :full)
                  (assoc arrow :head :none :tail :full
                         :arc (arrows/arc-through (:from arrow) [56 51] (:to arrow)))
                  (assoc arrow :control [57 35] :control2 [65 75])]]
    (doseq [arrow fixtures
            :let [document (assoc m/blank :objects {1 arrow})
                  painted-start #(-> (filter :dash-length (arrows/ink-paths % (drawing/style document %)))
                                     first :path ffirst)
                  tree (chemdraw/write-for-transfer document)
                  [part] (:children (first (filter arrow-curves/group? (source/objects tree))))
                  written (arrow-curves/unpacked-path part)]]
      (is (near-point? (painted-start arrow) (ffirst written)))
      (doseq [reopened [(cdxml/read (cdxml/write-for-transfer document))
                        (chemdraw/read (cdx/read (chemdraw/write-binary document)))]]
        (let [reopened (get-in reopened [:objects 1])]
          (is (= [:arrow :dash (arrows/head-shape arrow) (arrows/tail-shape arrow)]
                 ((juxt :kind :line-type arrows/head-shape arrows/tail-shape) reopened)))
          (is (< (v/distance (painted-start arrow) (painted-start reopened)) 0.01)))))))

(defn dashed-shafts [document arrow]
  (filter :dash-length (arrows/ink-paths arrow (drawing/style document arrow))))

(deftest imported-dashes-start-where-chemdraw-paints-them
  (doseq [[name shaft-count] [["dashed-arrow-phase" 12] ["dashed-arc-orders" 9]]
          :let [document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                native (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
                native-shafts (filter #(.hasAttribute % "stroke-dasharray")
                                      (array-seq (.getElementsByTagName native "path")))
                native-point (fn [coordinates] (mapv #(* 0.05 (js/Number %)) coordinates))
                shafts (mapcat (fn [[_ arrow]] (dashed-shafts document arrow))
                               (sort-by key (:objects document)))]]
    (is (= shaft-count (count shafts) (count native-shafts)))
    (doseq [[{:keys [path dash-length]} native-shaft] (map vector shafts native-shafts)]
      (let [numbers (re-seq #"-?\d+(?:\.\d+)?" (.getAttribute native-shaft "d"))
            native-start (native-point (take 2 numbers))
            native-end (native-point (take-last 2 numbers))
            start (ffirst path)
            end (peek (peek path))]
        (is (< (v/distance native-start start) (v/distance native-start end)) name)
        (is (< (v/distance native-end end) (v/distance native-end start)) name)
        (is (< (abs (- (* 0.05 (js/Number (.getAttribute native-shaft "stroke-dasharray"))) dash-length))
               0.025))))))

(deftest imported-dash-positions-survive-editing-and-native-transfer
  (let [fixture (fs/readFileSync "test/fixtures/transfer/dashed-arrow-phase.cdxml" "utf8")
        document (cdxml/read fixture)
        arrow (get-in document [:objects 4])
        opposite (-> arrow (arrows/set-handle :bend [64 101]) (assoc-in [:style :hash-spacing] 6))
        edited (assoc-in document [:objects 4] opposite)
        painted-start (fn [doc mark] (-> (dashed-shafts doc mark) first :path ffirst))
        exported (chemdraw/write-for-transfer edited)
        group (first (filter arrow-curves/group? (source/objects exported)))]
    (is (pos? (get-in arrow [:arc :angle])))
    (is (neg? (get-in opposite [:arc :angle])))
    (is (= (:from opposite) (painted-start edited opposite)))
    (is (= 6 (cdx/read-coordinate (get-in group [:children 0 :properties 0x809]))))
    (doseq [reopened [(cdxml/read (cdxml/write-for-transfer edited))
                      (chemdraw/read (cdx/read (chemdraw/write-binary edited)))]]
      (let [restored (get-in reopened [:objects 4])]
        (is (= [:start] (:dash-starts restored)))
        (is (near? 6 (:dash-length (first (dashed-shafts reopened restored)))))
        (is (near-point? (painted-start edited opposite) (painted-start reopened restored)))))))

(deftest arrowheads-and-equilibrium-shafts-have-real-bounds
  (let [object {:kind :arrow :from [0 0] :to [50 0] :arrow-type :equilibrium
                :head :half-left :tail :half-left :shaft-spacing 3 :equilibrium-ratio 3}
        {:keys [shafts heads]} (arrows/layout object m/default-style)
        points (arrows/bounds-points object m/default-style)]
    (is (= 2 (count shafts)))
    (is (= 2 (count heads)))
    (is (< (curves/length (:path (second shafts))) (* 0.34 (curves/length (:path (first shafts))))))
    (is (< (apply min (map second points)) -3))
    (is (> (apply max (map second points)) 3))))

(deftest a-shared-arrow-uses-the-current-drawing-style
  (let [arrow {:kind :arrow :from [0 0] :to [64 0] :line-type :wavy :head :none}
        document (assoc m/blank :objects {1 arrow})
        heavier (assoc-in document [:style :bold-width] 4)
        wave (fn [doc] (get-in (arrows/layout arrow (drawing/style doc arrow)) [:shafts 0 :path]))
        original (wave document)
        changed (wave heavier)]
    (is (< (apply max (map second (curves/bounds-points original)))
           (apply max (map second (curves/bounds-points changed)))))
    (is (= original (wave document)))))

(deftest tight-arcs-reserve-room-for-the-shaft
  (doseq [y [-7 7]
          head-type [:normal :both]]
    (let [from [0 0] to [6 0] bend [3 y]
          arrow {:kind :arrow :arrow-type head-type :from from :to to :arc (arrows/arc-through from bend to)}
          {:keys [heads shafts]} (arrows/layout arrow m/default-style)
          length (curves/length (:path (first shafts)))]
      (is (= (if (= head-type :both) 2 1) (count heads)))
      (is (> length (:line-width m/default-style)))
      (is (< length (curves/length (arrows/path arrow)))))))

(deftest curved-equilibrium-shafts-follow-the-bend-with-even-spacing
  (let [from [0 0] to [100 0] bend [50 -27]
        arc (arrows/arc-through from bend to)
        object {:kind :arrow :arrow-type :equilibrium :from from :to to :arc arc :shaft-spacing 4}
        radius (v/distance (:center arc) from)
        forward (arrows/layout (assoc object :equilibrium-ratio 3) m/default-style)
        reverse (arrows/layout (assoc object :equilibrium-ratio (/ 1 3)) m/default-style)
        lengths (fn [layout] (mapv #(curves/length (:path %)) (:shafts layout)))
        [a b] (lengths forward)
        [c d] (lengths reverse)]
    (is (= 2 (count (:heads forward)) (count (:heads reverse))))
    (is (> (count (get-in forward [:shafts 0 :path])) 1))
    (doseq [layout [forward reverse]
            [shaft offset] (map vector (:shafts layout) [2 -2])
            point (map first (:path shaft))]
      (is (< (abs (- (+ radius offset) (v/distance (:center arc) point))) 0.001)))
    (is (< b (* 0.35 a)))
    (is (< c (* 0.35 d)))
    (is (< (apply min (map second (curves/bounds-points (get-in forward [:shafts 0 :path])))) -28))))

(deftest shallow-arcs-keep-full-size-heads-through-straight
  (doseq [type [:normal :fishhook :equilibrium]
          span [40 80 120]
          :let [object (editor/arrow-draft type [0 0] [span 0])
                head-widths (fn [arrow]
                              (mapv (fn [{:keys [contour]}]
                                      (let [xs (map first (curves/bounds-points contour))]
                                        (- (apply max xs) (apply min xs))))
                                    (:heads (arrows/layout arrow m/reference-style))))
                straight (head-widths object)]
          angle [-5.7 -3 -1.5 -0.75 -0.15 0.15 0.75 1.5 3 5.7]
          :let [arc (arrows/fit-arc-sweep object angle)
                bent (head-widths (assoc object :arc arc))]]
    (is (= (count straight) (count bent)))
    (is (every? #(<= 0.87 % 1.16) (map / bent straight)) (str type " at " span " pt and " angle "°: " bent))))

(defn- full-head-covers-cap? [{:keys [contour]} path width]
  (when-let [segment (peek path)]
    (let [edges (partition 2 1 (curves/samples contour))
          cap (peek segment)
          across (arrows/normal (v/normalize (curves/direction segment 1) width))]
      (every? (fn [fraction]
                (let [point (v/translate cap (v/scale across fraction))]
                  (or (v/inside-polygon? edges point)
                      (some (fn [[a b]] (<= (v/distance-line-section a b point) 0.026)) edges))))
              [-0.49 -0.25 0 0.25 0.49]))))

(deftest full-heads-cover-curved-shaft-caps
  (doseq [[type span] (concat (map #(vector :normal %) [12 20 34]) [[:both 20] [:both 34]])
          rise [-1 -0.5 -0.25 0.25 0.5 1]
          curve [:arc :bezier]
          width [(:line-width m/reference-style) 2 3]
          :let [from [0 0] to [span 0] bend [(/ span 2) (* span rise)]
                style (assoc (arrows/head-style m/reference-style) :line-width width)
                draft (editor/arrow-draft type from to)
                object (if (= curve :arc) (assoc draft :arc (arrows/arc-through from bend to))
                           (assoc draft :control bend))
                {:keys [heads shafts]} (arrows/layout object style)
                shaft (:path (first shafts))]
          [head path] (map vector heads [shaft (curves/reverse-path shaft)])]
    (is (full-head-covers-cap? head path width)
        (str type " " curve " " span "pt, rise " rise ", width " width))))

(deftest full-heads-cover-both-curved-equilibrium-shafts
  (doseq [span [20 36 58]
          angle [-175 -90 -45 45 90 175]
          curve [:arc :bezier]
          ratio [0.55 1 1.8]
          width [(:line-width m/reference-style) 2 3]
          :let [style (assoc (arrows/head-style m/reference-style) :line-width width)
                draft (-> (editor/arrow-draft :equilibrium [0 0] [span 0])
                          (assoc :head :full :tail :full :shaft-spacing 8 :equilibrium-ratio ratio))
                object (if (= curve :arc) (assoc draft :arc (arrows/fit-arc-sweep draft angle))
                           (assoc draft :control [(/ span 2) (* span (/ angle -160))]))
                {:keys [heads shafts]} (arrows/layout object style)]]
    (is (= 2 (count heads) (count shafts)))
    (is (every? true? (map (fn [head shaft] (full-head-covers-cap? head (:path shaft) width)) heads shafts))
        (str curve " " span "pt, bend " angle "°, ratio " ratio ", width " width))))

(deftest single-barbs-meet-the-painted-edge-of-the-shaft
  (doseq [shape [:half-left :half-right]
          bend [nil [63 114] [63 170]]
          end [:head :tail]
          :let [from [45 141] to [81 141]
                object (assoc (editor/arrow-draft :normal from to) :head :none :tail :none end shape)
                object (cond-> object bend (assoc :arc (arrows/arc-through from bend to)))
                style m/reference-style
                {:keys [heads shafts]} (arrows/layout object style)
                {contour :contour joined? :joined?} (first heads)
                shaft (:path (first shafts))
                shaft (if (= end :tail) (curves/reverse-path shaft) shaft)
                cap (peek (peek shaft))
                tangent (v/normalize (curves/direction (peek shaft) 1) 1)
                tip (ffirst contour) back (peek (second contour)) wing (peek (first contour))
                direction (v/normalize (v/displacement back tip) 1)
                normal (arrows/normal direction)
                side (js/Math.sign (v/inner-product normal (v/displacement back wing)))
                edge (v/translate cap (v/scale normal (* -0.5 side (:line-width style))))]]
    (is joined?)
    (is (near-point? tangent direction))
    (is (< (abs (v/inner-product normal (v/displacement back edge))) 1e-8))
    (is (pos? (v/inner-product direction (v/displacement back edge))))))

(deftest both-curved-equilibrium-barbs-cover-their-shaft-caps
  (doseq [angle [-178 -90 90 178]
          ratio [0.5 1 2]
          :let [style m/reference-style
                arrow (editor/arrow-draft :equilibrium [76 108] [113 108])
                object (assoc arrow :arc (arrows/fit-arc-sweep arrow angle) :equilibrium-ratio ratio)
                {:keys [heads shafts]} (arrows/layout object style)]
          [{:keys [contour joined?]} {:keys [path]}] (map vector heads shafts)]
    (let [shaft-end (peek path)
          tangent (v/normalize (curves/direction shaft-end 1) 1)
          across (arrows/normal tangent)
          cap (peek shaft-end)
          flat (v/normalize (v/displacement (peek (second contour)) (ffirst contour)) 1)
          edges (partition 2 1 (curves/samples contour))
          half-width (/ (:line-width style) 2)]
      (is joined?)
      (is (near-point? tangent flat))
      (is (near? half-width (abs (v/inner-product across (v/displacement (peek (second contour)) cap)))))
      (is (every? #(v/inside-polygon? edges (v/translate cap (v/scale across (* % half-width))))
                  [-0.9 -0.5 0 0.5 0.9])))))

(deftest long-and-nearly-straight-arcs-use-bounded-native-geometry
  (doseq [[type span angle rotation]
          [[:normal 400 -0.458 0] [:normal 400 0.458 37] [:fishhook 100 -0.02 -18]
           [:equilibrium 400 -0.458 0] [:equilibrium 400 0.458 -26]]
          :let [from [100 140]
                to (v/translate from (v/rotate-degrees [span 0] rotation))
                arrow (editor/arrow-draft type from to)]]
    (let [arrow (assoc arrow :arc (arrows/fit-arc-sweep arrow angle))
          document (assoc m/blank :objects {1 arrow})
          geometry (arc/export-arc arrow)
          xml (cdxml/write document)
          cdx-tree (cdx/read (chemdraw/write-binary document))
          binary (chemdraw/read cdx-tree)
          transfer (cdxml/read (cdxml/write-for-transfer document))
          placed (get-in (chemdraw/place-on-page document) [:objects 1])
          {:keys [shafts heads]} (arrows/layout placed (drawing/style document placed))
          expected (concat (map :path shafts) (map :contour heads))]
      (is (nil? (arc/native-arc arrow)))
      (is (arc/tagged? (:tag geometry)))
      (is (every? #(<= -32768 % 32767.99998) (mapcat (:arc geometry) arc/axis-keys)))
      (doseq [tree [cdx-tree (get-in transfer [:cdx-source :tree])]
              :let [groups (filter arrow-curves/group? (source/objects tree))
                    visible (filter #(= 0x8008 (:tag %)) (:children (first groups)))]]
        (is (= 1 (count groups)))
        (is (= (count visible) (count expected)))
        (doseq [[native path] (map vector visible expected)
                :let [points (mapv #(cdx/read-point (vec %))
                                   (partition 8 (drop 2 (get-in native [:properties 0xa23]))))
                      actual (mapv vec (partition 4 3 (subvec points 1 (dec (count points)))))]]
          (is (= (count actual) (count path)))
          (is (every? true? (map near-point? (mapcat identity actual) (mapcat identity path))))))
      (doseq [reopened [(cdxml/read xml) transfer binary]
              :let [after (get-in reopened [:objects 1])
                    delta (v/displacement (:from arrow) (:from after))]]
        (is (near? angle (get-in after [:arc :angle])))
        (is (= (arrows/head-shape arrow) (arrows/head-shape after)))
        (is (= (arrows/tail-shape arrow) (arrows/tail-shape after)))
        (is (some #(= :bend (:key %)) (arrows/handles after)))
        (is (every? #(near-point? (v/translate (curves/point (arrows/path arrow) %) delta)
                                  (curves/point (arrows/path after) %))
                    [0 0.25 0.5 0.75 1]))))))

(deftest a-long-shallow-arc-group-retains-the-linked-step-and-condition
  (let [arrow (editor/arrow-draft :equilibrium [80 100] [480 100])
        bent (assoc arrow :arc (arrows/fit-arc-sweep arrow -0.458))
        drawing (assoc m/blank
                       :nodes {1 {:pos [50 100] :elem :O} 2 {:pos [515 100] :elem :O}}
                       :objects {3 bent 4 {:kind :text :pos [280 79] :text "H₂O" :text-anchor "middle"}})
        [document scheme] (reactions/save-scheme drawing nil [{:reactants [[1]] :products [[2]] :arrows [3]
                                                             :above [{:object 4}] :manual-map [[1 2]]}])]
    (doseq [result [(cdxml/read (cdxml/write-for-transfer document))
                    (chemdraw/read (cdx/read (chemdraw/write-binary document)))]
            :let [tree (get-in result [:cdx-source :tree])
                  group (first (filter arrow-curves/group? (source/objects tree)))
                  step (first (filter #(= 0x800e (:tag %)) (source/objects tree)))]]
      (is (= [3] (get-in result [:schemes scheme 0 :arrows])))
      (is (= (get-in document [:schemes scheme]) (get-in result [:schemes scheme])))
      (is (= "H2O" (get-in result [:objects 4 :text])))
      (is (= [["H" 0] ["2" 32] ["O" 0]] (mapv (juxt :text :face) (get-in result [:objects 4 :runs]))))
      (is (= 1 (count (filter #(= :arrow (:kind %)) (vals (:objects result))))))
      (is (= (vec (arrow-curves/carrier-ids group)) (native-reactions/native-ids step :arrows)))
      (is (near? -0.458 (get-in result [:objects 3 :arc :angle]))))))

(deftest projected-arrow-controls-outside-native-range-report-an-export-error
  (let [arrow (editor/arrow-draft :equilibrium [33000 100] [33400 100])
        document (assoc m/blank :objects {1 (assoc arrow :arc (arrows/fit-arc-sweep arrow -0.458))})]
    (is (thrown-with-msg? js/Error #"beyond ChemDraw's coordinate range"
                          (chemdraw/write-binary document)))
    (is (thrown-with-msg? js/Error #"beyond ChemDraw's coordinate range"
                          (cdxml/write-for-transfer document)))))

(deftest native-curve-edits-take-precedence-over-the-saved-original
  (let [arrow (editor/arrow-draft :normal [100 140] [500 140])
        document (assoc m/blank :objects {1 (assoc arrow :arc (arrows/fit-arc-sweep arrow -0.458))})
        original (cdxml/write document)
        edited (str/replace original "AngularSize=\"-4\"" "AngularSize=\"-5\"")
        reopened (cdxml/read edited)]
    (is (not= original edited))
    (is (= -5 (get-in reopened [:objects 1 :arc :angle])))))

(deftest editing-an-equilibrium-pair-preserves-the-arc-and-undoes-once
  (let [object {:kind :arrow :arrow-type :equilibrium :from [10 80] :to [90 80]}
        base (assoc m/blank :objects {1 object})
        selected (assoc (editor/create base) :selection #{[:objects 1]})
        drag (-> selected (editor/pointer-down [50 80] {}) (editor/pointer-up [50 56] {}))
        curved (editor/document drag)
        active (editor/begin-arrow-edit drag)
        invalid (editor/preview-arrow active :equilibrium-ratio "0")
        spacing (* 4 (:line-width m/default-style))
        preview (-> active (editor/preview-arrow :equilibrium-ratio "0.4")
                           (editor/preview-arrow :shaft-spacing (str spacing)))
        applied (editor/apply-arrow preview)
        result (editor/document applied)
        xml (cdxml/read (cdxml/write result))
        binary (-> result chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= [50 56] (mapv js/Math.round (curves/point (arrows/path (get-in curved [:objects 1])) 0.5))))
    (is (= curved (editor/document (editor/apply-arrow invalid))))
    (is (= curved (editor/document (editor/cancel preview))))
    (is (= 1 (count (get-in preview [:history :past]))))
    (is (= 2 (count (get-in applied [:history :past]))))
    (is (= curved (editor/document (editor/undo applied))))
    (is (= result (editor/document (editor/redo (editor/undo applied)))))
    (doseq [reopened [xml binary]]
      (is (= :equilibrium (get-in reopened [:objects 1 :arrow-type])))
      (is (= 0.4 (get-in reopened [:objects 1 :equilibrium-ratio])))
      (is (near? spacing (get-in reopened [:objects 1 :shaft-spacing])))
      (is (< (abs (- (get-in result [:objects 1 :arc :angle]) (get-in reopened [:objects 1 :arc :angle]))) 0.05)))
    (is (some #(str/includes? % "editable curve groups") (chemdraw/arrow-warnings result)))))

(deftest arrow-appearance-edits-preserve-the-path
  (let [from [10 80] to [90 80]
        object {:kind :arrow :from from :to to :arc (arrows/arc-through from [50 56] to)}
        document (assoc m/blank :objects {1 object})
        active (editor/begin-arrow-edit (assoc (editor/create document) :selection #{[:objects 1]}))
        thicker (editor/document (editor/preview-arrow active :line-width "1.25"))
        invalid (editor/preview-arrow active :head-length "1")
        preview (-> active (editor/preview-arrow :head :half-right)
                    (editor/preview-arrow :tail :full) (editor/preview-arrow :line-type :dash)
                    (editor/preview-arrow :head-type :hollow) (editor/preview-arrow :no-go :cross)
                    (editor/preview-arrow :line-width "1.25") (editor/preview-arrow :head-length "8")
                    (editor/preview-arrow :head-center "6.25") (editor/preview-arrow :head-width "3.75"))
        applied (editor/apply-arrow preview)
        result (editor/document applied)
        style {:line-width 1.25 :head-length 8 :head-center 6.25 :head-width 3.75}]
    (is (= active (editor/begin-arrow-edit active)))
    (is (= (select-keys (arrows/head-style m/default-style) arrows/head-dimensions)
           (select-keys (get-in thicker [:objects 1 :style]) arrows/head-dimensions)))
    (is (= document (editor/document (editor/apply-arrow active)) (editor/document (editor/cancel preview))))
    (is (get-in invalid [:arrow-edit :error]))
    (is (= invalid (editor/apply-arrow invalid)))
    (is (empty? (get-in preview [:history :past])))
    (is (= 1 (count (get-in applied [:history :past]))))
    (is (= document (editor/document (editor/undo applied))))
    (is (= result (editor/document (editor/redo (editor/undo applied)))))
    (is (= (arrows/path object) (arrows/path (get-in result [:objects 1]))))
    (doseq [reopened [result (cdxml/read (cdxml/write result))
                      (-> result chemdraw/write cdx/write cdx/read chemdraw/read)]
            :let [arrow (get-in reopened [:objects 1])]]
      (is (= [:half-right :full :dash :hollow :cross] (mapv arrow [:head :tail :line-type :head-type :no-go])))
      (is (= style (select-keys (:style arrow) (keys style))))
      (is (= from (:from arrow)))
      (is (= to (:to arrow))))))

(deftest two-ended-arrows-check-the-painted-heads-of-their-neighbours
  (let [moving {:kind :arrow :from [34 4] :to [39 4] :head :none
                :anchors {:from {:item [:nodes 1]} :to {:item [:nodes 2]}}
                :style {:line-width 0.3}}
        blocker {:kind :arrow :from [0 0] :to [40 0] :head :full}
        document (assoc m/blank :nodes {1 {:pos [30 4]} 2 {:pos [44 4]}} :objects {3 moving 4 blocker})
        crossing (assoc moving :from [34 1.7] :to [39 1.7])
        original-crossing (assoc-in document [:objects 3] crossing)
        headless (assoc-in document [:objects 4 :head] :none)
        shifted (assoc-in document [:objects 4] (m/transform-object blocker #(v/translate % [0 2.3])))]
    (is (nil? (mechanism-arrows/new-obstructions document document 3 moving)))
    (is (= #{[:stationary-arrow 4]} (mechanism-arrows/new-obstructions document document 3 crossing)))
    (is (nil? (mechanism-arrows/new-obstructions headless headless 3 crossing)))
    (is (nil? (mechanism-arrows/new-obstructions original-crossing original-crossing 3 crossing)))
    (is (thrown-with-msg? js/Error #"cross another arrow"
                          (mechanism-arrows/check-neighbouring-arrows! document 3 crossing)))
    (is (thrown-with-msg? js/Error #"cross a mechanism arrow"
                          (mechanism-arrows/check-arrow-clearance document shifted)))))

(deftest thickening-an-attached-curve-keeps-clear-of-other-atom-labels
  (let [arrow (arrows/set-handle {:kind :arrow :from [7 40] :to [103 40]
                                 :anchors {:from {:item [:nodes 1]} :to {:item [:nodes 2]}}}
                                :bend [55 62])
        base (assoc m/blank :nodes {1 {:pos [0 40]} 2 {:pos [110 40]} 3 {:pos [64 0] :elem :O}}
                            :objects {4 arrow})
        top (get-in (drawing/label-layout base 3) [:box 0 1])
        water-below #(assoc-in base [:nodes 3 :pos 1] (- % top))
        near-label (water-below 62.9)
        existing-overlap (water-below 61.75)
        edit (fn [document width]
               (-> (editor/create document)
                   (assoc :selection #{[:objects 4]})
                   editor/begin-arrow-edit
                   (editor/preview-arrow :line-width width)))
        blocked (edit near-label "3")
        clear (edit near-label "0.65")]
    (is (empty? (mechanism-arrows/obstructions near-label arrow {:arrow-id 4})))
    (is (= #{[:nodes 3]} (mechanism-arrows/obstructions existing-overlap arrow {:arrow-id 4})))
    (is (re-find #"nearby label" (get-in blocked [:arrow-edit :error] "")))
    (is (= near-label (editor/document (editor/apply-arrow blocked))))
    (is (= 0.65 (get-in (editor/document (editor/apply-arrow clear)) [:objects 4 :style :line-width]))
        (get-in clear [:arrow-edit :error]))
    (is (= 3 (get-in (editor/document (editor/apply-arrow (edit existing-overlap "3"))) [:objects 4 :style :line-width])))))

(deftest an-equilibrium-arrow-without-a-tail-head-retains-both-shafts
  (let [object {:kind :arrow :arrow-type :equilibrium :from [0 0] :to [50 0] :shaft-spacing 4}
        document (assoc m/blank :objects {1 (arrows/edit-appearance object m/default-style {:tail :none})})]
    (doseq [drawing [document (cdxml/read (cdxml/write document))
                     (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
            :let [arrow (get-in drawing [:objects 1])
                  layout (arrows/layout arrow (drawing/style drawing arrow))]]
      (is (= :equilibrium (:arrow-type arrow)))
      (is (= 2 (count (:shafts layout))))
      (is (= 1 (count (:heads layout)))))))

(deftest arc-transforms-and-interchange
  (let [object {:kind :arrow :from [0 20] :to [20 0] :head :full :tail :none
                :arc {:center [0 0] :major [20 0] :minor [0 20] :angle 90}}
        document (assoc m/blank :objects {1 object})
        moved (m/transform-selection document #{[:objects 1]} #(v/translate (v/rotate-degrees % 30) [70 40]))
        restored (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)
        reflected (m/transform-object object (fn [[x y]] [(- x) y]))]
    (is (near-point? (get-in moved [:objects 1 :arc :center]) (get-in restored [:objects 1 :arc :center])))
    (is (near? 90 (get-in restored [:objects 1 :arc :angle])))
    (is (= -90 (get-in reflected [:arc :angle])))
    (is (near-point? [-14.1421356 14.1421356] (curves/point (arrows/path reflected) 0.5)))))

(deftest bezier-arrow-cdx-roundtrip
  (let [object {:kind :arrow :from [20 30] :control [50 90] :to [90 40]
                :head :half-right :tail :full :head-type :solid}
        document (assoc m/blank :objects {1 object})
        tree (chemdraw/write document)
        objects (tree-seq #(seq (:children %)) :children tree)
        curve (first (filter #(= 0x8008 (:tag %)) objects))
        restored (-> tree cdx/write cdx/read chemdraw/read)
        arrow (get-in restored [:objects 1])]
    (is (not-any? #(= 0x8003 (:tag %)) objects))
    (is (= 48 (chemdraw/number-prop curve 0xa08 0)))
    (is (= :half-right (:head arrow)))
    (is (= :full (:tail arrow)))
    (is (near-point? (curves/point (arrows/path object) 0.4) (curves/point (arrows/path arrow) 0.4)))
    (is (not (get-in arrow [:arc])))))

(deftest collapsed-arrows-stay-finite
  (doseq [type [:normal :both :equilibrium]]
    (let [object {:kind :arrow :from [0 0] :to [0 0] :arrow-type type}
          points (arrows/bounds-points object m/default-style)]
      (is (every? js/Number.isFinite (flatten points)))
      (is (not (js/Number.isNaN (arrows/distance object m/default-style [1 1])))))))

(deftest circular-arrows-have-undoable-bend-handles
  (let [drawn (-> (editor/create m/blank) (editor/arm-arrow :normal :circular)
                  (editor/pointer-down [0 0] {}) (editor/pointer-up [80 0] {}))
        document (editor/document drawn)
        object (get-in document [:objects 1])
        bend (curves/point (arrows/path object) 0.5)
        selected (assoc drawn :tool :select :selection #{[:objects 1]})
        preview (-> selected (editor/pointer-down bend {}) (editor/pointer-move [40 30] {}))
        committed (editor/pointer-up preview [40 30] {})]
    (is (:arc object))
    (is (empty? (chemdraw/export-warnings document)))
    (is (= :arrow-handle (get-in preview [:gesture :mode])))
    (is (near-point? [40 30] (curves/point (arrows/path (get-in (editor/document preview) [:objects 1])) 0.5)))
    (is (= document (editor/document (editor/cancel preview))))
    (is (= document (editor/document (editor/undo committed))))
    (is (= 2 (count (get-in committed [:history :past]))))))

(deftest elliptical-bending-preserves-the-axes-and-fits-native-sweep-precision
  (let [arc {:center [130 110] :major [180 110] :minor [130 140] :angle -112}
        {:keys [to-world]} (curves/ellipse-basis arc)
        at (fn [angle] (let [t (v/degree-to-radian angle)] (to-world [(js/Math.cos t) (js/Math.sin t)])))
        source {:kind :arrow :arrow-type :equilibrium :equilibrium-ratio 0.5 :shaft-spacing 3.4
                :from (at -145) :to (at -33) :arc arc}]
    (doseq [reflect? [false true]
            :let [transform #(v/rotate-degrees (if reflect? (update % 0 -) %) -28)
                  arrow (m/transform-object source transform)
                  {:keys [from to]} arrow
                  document (assoc m/blank :objects {1 arrow})
                  state (assoc (editor/create document) :selection #{[:objects 1]})
                  bend (curves/point (arrows/path arrow) 0.5)
                  midpoint (curves/interpolate from to 0.5)
                  across (v/normalize (arrows/normal (v/displacement from to)) 1)
                  rise (fn [point] (v/inner-product across (v/displacement midpoint point)))
                  height (* -0.67 (rise bend))
                  target (v/translate bend (v/scale across (- height (rise bend))))
                  held (editor/pointer-down state bend {})
                  flat (editor/pointer-move held midpoint {})
                  committed (editor/pointer-up flat target {})
                  result (editor/document committed)
                  updated (get-in result [:objects 1])
                  axes (fn [object] (:axes (curves/ellipse-basis (:arc object))))
                  [u w] (axes arrow)]]
      (is (nil? (get-in (editor/document flat) [:objects 1 :arc])))
      (is (= [from to] ((juxt :from :to) updated)))
      (is (near? height (rise (curves/point (arrows/path updated) 0.5))))
      (is (= document (editor/document (editor/undo committed))))
      (is (= result (editor/document (editor/redo (editor/undo committed)))))
      (doseq [drawing [result (cdxml/read (cdxml/write result))
                       (-> result chemdraw/write cdx/write cdx/read chemdraw/read)]
              :let [{:keys [from to arc] :as object} (get-in drawing [:objects 1])
                    [a b] (axes object)
                    {:keys [start sweep position]} (curves/ellipse-frame from arc)]]
        (is (near? (/ (v/len w) (v/len u)) (/ (v/len b) (v/len a))))
        (is (near-point? (v/normalize u 1) (v/normalize a 1)))
        (is (near-point? (v/normalize w 1) (v/normalize b 1)))
        (is (near-point? from (position start)))
        (is (near-point? to (position (+ start sweep))))))))

(deftest non-native-bezier-profiles-transfer-as-editable-curves
  (let [object {:kind :arrow :from [0 0] :control [30 40] :to [60 0]}]
    (is (some #(str/includes? % "editable curve groups")
              (chemdraw/export-warnings (assoc m/blank :objects {1 object}))))
    (is (empty? (chemdraw/export-warnings (assoc m/blank :objects {1 (assoc object :head :none)}))))))

(deftest draw-and-edit-a-bezier-with-native-heads
  (let [start [60 60] end [140 60]
        held (-> (editor/create m/blank) (editor/arm-arrow :normal :circular) (editor/pointer-down start {}))
        preview (editor/pointer-move held end {:alt true})
        circular (editor/refresh-modifiers preview {})
        created (editor/pointer-up preview end {:alt true})
        document (editor/document created)
        object (get-in document [:objects 1])
        handle (get-in object [:beziers 0 2])
        target (v/translate handle [4 -12])
        selected (assoc created :tool :select :selection #{[:objects 1]})
        moved (-> selected (editor/pointer-down handle {}) (editor/pointer-move target {}))
        edited (editor/pointer-up moved target {})
        edited-curve (get-in (editor/document edited) [:objects 1])]
    (is (= m/blank (editor/document (editor/cancel preview))))
    (is (:arc (get-in (editor/document circular) [:objects 1])))
    (is (= object (get-in (editor/document (editor/refresh-modifiers circular {:alt true})) [:objects 1])))
    (is (= object (get-in (editor/document (editor/pointer-up (assoc held :curve-shape :bezier) end {})) [:objects 1])))
    (is (= {:from start :to end} (:outer-controls object)))
    (is (= :arrow-handle (get-in moved [:gesture :mode])))
    (is (= target (get-in edited-curve [:beziers 0 2])))
    (is (= document (editor/document (editor/cancel moved)) (editor/document (editor/undo edited))))
    (is (= m/blank (editor/document (editor/undo created))))
    (is (empty? (chemdraw/arrow-warnings (editor/document edited))))
    (doseq [readback [(cdxml/read (cdxml/write (editor/document edited)))
                      (-> edited editor/document chemdraw/write cdx/write cdx/read chemdraw/read)]
            :let [restored (get-in readback [:objects 1])]]
      (is (= (:outer-controls edited-curve) (:outer-controls restored)))
      (is (every? true? (map near-point? (first (:beziers edited-curve)) (first (:beziers restored)))))
      (is (every? true? (map near-point?
                            (map first (get-in (arrows/layout edited-curve m/default-style) [:heads 0 :contour]))
                            (map first (get-in (arrows/layout restored (drawing/style readback restored)) [:heads 0 :contour]))))))))

(deftest native-bezier-outer-handles-survive-edits-and-interchange
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/bezier-handles.cdxml" "utf8"))
        selection #{[:objects 3]}
        initial (assoc (editor/create document) :selection selection)
        grip [130 120]
        target [120 108]
        preview (-> initial (editor/pointer-down grip {}) (editor/pointer-move target {}))
        committed (editor/pointer-up preview target {})
        original (get-in document [:objects 3])
        edited (editor/document committed)
        object (get-in edited [:objects 3])
        moved (m/transform-selection edited selection (fn [[x y]] [(+ y 10) (- 7 x)]))
        moved-arrow (get-in moved [:objects 3])
        fresh (dissoc moved :cdx-source)]
    (is (= :arrow-handle (get-in preview [:gesture :mode])))
    (is (= target (get-in object [:outer-controls :to])))
    (is (= (arrows/path original) (arrows/path object)))
    (is (= document (editor/document (editor/cancel preview))))
    (is (= document (editor/document (editor/undo committed))))
    (is (near-point? [130 117] (get-in (arrows/set-handle original :to [120 127]) [:outer-controls :to])))
    (is (= [118 -113] (get-in moved-arrow [:outer-controls :to])))
    (is (empty? (chemdraw/arrow-warnings moved)))
    (doseq [input [moved fresh]
            reopened [(cdxml/read (cdxml/write input)) (-> input chemdraw/write cdx/write cdx/read chemdraw/read)]
            :let [restored (get-in reopened [:objects 3])]]
      (is (= :full (:head restored)))
      (is (= (arrows/path moved-arrow) (arrows/path restored)))
      (is (= (:outer-controls moved-arrow) (:outer-controls restored)))
      (is (empty? (chemdraw/arrow-warnings reopened))))))

(deftest waves-end-on-the-centreline-and-join-arrowheads
  (let [object {:kind :arrow :from [0 0] :to [40.3 0] :head :full :tail :full}
        shaft (fn [object] (get-in (arrows/layout object m/default-style) [:shafts 0 :path]))
        solid (shaft object)
        wavy (shaft (assoc object :line-type :wavy))
        short (arrows/wavy-path [(curves/line [0 0] [0.5 0])] m/default-style false)]
    (is (even? (count wavy)))
    (is (near-point? (peek (peek solid)) (ffirst wavy)))
    (is (near-point? (ffirst solid) (peek (peek wavy))))
    (is (= 2 (count short)))
    (is (near-point? [0.5 0] (ffirst short)))
    (is (near-point? [0 0] (peek (peek short))))))

(deftest wave-pitch-follows-distance-around-an-arc
  (let [from [25 94] to [63.5 94]
        object {:kind :arrow :from from :to to :head :none :line-type :wavy
                :arc (arrows/arc-through from [43 83] to)}
        wave (get-in (arrows/layout object m/default-style) [:shafts 0 :path])
        crossings (cons (ffirst wave) (map peek (take-nth 2 (rest wave))))
        lengths (map v/distance crossings (rest crossings))]
    (is (= 24 (count lengths)))
    (is (< (/ (apply max lengths) (apply min lengths)) 1.02))
    (is (near-point? to (first crossings)))
    (is (near-point? from (last crossings)))))

(defn native-head-paths [text]
  (let [document (xml/parse text) paths (.getElementsByTagName document "path")]
    (vec (for [i (range (.-length paths)) :let [node (.item paths i) d (.getAttribute node "d")]
               :when (and (not= "transparent" (.getAttribute node "fill")) (str/includes? d "C"))
               :let [numbers (mapv js/Number (re-seq #"-?[0-9]+(?:\.[0-9]+)?" d))
                     points (mapv #(v/scale (vec %) 0.05) (partition 2 numbers))]]
           ;; Native SVG stores these paths at 20 units per source point.
           (mapv vec (partition 4 3 points))))))

(defn path-difference [a b]
  (let [distance (fn [point path]
                   (reduce min js/Infinity
                           (for [[from to] (partition 2 1 (curves/samples path))]
                             (v/distance-line-section from to point))))]
    (reduce max 0 (concat (map #(distance % b) (curves/samples a))
                          (map #(distance % a) (curves/samples b))))))

(deftest shallow-arc-heads-match-the-native-controls
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/shallow-head-grid.cdxml" "utf8"))
        saved (-> (fs/readFileSync "test/fixtures/native/shallow-head-grid.cdx") cdx/read chemdraw/read)
        native (native-head-paths (fs/readFileSync "test/fixtures/native/shallow-head-grid.svg" "utf8"))
        arrows #(mapv val (sort-by key (:objects %)))
        controls (arrows source)
        reopened (arrows saved)
        comparable (juxt :arrow-type :head :tail :head-type :line-type :equilibrium-ratio #(get-in % [:arc :angle]))
        heads (for [arrow controls
                    :let [style (arrows/head-style (drawing/style source arrow))
                          ;; Compare the native profile before aligning its painted joins.
                          layouts (cond
                                    (nil? (:arc arrow)) [(arrows/layout arrow style)]
                                    (= :equilibrium (:arrow-type arrow))
                                    (arrows/circular-equilibrium arrow style (arrows/shaft-spacing arrow style)
                                                                 (:equilibrium-ratio arrow 1))
                                    :else [(arrows/arc-layout arrow style)])]
                    layout layouts
                    {:keys [contour]} (:heads layout)]
                {:arc? (boolean (:arc arrow)) :contour contour})]
    (is (= 15 (count controls) (count reopened)))
    (is (= 20 (count heads) (count native)))
    (is (= (mapv comparable controls) (mapv comparable reopened)))
    (doseq [[before after] (map vector controls reopened) end [:from :to]]
      (is (< (v/distance (end before) (end after)) 0.011)))
    (doseq [[{:keys [arc? contour]} target] (map vector heads native) :when arc?]
      (let [error (path-difference contour target)]
        (is (< error 0.2) (str "Shallow head contour difference " error " pt"))))))

(defn native-cubic-paths [filename]
  (let [paths (.getElementsByTagName (xml/parse (fs/readFileSync filename "utf8")) "path")]
    (mapv (fn [element]
            (let [data (.getAttribute element "d")]
              (when (re-matches #"M[C\s.,0-9+-]+" data)
                (let [points (mapv (fn [pair] (v/scale (vec pair) 0.05))
                                   (partition 2 (map js/Number (re-seq #"-?\d+(?:\.\d+)?" data))))]
                  (mapv vec (partition 4 3 points))))))
          (array-seq paths))))

(deftest outlined-heads-use-the-native-shaft-weight
  (let [name "outlined-arrow-weights"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
        heads (filter #(str/includes? (.getAttribute % "d") " C ")
                      (array-seq (.getElementsByTagName native "path")))
        controls (map val (sort-by key (:objects document)))]
    (is (= 6 (count controls) (count heads)))
    (doseq [[arrow head] (map vector controls heads)]
      (let [style (drawing/style document arrow)
            outline (first (filter #(= "h0" (:key %)) (arrows/ink-paths arrow style)))
            expected (* 0.05 (js/Number (.getAttribute head "stroke-width")))]
        (is (< (abs (- expected (get-in outline [:attrs :stroke-width]))) 0.01)
            (str (:head-type arrow) " head on a " (:line-type arrow) " shaft"))))))

(deftest bold-curve-transfers-use-the-rendered-outline-weight
  (doseq [[type fill mark] [[:equilibrium :hollow nil] [:equilibrium :open nil] [:normal :solid :cross]]
          :let [arrow (cond-> (assoc (editor/arrow-draft type [24 62] [83 62])
                                     :control [52 96] :head-type fill :line-type :bold)
                        mark (assoc :no-go mark))
                document (assoc m/blank :objects {1 arrow})
                style (drawing/style document arrow)
                weight (:bold-width style)
                thin (:line-width style)
                tree (chemdraw/write-for-transfer document)
                group (first (filter arrow-curves/group? (source/objects tree)))
                curves (filter #(= 0x8008 (:tag %)) (:children group))
                expected (case fill
                           :hollow [weight weight 0.05 weight 0.05 weight]
                           :open (repeat 4 weight)
                           [weight 0.05 weight weight])
                painted (filter #(str/starts-with? (:key %) (if mark "d" "h")) (arrows/ink-paths arrow style))]]
    (is (seq painted))
    (is (every? #(= weight (get-in % [:attrs :stroke-width])) painted))
    (is (= (map cdx/coordinate expected) (map #(get-in % [:properties 0x807]) curves)))
    (doseq [output [(-> document chemdraw/write-binary cdx/read chemdraw/read)
                    (-> document cdxml/write-for-transfer cdxml/read)]]
      (is (= 1 (count (:objects output))))
      (is (= [type fill mark :bold] ((juxt :arrow-type :head-type :no-go :line-type) (get-in output [:objects 1])))))
    (when (= fill :open)
      (let [older-group (update group :children
                                (fn [children]
                                  (mapv (fn [index child]
                                          (cond
                                            (#{2 3} index) (assoc-in child [:properties 0x807] (cdx/coordinate thin))
                                            (= 0x8011 (:tag child))
                                            (update-in child [:properties 0x8]
                                                       #(text/utf8 (str/replace (apply str (map char %)) #":bold-outlines\? true,? ?" "")))
                                            :else child))
                                        (range) children)))
            independent-edit (assoc-in group [:children 2 :properties 0x807] (cdx/coordinate thin))]
        (is (= :bold (:line-type (arrow-curves/restore older-group {} thin))))
        (is (nil? (arrow-curves/restore independent-edit {} thin)))))))

(deftest bold-hollow-equilibrium-matches-the-native-vector-render
  (let [fixture "bold-hollow-equilibrium"
        native (str "test/fixtures/native/" fixture)
        authored (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" fixture ".cdxml") "utf8"))
        document (fn [suffix] (-> (str native suffix) (fs/readFileSync "utf8") cdxml/read))
        binary (-> (fs/readFileSync (str native ".cdx")) cdx/read chemdraw/read)
        arrow (fn [doc] (some #(when (= :equilibrium (:arrow-type %)) %) (vals (:objects doc))))
        visible (fn [doc] (arrows/ink-paths (arrow doc) (drawing/style doc (arrow doc))))
        step (fn [doc] (some #(when (seq (:arrows %)) %) (mapcat val (:schemes doc))))
        filename (str native ".svg")
        svg (xml/parse (fs/readFileSync filename "utf8"))
        strokes (for [[path node] (map vector (native-cubic-paths filename)
                                        (array-seq (.getElementsByTagName svg "path")))
                      :when (and path (= "#000000" (.getAttribute node "stroke")))]
                  {:path path :width (* 0.05 (js/Number (.getAttribute node "stroke-width")))})
        original-step (step authored)
        roles [:arrows :reactants :products :above :manual-map]]
    (is (= 4 (count strokes) (count (visible authored))))
    (doseq [[part target] (map vector (visible authored) strokes)]
      (is (near? 2 (get-in part [:attrs :stroke-width])))
      (is (near? 2 (:width target)))
      (is (< (path-difference (:path part) (take (count (:path part)) (:path target))) 0.001)))
    (doseq [reopened [(document ".cdxml") binary]
            :let [pair (arrow reopened)
                  condition (get-in reopened [:objects (:object (first (:above (step reopened))))])]]
      (is (= [:equilibrium :bold :hollow] ((juxt :arrow-type :line-type :head-type) pair)))
      (is (= 14 (count (:bonds reopened))))
      (is (= "EtOH" (:text condition)))
      (is (= (select-keys original-step roles) (select-keys (step reopened) roles)))
      (is (= 4 (count (visible reopened))))
      (is (every? #(near? 2 (get-in % [:attrs :stroke-width])) (visible reopened))))))

(deftest no-reaction-marks-match-native-straight-and-curved-arrows
  (let [name "reaction-mark-controls"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
        marks (map #(drop 3 %) (partition 5 (array-seq (.getElementsByTagName native "path"))))]
    (is (= 10 (count marks) (count (:objects document))))
    (doseq [[[id arrow] pair] (map vector (sort-by key (:objects document)) marks)]
      (let [style (drawing/style document arrow)
            actual (filter #(str/starts-with? (:key %) "d") (arrows/ink-paths arrow style))
            expected (mapv (fn [element]
                             (let [[a b c d] (->> (re-seq #"-?\d+(?:\.\d+)?" (.getAttribute element "d"))
                                                  (map #(* (js/Number %) 0.05))
                                                  (partition 2) (mapv vec))]
                               {:ends [(curves/interpolate a d 0.5) (curves/interpolate b c 0.5)]
                                :width (v/distance a d)}))
                           pair)]
        (is (= (if (< id 20) :hash :cross) (:no-go arrow)))
        (is (= 2 (count actual)))
        (doseq [{:keys [ends width]} expected
                :let [error (fn [{[segment] :path}]
                              (let [actual [(first segment) (peek segment)]
                                    distance (fn [points] (apply max (map v/distance points ends)))]
                                (min (distance actual) (distance (reverse actual)))))
                      closest (first (sort-by error actual))]]
          (when closest
            (is (< (error closest) 0.045) (str id " mark displacement " (error closest)))
            (is (< (abs (- (get-in closest [:attrs :stroke-width]) width)) 0.035))))))))

(deftest reflected-equilibrium-keeps-native-artwork-and-reaction-assignment
  (let [file "test/fixtures/native/reflected-equilibrium"
        source (svg/read (fs/readFileSync "test/fixtures/transfer/reflected-equilibrium.svg" "utf8"))
        reopened (chemdraw/read (cdx/read (fs/readFileSync (str file ".cdx"))))
        paths (native-cubic-paths (str file ".svg"))
        [original restored] (map #(first (vals (:objects %))) [source reopened])
        ink #(arrows/painted-paths %2 (drawing/style %1 %2))
        authored (ink source original)
        fields [:arrow-type :head :tail :equilibrium-ratio :reflected-shafts?]
        roles (fn [document]
                (select-keys (first (mapcat val (:schemes document))) [:reactants :products :arrows]))]
    (is (= (select-keys original fields) (select-keys restored fields)))
    (is (true? (:reflected-shafts? restored)))
    (is (= (roles source) (roles reopened)))
    (is (= 4 (count authored) (count (ink reopened restored))))
    (doseq [[before after] (map vector authored (ink reopened restored))]
      (is (< (path-difference before after) 0.001)))
    (doseq [[before after] (map vector authored (map paths [0 1 2 4]))]
      (is (< (path-difference before after) 0.001)))))

(defn native-line-outlines [filename]
  (let [paths (.getElementsByTagName (xml/parse (fs/readFileSync filename "utf8")) "path")]
    (mapv (fn [element]
            (let [data (.getAttribute element "d")]
              (when (re-matches #"M[LZ\s.,0-9+-]+" data)
                (mapv #(v/scale (vec %) 0.05)
                      (partition 2 (map js/Number (re-seq #"-?\d+(?:\.\d+)?" data)))))))
          (array-seq paths))))

(deftest retrosynthesis-arrow-contours-match-chemdraw
  (let [fixture "test/fixtures/native/retrosynthesis-arrow-contours"
        document (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))
        arrows (sort-by #(get-in % [:from 1]) (vals (:objects document)))
        paths (.getElementsByTagName (xml/parse (fs/readFileSync (str fixture ".svg") "utf8")) "path")
        outlines (native-line-outlines (str fixture ".svg"))
        widths (map #(* 0.05 (js/Number (.getAttribute % "stroke-width"))) (array-seq paths))]
    (is (= 6 (count arrows)))
    (is (= 36 (count outlines) (count widths)))
    (doseq [[arrow [upper _ first-wing second-wing _ lower] native-widths]
            (map vector arrows (partition 6 outlines) (partition 6 widths))
            :let [style (drawing/style document arrow)
                  {[a b head] :shafts} (arrows/layout arrow style)
                  ends (fn [{:keys [path]}] [(ffirst path) (peek (peek path))])
                  points (concat (ends a) (ends b) (ends head) [(peek (first (:path head)))])
                  expected (concat upper (reverse lower) [(first first-wing) (peek second-wing) (peek first-wing)])]]
      (is (= :retrosynthetic (:arrow-type arrow)))
      (is (< (apply max (map v/distance points expected)) 0.01))
      (is (near? (:line-width style) (first native-widths)))
      (is (< (abs (- (:stroke-width head) (nth native-widths 2))) 0.026)))))

(deftest legacy-retrosynthesis-graphics-remain-editable
  (let [input (str "<CDXML><page id=\"1\"><graphic id=\"2\" BoundingBox=\"125 60 25 60\" "
                   "GraphicType=\"Line\" ArrowType=\"RetroSynthetic\" LineWidth=\"1\" HeadSize=\"800\"/>"
                   "</page></CDXML>")
        document (cdxml/read input)
        original (get-in document [:objects 2])
        edited (cdxml/write (update-in document [:objects 2] arrows/reverse-direction))
        restored (get-in (cdxml/read edited) [:objects 2])]
    (is (= input (cdxml/write document)))
    (is (= :retrosynthetic (:arrow-type original) (:arrow-type restored)))
    (is (= [25 60] (:from original) (:to restored)))
    (is (= [125 60] (:to original) (:from restored)))
    (is (str/includes? edited "<arrow"))))

(deftest legacy-graphic-lines-import-with-editable-ends-and-stroke-styles
  (let [input (str "<CDXML><page id=\"1\">"
                   "<graphic id=\"2\" GraphicType=\"Line\" BoundingBox=\"90 42 20 22\" LineWidth=\"1.125\"/>"
                   "<graphic id=\"3\" GraphicType=\"Line\" BoundingBox=\"90 60 20 60\" LineType=\"Dashed\" ArrowType=\"NoHead\" HashSpacing=\"3.5\"/>"
                   "<graphic id=\"4\" GraphicType=\"Line\" BoundingBox=\"90 80 20 80\" LineType=\"Bold\" BoldWidth=\"2.5\"/>"
                   "<graphic id=\"5\" GraphicType=\"Line\" BoundingBox=\"90 100 20 100\" LineType=\"Wavy\"/>"
                   "<graphic id=\"6\" GraphicType=\"Line\" BoundingBox=\"90 120 20 120\" Visible=\"no\"/>"
                   "<graphic id=\"7\" GraphicType=\"Line\" BoundingBox=\"90 140 20 140\" SupersededBy=\"8\"/>"
                   "<arrow id=\"8\" Head3D=\"90 140 0\" Tail3D=\"20 140 0\" ArrowheadHead=\"None\" ArrowheadTail=\"None\"/>"
                   "</page></CDXML>")
        document (cdxml/read input)
        line (get-in document [:objects 2])
        bent (arrows/set-handle line :bend [58 13])
        edited (-> document
                   (assoc-in [:objects 2] bent)
                   (m/delete-selection #{[:objects 5]}))
        selected (m/copy-document document #{[:objects 3]})]
    (is (= #{2 3 4 5 8} (set (keys (:objects document)))))
    (is (= [:solid :dash :bold :wavy :solid]
           (mapv #(get-in document [:objects % :line-type]) [2 3 4 5 8])))
    (is (= {:from [20 22] :to [90 42]} (select-keys line [:from :to])))
    (is (= input (cdxml/write document)))
    (is (= :normal (:arrow-type (arrows/edit-appearance line (drawing/style document line) {:head :full}))))
    (doseq [roundtrip [(comp cdxml/read cdxml/write)
                       (comp chemdraw/read cdx/read chemdraw/write-binary)]]
      (let [readback (roundtrip edited)
            reopened (get-in readback [:objects 2])
            picked (roundtrip selected)]
        (is (= #{2 3 4 8} (set (keys (:objects readback)))))
        (is (= :none (:arrow-type reopened)))
        (is (empty? (:heads (arrows/layout reopened (drawing/style readback reopened)))))
        (is (= 1.125 (get-in reopened [:style :line-width])))
        (is (< (v/distance (:point (peek (arrows/handles bent)))
                           (:point (peek (arrows/handles reopened)))) 0.01))
        (is (= #{3} (set (keys (:objects picked)))))
        (is (= 3.5 (get-in picked [:objects 3 :style :hash-spacing])))
        (is (= 2.5 (get-in readback [:objects 4 :style :bold-width])))))))

(deftest an-explicit-reaction-step-keeps-following-after-removing-the-arrowhead
  (let [fixture (fs/readFileSync "test/fixtures/transfer/graphic-lines.cdxml" "utf8")
        original (cdxml/read fixture)
        before (first (mapcat val (:schemes original)))
        [arrow] (:arrows before)
        drawing (assoc-in original [:objects arrow :head] :none)
        reopened (-> drawing cdxml/write cdxml/read)
        after (first (mapcat val (:schemes reopened)))]
    (is (true? (:follow-participants? before)))
    (is (= :none (get-in reopened [:objects arrow :arrow-type])))
    (is (true? (:follow-participants? after)))
    (is (= arrow (reactions/single-participant-arrow reopened after)))
    (is (nil? (reactions/step-error reopened after)))))

(deftest chemdraw-resave-restores-the-retrosynthesis-bend
  (let [read-fixture #(cdxml/read (fs/readFileSync (str "test/fixtures/" % ".cdxml") "utf8"))
        original (read-fixture "transfer/retrosynthesis-arrows")
        saved (read-fixture "native/retrosynthesis-arrows-resaved")
        arrows-by-height #(sort-by (fn [arrow] (get-in arrow [:from 1])) (vals (:objects %)))]
    (is (= 2 (count (:objects original)) (count (:objects saved))))
    (doseq [[before after] (map vector (arrows-by-height original) (arrows-by-height saved))]
      (is (= :retrosynthetic (:arrow-type before) (:arrow-type after)))
      (is (< (path-difference (arrows/path before) (arrows/path after)) 0.02))
      (is (= (get-in before [:arc :angle]) (get-in after [:arc :angle])))
      (when (:arc before)
        (doseq [key [:center :major :minor]]
          (is (< (v/distance (get-in before [:arc key]) (get-in after [:arc key])) 0.02)))))))

(deftest long-shallow-arrows-survive-native-resaves
  (let [ordinary (cdxml/read (fs/readFileSync "test/fixtures/native/long-shallow-arrow.cdxml" "utf8"))
        paired (-> (fs/readFileSync "test/fixtures/native/long-shallow-equilibrium.cdx") cdx/read chemdraw/read)
        native (native-cubic-paths "test/fixtures/native/long-shallow-equilibrium.svg")]
    (doseq [[document type] [[ordinary :normal] [paired :equilibrium]]
            :let [[arrow] (vals (:objects document))
                  {:keys [from to arc]} arrow
                  rise (v/distance (curves/interpolate from to 0.5) (curves/point (arrows/path arrow) 0.5))]]
      (is (= 1 (count (:objects document))))
      (is (= type (:arrow-type arrow)))
      (is (< (abs (- 400 (v/distance from to))) 0.01))
      (is (near? -0.4583656 (:angle arc)))
      (is (near? 0.4 rise)))
    (doseq [index [0 3]]
      (is (< 395 (curves/length (nth native index)) 397)))))

(deftest precise-shallow-bends-retain-all-curve-points-after-chemdraw-resave
  (let [filename "precise-shallow-bends"
        authored (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" filename ".cdxml") "utf8"))
        tree (cdx/read (fs/readFileSync (str "test/fixtures/native/" filename ".cdx")))
        saved (chemdraw/read tree)
        curve-points (fn [tree]
                       (vec (for [curve (source/objects tree) :when (= 0x8008 (:tag curve))]
                              (mapv #(cdx/read-point (vec %)) (partition 8 (drop 2 (get-in curve [:properties 0xa23])))))))
        before (curve-points (get-in authored [:cdx-source :tree]))
        after (curve-points tree)
        delta (v/displacement (ffirst before) (ffirst after))
        arrows #(into {} (filter (comp #{:arrow} :kind val)) (:objects %))
        roles #(select-keys (first (mapcat val (:schemes %))) [:reactants :products :arrows :above :manual-map])]
    (is (= 8 (count before) (count after)))
    (is (= 84 (reduce + (map count before)) (reduce + (map count after))))
    (is (= after (mapv (fn [points] (mapv #(v/translate % delta) points)) before)))
    (is (= 3 (count (arrows authored)) (count (arrows saved))))
    (doseq [[id original] (arrows authored)]
      (is (= (get-in original [:arc :angle]) (get-in saved [:objects id :arc :angle]))))
    (is (= (roles authored) (roles saved)))
    (is (= 2 (count (:bonds authored)) (count (:bonds saved))))
    (is (= [["H" 0] ["2" 32] ["O" 0]] (mapv (juxt :text :face) (get-in saved [:objects 10 :runs]))))))

(deftest circular-equilibrium-shafts-and-heads-on-native-controls
  (doseq [[name arms full-shaft-limit full-head-limit]
          [["curved-equilibrium" 24 0.001 0.022] ["rotated-equilibrium" 8 0.022 0.06]]]
    (let [filename (str "test/fixtures/native/" name)
          document (cdxml/read (fs/readFileSync (str filename ".cdxml") "utf8"))
          native (partition 3 (native-cubic-paths (str filename ".svg")))
          actual (for [[id object] (sort-by key (:objects document))
                       :let [style (arrows/head-style (drawing/style document object))
                             spacing (arrows/shaft-spacing object style)
                             ratio (:equilibrium-ratio object)]
                       [index {:keys [shafts heads]}] (map-indexed vector (arrows/circular-equilibrium object style spacing ratio))
                       [shaft head] (map vector shafts heads)]
                   {:id id :shaft (:path shaft) :head (:contour head)
                    :short? (< (if (zero? index) ratio (/ 1 ratio)) 1)})]
      (is (= arms (count native) (count actual)))
      (doseq [[{:keys [id shaft head short?]} [native-shaft native-head]] (map vector actual native)
              :let [shaft-error (path-difference shaft native-shaft)
                    head-error (path-difference head native-head)
                    tail-error (min (v/distance (ffirst shaft) (ffirst native-shaft))
                                    (v/distance (ffirst shaft) (peek (peek native-shaft))))]]
        (when-not short?
          (is (< tail-error full-shaft-limit) (str "Native shaft tail " id " difference " tail-error " pt")))
        (is (< shaft-error (if short? 1.16 (+ 0.50 full-shaft-limit))) (str "Native shaft " id " difference " shaft-error " pt"))
        (is (< head-error (if short? 1.25 full-head-limit)) (str "Native head " id " difference " head-error " pt"))))))

(deftest rotating-an-unequal-circular-equilibrium-keeps-its-painted-shafts-and-heads
  (let [from [0 0]
        to [80 0]
        paths #(arrows/painted-paths % (drawing/style m/blank %))]
    (doseq [rise [-18 18] ratio [0.5 2]
            :let [arrow (assoc (editor/arrow-draft :equilibrium from to)
                               :arc (arrows/arc-through from [40 rise] to)
                               :shaft-spacing 3.02 :equilibrium-ratio ratio)
                  original (paths arrow)]]
      (is (= 4 (count original)))
      (doseq [angle [15 45 90 165]
              :let [rotate #(v/rotate-degrees % angle)
                    turned (paths (m/transform-object arrow rotate))]]
        (is (= (mapv count original) (mapv count turned)))
        (is (every? #(< % 1e-6)
                    (map v/distance (map rotate (mapcat #(mapcat identity %) original))
                         (mapcat #(mapcat identity %) turned))))))))

(deftest browser-drawn-equilibrium-arrow-survives-native-resave
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/drawn-curved-equilibrium.cdxml" "utf8"))
        native (cdxml/read (fs/readFileSync "test/fixtures/native/drawn-curved-equilibrium.cdxml" "utf8"))
        first-arrow #(first (vals (:objects %)))
        before (first-arrow source)
        after (first-arrow native)
        format-fields [:arrow-type :head :tail :equilibrium-ratio]
        points (fn [{:keys [from to] {:keys [center major minor]} :arc}] [from to center major minor])]
    (is (= {:arrow-type :equilibrium :head :half-left :tail :half-left :equilibrium-ratio 0.5}
           (select-keys before format-fields) (select-keys after format-fields)))
    (is (= -117 (get-in before [:arc :angle]) (get-in after [:arc :angle])))
    ;; ChemDraw retains the 400% setting and rounds the line width to 0.91 pt.
    (is (< (abs (- (:shaft-spacing before) (:shaft-spacing after))) 0.012))
    (is (every? #(< % 0.01) (map v/distance (points before) (points after))))))

(deftest a-browser-authored-bezier-pair-survives-native-moves-and-resaves
  (let [before (cdxml/read (fs/readFileSync "test/fixtures/transfer/bezier-equilibrium-pair.cdxml" "utf8"))
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/bezier-equilibrium-pair-resaved.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/bezier-equilibrium-pair-resaved.cdx") cdx/read chemdraw/read)
        arrow #(first (vals (:objects %)))
        paths #(arrows/painted-paths (arrow %) (drawing/style % (arrow %)))]
    (doseq [[document suffix] [[xml ""] [binary "-cdx"]]
            :let [native (native-cubic-paths (str "test/fixtures/native/bezier-equilibrium-pair" suffix ".svg"))]]
      (is (= 6 (count native)))
      (is (every? #(< % 0.015)
                  (map path-difference (paths document) (map native [0 1 2 4])))))
    (is (= :equilibrium (:arrow-type (arrow before))))
    (is (= 0.6 (:equilibrium-ratio (arrow before))))
    (is (= 4 (count (paths before))))
    (doseq [saved [xml binary]
            :let [result (arrow saved)
                  shift (v/displacement (:from (arrow before)) (:from result))]]
      (is (> (v/len shift) 3))
      (is (= 1 (count (:objects saved))))
      (is (empty? (:groups saved)))
      (is (= (select-keys (arrow before) [:arrow-type :equilibrium-ratio :head :tail])
             (select-keys result [:arrow-type :equilibrium-ratio :head :tail])))
      (is (< (abs (- (:shaft-spacing (arrow before)) (:shaft-spacing result))) 0.01))
      (is (every? #(< % 0.02)
                  (map (fn [a b] (path-difference (mapv #(mapv (fn [p] (v/translate p shift)) %) a) b))
                       (paths before) (paths saved)))))))

(deftest single-bezier-heads-and-shafts-match-native-resaves
  (let [before (cdxml/read (fs/readFileSync "test/fixtures/transfer/single-bezier-styles.cdxml" "utf8"))
        name "test/fixtures/native/single-bezier-styles"
        xml (cdxml/read (fs/readFileSync (str name ".cdxml") "utf8"))
        binary (-> (fs/readFileSync (str name ".cdx")) cdx/read chemdraw/read)
        targets (native-cubic-paths (str name ".svg"))
        solid-head ((native-line-outlines (str name ".svg")) 10)
        native-shaft {1 9, 2 0, 3 4, 4 7}
        native-head {2 3, 3 5, 4 8}
        appearance (juxt arrows/head-shape :head-type :line-type)
        expected [[:full :solid :solid] [:full :hollow :dash] [:half-right nil :bold] [:full :open :wavy]]]
    (doseq [document [before xml binary]]
      (is (= #{1 2 3 4} (set (keys (:objects document)))))
      (is (empty? (:groups document)))
      (doseq [[id arrow] (:objects document)
              :let [{:keys [shafts heads]} (arrows/layout arrow (drawing/style document arrow))
                    shaft (:path (first shafts))
                    target-shaft (targets (native-shaft id))
                    head (:contour (first heads))]]
        (is (= :arrow (:kind arrow)))
        (is (= (expected (dec id)) (appearance arrow)))
        (is (= 1 (count (:beziers arrow))))
        (is (every? #(< % 0.016) (map v/distance (first (:beziers arrow))
                                     (get-in before [:objects id :beziers 0]))))
        (is (= (count shaft) (count target-shaft)))
        (is (every? #(< % 0.016) (map v/distance (mapcat identity shaft) (mapcat identity target-shaft))))
        (if-let [target (native-head id)]
          (is (< (path-difference head (targets target)) 0.016))
          (is (every? #(< % 0.03) (map v/distance (map first head) solid-head))))))))

(deftest projected-single-bezier-preserves-attachments-and-reacts-to-native-edits
  (let [document (update-in attached-arrow-drawing [:objects 5]
                            #(-> (arrows/editable-bezier % true) (assoc :head-type :hollow :no-go :cross)))
        tree (chemdraw/write-for-transfer document)
        group (first (filter arrow-curves/group? (source/objects tree)))
        shaft (first (:children group))
        changed (letfn [(shift [node]
                         (if (= (:id shaft) (:id node))
                           (source/translate-tree node [2 6])
                           (update node :children #(mapv shift %))))]
                  (chemdraw/read (shift tree)))]
    (is (= 5 (count (filter #(= 0x8008 (:tag %)) (:children group)))))
    (is (= 5 (count (:objects changed))))
    (is (some #(= :edited-arrow-curves (:kind %)) (:warnings changed)))
    (is (some :filled? (vals (:objects changed))))
    (doseq [reopened [(-> document cdxml/write-for-transfer cdxml/read)
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)]
            :let [arrow (get-in reopened [:objects 5])]]
      (is (= :hollow (:head-type arrow)))
      (is (= :cross (:no-go arrow)))
      (is (= [:nodes 1] (get-in arrow [:anchors :from :item])))
      (is (= [:bonds 4] (get-in arrow [:anchors :to :item])))
      (is (every? #(contains? (:outer-controls arrow) %) [:from :to])))))

(deftest a-linked-single-bezier-uses-a-native-step-arrow
  (let [arrow (assoc (editor/arrow-draft :normal [72 80] [170 80])
                     :control [96 65] :control2 [145 63] :head-type :open)
        step {:id 6 :reactants [[1]] :products [[2]] :arrows [3]
              :above [{:object 4}] :atom-map [[1 2]] :manual-map [[1 2]]}
        document (assoc m/blank :nodes {1 {:pos [52 80] :elem :O} 2 {:pos [191 80] :elem :O}}
                        :objects {3 arrow 4 {:kind :text :pos [104 52] :text "EtOH"}}
                        :schemes {5 [step]})
        tree (chemdraw/write-for-transfer document)
        group (first (filter arrow-curves/group? (source/objects tree)))
        native-step (first (filter #(= 0x800e (:tag %)) (source/objects tree)))]
    (is (= 1 (count (arrow-curves/carrier-ids group))))
    (is (= (arrow-curves/carrier-ids group) (native-reactions/native-ids native-step :arrows)))
    (doseq [reopened [(-> document cdxml/write-for-transfer cdxml/read)
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)]]
      (is (= #{3 4} (set (keys (:objects reopened)))))
      (is (= :open (get-in reopened [:objects 3 :head-type])))
      (is (= (dissoc step :id) (select-keys (get-in reopened [:schemes 5 0]) (remove #{:id} (keys step))))))))

(deftest grouped-bezier-parts-retain-independent-native-edits
  (let [arrow (assoc (editor/arrow-draft :equilibrium [85 75] [195 75])
                     :control [115 20] :control2 [165 105] :equilibrium-ratio 1.4
                     :head-type :hollow :style {:color "#E54438"})
        drawing (assoc-in m/blank [:objects 1] arrow)
        tree (chemdraw/write-for-transfer drawing)
        first-group (first (filter #(= 0x8002 (:tag %)) (source/objects tree)))
        part (first (:children first-group))
        restored (chemdraw/read tree)
        amended (letfn [(shift [node]
                          (if (= (:id part) (:id node))
                            (source/translate-tree node [2 6])
                            (update node :children #(mapv shift %))))]
                  (chemdraw/read (shift tree)))
        [copied _ ids] (m/append-document m/blank restored [25 15])
        copied (assoc-in copied [:objects (m/next-id copied)] {:kind :text :pos [132 140] :text "Equilibrium"})
        [grouped] (m/group-items copied (m/all-items copied))
        wrapped (-> grouped chemdraw/write-binary cdx/read chemdraw/read)
        reedited (m/transform-selection restored #{[:objects 1]} #(v/translate % [70 15]))
        reopened (-> reedited cdxml/write-for-transfer cdxml/read)]
    (is (= 6 (count (filter #(= 0x8008 (:tag %)) (:children first-group)))))
    (is (= [:equilibrium :hollow "#e54438"]
           (let [pair (get-in restored [:objects 1])]
             [(:arrow-type pair) (:head-type pair) (get-in pair [:style :color])])))
    (is (contains? (:objects wrapped) (ids [:objects 1])))
    (is (near-point? [155 90] (get-in reopened [:objects 1 :from])))
    (is (= 6 (count (:objects amended))))
    (is (not-any? #(= :equilibrium (:arrow-type %)) (vals (:objects amended))))
    (is (some #(= :edited-arrow-curves (:kind %)) (:warnings amended)))))

(deftest native-re-saves-retain-the-bezier-pair-and-its-reaction
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/linked-bezier-equilibrium.cdxml" "utf8"))
        path "test/fixtures/native/linked-bezier-equilibrium-resaved"
        xml (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
        binary (-> (fs/readFileSync (str path ".cdx")) cdx/read chemdraw/read)
        native (vec (keep identity (native-cubic-paths "test/fixtures/native/linked-bezier-equilibrium.svg")))
        roles #(select-keys (first (mapcat val (:schemes %))) [:arrows :reactants :products :above :atom-map :manual-map])
        arrow #(get-in % [:objects (first (:arrows (roles %)))])
        paths #(arrows/painted-paths (arrow %) (drawing/style % (arrow %)))]
    (is (= 6 (count native)))
    (is (= 14 (count (:nodes input)) (count (:bonds input))))
    (is (= 1 (count (:manual-map (roles input)))))
    (doseq [document [xml binary]
            :let [pair (arrow document) delta (v/displacement (:from (arrow input)) (:from pair))]]
      (is (> (v/len delta) 3))
      (is (= (roles input) (roles document)))
      (is (= :equilibrium (:arrow-type pair)))
      (is (empty? (:groups document)))
      (is (= #{"EtOH"} (set (keep :text (vals (:objects document))))))
      (is (= 2 (count (:objects document))))
      (is (= 4 (count (paths document))))
      (doseq [[actual reference] (map vector (paths document) (map native [0 1 2 4]))]
        (let [distance (path-difference actual reference)]
          (is (< distance 0.02) (str "Native linked equilibrium contour difference " distance " pt")))))))

(deftest linked-bezier-pairs-use-an-invisible-native-step-arrow
  (let [document (assoc m/blank
                        :nodes {1 {:pos [36 90] :elem :O} 2 {:pos [223 90] :elem :O}}
                        :objects {3 {:kind :arrow :arrow-type :equilibrium :from [87 90] :to [168 90]
                                     :control [111 48] :control2 [143 101]}
                                  4 {:kind :text :pos [115 50] :text "EtOH"}}
                        :schemes {5 [{:id 6 :reactants [[1]] :products [[2]] :arrows [3] :above [{:object 4}]
                                      :atom-map [[1 2]] :manual-map [[1 2]]}]})
        groups #(filter arrow-curves/group? (source/objects %))
        step #(first (filter (fn [object] (= 0x800e (:tag object))) (source/objects %)))
        tree (chemdraw/write-for-transfer document)
        g (first (groups tree))
        forward-id (:id (first (:children g)))
        altered (letfn [(move [object]
                          (if (= forward-id (:id object))
                            (source/translate-tree object [3 5])
                            (update object :children #(mapv move %))))]
                  (chemdraw/read (move tree)))
        linked (chemdraw/read tree)
        plain-tree (chemdraw/write-for-transfer (assoc linked :schemes {}))
        plain (chemdraw/read plain-tree)
        relinked-tree (chemdraw/write-for-transfer (assoc plain :schemes (:schemes linked)))
        restyled (assoc-in linked [:objects 3 :shaft-spacing] 4.5)
        restyled-tree (chemdraw/write-for-transfer restyled)]
    (is (= 1 (count (arrow-curves/carrier-ids g))))
    (is (= (arrow-curves/carrier-ids g) (native-reactions/native-ids (step tree) :arrows)))
    (is (= 4 (count (filter #(= 0x8008 (:tag %)) (:children g)))))
    (is (empty? (mapcat arrow-curves/carrier-ids (groups plain-tree))))
    (is (empty? (:schemes plain)))
    (is (some #(= :edited-arrow-curves (:kind %)) (:warnings altered)))
    (is (not (contains? (:objects altered) 3)))
    (doseq [reopened [altered (-> altered chemdraw/write-binary cdx/read chemdraw/read)]]
      (is (= [forward-id] (get-in reopened [:schemes 5 0 :arrows])))
      (is (= [[1 2]] (get-in reopened [:schemes 5 0 :atom-map]))))
    (doseq [reopened [linked (-> document cdxml/write-for-transfer cdxml/read)
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)
                      (chemdraw/read relinked-tree) (chemdraw/read restyled-tree)]]
      (is (= #{3 4} (set (keys (:objects reopened)))))
      (is (= :equilibrium (get-in reopened [:objects 3 :arrow-type])))
      (is (= {:reactants [[1]] :products [[2]] :arrows [3] :above [{:object 4}]
              :atom-map [[1 2]] :manual-map [[1 2]]}
             (select-keys (first (get-in reopened [:schemes 5]))
                          [:reactants :products :arrows :above :atom-map :manual-map]))))
    (is (near? 4.5 (get-in (chemdraw/read restyled-tree) [:objects 3 :shaft-spacing])))))

(deftest unequal-circular-arrows-transfer-their-visible-curves-and-reaction-links
  (let [from [87 90] to [168 90]
        arrow (assoc (editor/arrow-draft :equilibrium from to)
                     :arc (arrows/arc-through from [111 63] to) :equilibrium-ratio 0.5 :shaft-spacing 3.5)
        step {:id 6 :reactants [[1]] :products [[2]] :arrows [3] :above [{:object 4}]
              :atom-map [[1 2]] :manual-map [[1 2]]}
        document (assoc m/blank :nodes {1 {:pos [54 90] :elem :O} 2 {:pos [223 90] :elem :O}}
                               :objects {3 arrow 4 {:kind :text :pos [115 50] :text "EtOH"}}
                               :schemes {5 [step]})
        groups #(filter arrow-curves/group? (source/objects %))
        legacy (cdxml/read (fs/readFileSync "test/fixtures/native/drawn-curved-equilibrium.cdxml" "utf8"))
        [old-id _] (first (:objects legacy))
        edited (assoc-in legacy [:objects old-id :equilibrium-ratio] 0.75)
        edited-tree (chemdraw/write-for-transfer edited)
        authored (arrows/painted-paths arrow (drawing/style document arrow))]
    (is (empty? (groups (chemdraw/write-for-transfer legacy))))
    (is (= 1 (count (groups edited-tree))))
    (is (not-any? #(= old-id (cdx/integer (get-in % [:properties 0x13]) false)) (source/objects edited-tree)))
    (is (empty? (groups (chemdraw/write-for-transfer (assoc-in document [:objects 3 :equilibrium-ratio] 1)))))
    (let [group (first (groups (chemdraw/write-for-transfer document)))]
      (is (= 4 (count (filter #(= 0x8008 (:tag %)) (:children group)))))
      (is (= 1 (count (arrow-curves/carrier-ids group)))))
    (doseq [reopened [(-> document cdxml/write-for-transfer cdxml/read)
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)]
            :let [pair (get-in reopened [:objects 3])
                  paths (arrows/painted-paths pair (drawing/style reopened pair))]]
      (is (= 0.5 (:equilibrium-ratio pair)))
      (is (near? (get-in arrow [:arc :angle]) (get-in pair [:arc :angle])))
      (is (= step (select-keys (get-in reopened [:schemes 5 0]) (keys step))))
      (is (= 4 (count authored) (count paths)))
      (is (every? #(< % 0.003) (map path-difference authored paths))))))

(deftest native-circular-curve-groups-retain-their-ink-and-editable-reaction
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/circular-equilibrium-pairs.cdxml" "utf8"))
        prefix "test/fixtures/native/circular-equilibrium-pairs"
        xml (cdxml/read (fs/readFileSync (str prefix ".cdxml") "utf8"))
        binary (-> (fs/readFileSync (str prefix ".cdx")) cdx/read chemdraw/read)
        native (native-cubic-paths (str prefix ".svg"))
        pairs #(filter (comp arrow-curves/curve-pair? val) (sort-by key (:objects %)))
        ink (fn [document] (mapcat (fn [[_ arrow]] (arrows/painted-paths arrow (drawing/style document arrow)))
                                    (pairs document)))
        step #(select-keys (first (mapcat val (:schemes %))) [:arrows :reactants :products :above :manual-map])]
    (is (= 12 (count (keep identity native))))
    (is (= 8 (count (ink source))))
    (doseq [[path reference] (map vector (ink source) (map native [0 1 2 4 6 7 8 10]))]
      (is (< (apply max (map v/distance (mapcat identity path) (mapcat identity reference))) 0.001)))
    (doseq [document [xml binary]]
      (is (= [0.6 2] (mapv (comp :equilibrium-ratio val) (pairs document))))
      (is (= (step source) (step document)))
      (is (empty? (:groups document)))
      (is (= 32 (get-in document [:objects 16 :runs 1 :face])))
      (is (every? #(< % 0.025) (map path-difference (ink source) (ink document)))))))

(deftest native-resave-preserves-the-browser-edited-equilibrium-ellipse
  (let [arrow (fn [folder suffix]
                (-> (str "test/fixtures/" folder "/elliptical-equilibrium-" suffix ".cdxml")
                    (fs/readFileSync "utf8") cdxml/read :objects vals first))
        before (arrow "transfer" "edited")
        after (arrow "native" "resaved")
        fields [:arrow-type :head :tail :equilibrium-ratio :line-type :head-type]
        points (fn [{:keys [from to] {:keys [center major minor]} :arc}] [from to center major minor])
        [long short] (map :path (:shafts (arrows/layout before (drawing/style m/blank before))))
        sections (partition 2 1 (curves/samples long))]
    (is (= (select-keys before fields) (select-keys after fields)))
    (is (= 2 (:equilibrium-ratio before) (:equilibrium-ratio after)))
    (is (= 85.9 (get-in before [:arc :angle]) (get-in after [:arc :angle])))
    (is (< (abs (- (:shaft-spacing before) (:shaft-spacing after))) 0.02))
    (is (every? #(< % 0.006) (map v/distance (points before) (points after))))
    (doseq [fraction [0.25 0.5 0.75]
            :let [point (curves/point short fraction)
                  gap (apply min (map (fn [[a b]] (v/distance-line-section a b point)) sections))]]
      (is (< (abs (- gap (:shaft-spacing before))) 0.02)))))

(deftest an-edited-balanced-ellipse-keeps-a-linked-step-through-native-curves
  (let [input (-> (fs/readFileSync "test/fixtures/transfer/elliptical-equilibrium-edited.cdxml" "utf8")
                  (str/replace "ArrowEquilibriumRatio=\"200\"" "ArrowEquilibriumRatio=\"100\"")
                  cdxml/read)
        group (fn [document] (first (filter arrow-curves/group? (source/objects (chemdraw/write-for-transfer document)))))
        step {:id 15 :reactants [[10]] :products [[11]] :arrows [2] :above [{:object 12}]
              :manual-map [[10 11]] :atom-map [[10 11]]}
        edited (-> input
                   (assoc :nodes {10 {:pos [100 72] :elem :O} 11 {:pos [219 142] :elem :O}})
                   (assoc-in [:objects 12] {:kind :text :pos [170 84] :text "EtOH"})
                   (assoc-in [:objects 2 :shaft-spacing] 4.2)
                   (assoc-in [:schemes 14] [step]))]
    (is (arrow-curves/elliptical-pair? (get-in input [:objects 2])))
    (is (nil? (group input)))
    (is (= 1 (count (arrow-curves/carrier-ids (group edited)))))
    (is (= 4 (count (filter #(= 0x8008 (:tag %)) (:children (group edited))))))
    (doseq [reopened [(-> edited chemdraw/write-binary cdx/read chemdraw/read)
                      (-> edited cdxml/write-for-transfer cdxml/read)]
            :let [pair (get-in reopened [:objects 2])
                  restored (first (mapcat val (:schemes reopened)))]]
      (is (= 1 (:equilibrium-ratio pair)))
      (is (near? 4.2 (:shaft-spacing pair)))
      (is (near? 85.9 (get-in pair [:arc :angle])))
      (is (= step (select-keys restored (keys step))))
      (is (empty? (:groups reopened))))))

(deftest balanced-ellipse-ink-and-controls-survive-actual-native-saves
  (let [name "balanced-elliptical-equilibrium"
        prefix (str "test/fixtures/native/" name)
        input (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        xml (cdxml/read (fs/readFileSync (str prefix ".cdxml") "utf8"))
        binary (-> (fs/readFileSync (str prefix ".cdx")) cdx/read chemdraw/read)
        ink (fn [document]
              (let [arrow (first (vals (:objects document)))]
                (arrows/painted-paths arrow (drawing/style document arrow))))
        authored (ink input)
        saved (native-cubic-paths (str prefix ".svg"))]
    (is (= 4 (count authored)))
    (doseq [[path native] (map vector authored (map saved [0 1 2 4]))]
      (is (< (path-difference path native) 0.001)))
    (doseq [document [xml binary]
            :let [[pair] (vals (:objects document))]]
      (is (= 1 (count (:objects document)) (:equilibrium-ratio pair)))
      (is (arrow-curves/elliptical-pair? pair))
      (is (empty? (:groups document)))
      (is (= 4 (count (ink document))))
      (is (every? #(< % 0.012) (map path-difference authored (ink document)))))))

(deftest native-balanced-elliptical-reaction-retains-the-map-and-caption
  (let [name "test/fixtures/native/linked-balanced-elliptical-equilibrium"]
    (doseq [document [(-> (str name ".cdx") fs/readFileSync cdx/read chemdraw/read)
                      (-> (fs/readFileSync (str name ".cdxml") "utf8") cdxml/read)]
            :let [step (first (mapcat val (:schemes document)))
                  arrow (get-in document [:objects (first (:arrows step))])
                  caption (get-in document [:objects (:object (first (:above step)))])]]
      (is (= 2 (count (:objects document)) (count (:bonds document))))
      (is (arrow-curves/elliptical-pair? arrow))
      (is (= 1 (:equilibrium-ratio arrow)))
      (is (near? 4.2 (:shaft-spacing arrow)))
      (is (= [[4 5]] (:reactants step)))
      (is (= [[7 8]] (:products step)))
      (is (= [[4 7]] (:manual-map step) (:atom-map step)))
      (is (= [18 18] (mapv #(get-in document [:nodes % :isotope]) [4 7])))
      (is (= "H2O" (:text caption)))
      (is (= ["Helvetica" "2" 32] ((juxt :font :text :face) (second (:runs caption))))))))

(deftest independently-rendered-native-bezier-heads
  (doseq [[fixture controls tolerance]
          [["bezier-handles" [[2 0 1] [3 2 3] [4 4 5]] 0.001]
           ["arrow-styles" [[3 0 1] [6 2 3]] 0.021]]
          :let [filename (str "test/fixtures/native/" fixture)
                document (cdxml/read (fs/readFileSync (str filename ".cdxml") "utf8"))
                shafts (native-cubic-paths (str filename ".svg"))
                outlines (native-line-outlines (str filename ".svg"))]
          [id shaft-index head-index] controls
          :let [arrow (get-in document [:objects id])
                layout (arrows/layout arrow (drawing/style document arrow))
                actual-shaft (get-in layout [:shafts 0 :path])
                actual-vertices (mapv first (get-in layout [:heads 0 :contour]))
                expected-shaft (shafts shaft-index)
                expected-vertices (outlines head-index)]]
    (is (= (count expected-shaft) (count actual-shaft)))
    (is (= (count expected-vertices) (count actual-vertices)))
    (is (< (apply max (map v/distance (mapcat identity expected-shaft) (mapcat identity actual-shaft))) 0.005))
    (is (< (apply max (map v/distance expected-vertices actual-vertices)) tolerance)
        (str fixture " curve " id))
    (when (= fixture "arrow-styles")
      (let [[from control control2 to] (first (:beziers arrow))
            type (if (= :half-left (:head arrow)) "fishhook" "normal")
            command {:op "arrow" :from from :to to :control control :control2 control2
                     :arrow-type type :head-profile "chemdraw"}
            {created :document} (agent/execute {:document (assoc m/blank :style (:style document))} command)
            fresh (get-in created [:objects 1])]
        (is (= layout (arrows/layout fresh (drawing/style created fresh))))
        (is (empty? (chemdraw/arrow-warnings created)))))))

(defn verify-native-waves [document filename waves]
  (let [native (native-cubic-paths filename)]
    (doseq [[id path-index] waves
            :let [object (get-in document [:objects id])
                  actual (get-in (arrows/layout object (drawing/style document object)) [:shafts 0 :path])
                  expected (get native path-index)]]
      (is (= :wavy (:line-type object)))
      (is (= (count expected) (count actual)))
      (let [error (apply max 0 (map v/distance (mapcat identity expected) (mapcat identity actual)))]
        (is (< error 0.001) (str "Wave " id " control point difference " error " pt"))))))

(deftest native-wavy-shaft-placement
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/arrow-styles.cdxml" "utf8"))]
    (verify-native-waves document "test/fixtures/native/arrow-styles.svg" [[13 18]]))
  (when-let [source (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (when-let [target (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (-> (fs/readFileSync source) cdx/read chemdraw/read)]
        (verify-native-waves document target [[5862 144] [5865 180]])))))

(defn native-equilibrium-comparison [document svg id [shaft-a shaft-b head-a head-b]]
  (let [object (get-in document [:objects id])
        {:keys [shafts heads]} (arrows/layout object (drawing/style document object))
        native (native-cubic-paths svg)
        paths (array-seq (.getElementsByTagName (xml/parse (fs/readFileSync svg "utf8")) "path"))
        axis (fn [index]
               (let [data (.getAttribute (nth paths index) "d")
                     [a b c d] (map #(v/scale (vec %) 0.05)
                                   (partition 2 (map js/Number (re-seq #"-?\d+(?:\.\d+)?" data))))]
                 (if c [(curves/line (curves/interpolate a d 0.5) (curves/interpolate b c 0.5))]
                   [(curves/line a b)])))]
    {:shaft (apply max (map #(path-difference (axis %1) (:path %2)) [shaft-a shaft-b] shafts))
     :head (apply max (map #(path-difference (native %1) (:contour %2)) [head-a head-b] heads))}))

(deftest native-equilibrium-contours
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/arrow-styles.cdxml" "utf8"))
        {:keys [shaft head] :as comparison} (native-equilibrium-comparison document "test/fixtures/native/arrow-styles.svg" 11 [9 10 11 13])]
    (is (< shaft 0.025) (str comparison))
    (is (< head 0.035) (str comparison)))
  (when-let [source (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (when-let [svg (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (-> (fs/readFileSync source) cdx/read chemdraw/read)
            {:keys [shaft head] :as comparison} (native-equilibrium-comparison document svg 5866 [181 182 183 185])]
        (println "Reference equilibrium shaft endpoint difference" shaft "pt; head contour difference" head "pt")
        (is (< shaft 0.001) (str comparison))
        (is (< head 0.005) (str comparison))))))

(deftest native-straight-equilibrium-heads-extend-only-at-equal-balance
  (doseq [[name starts] [["straight-equilibrium-heads" [0 6 12 18 22 28 34 40 46 52 58]]
                          ["short-straight-equilibrium" [0 6 12 18 24 30]]]
          :let [document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                svg (str "test/fixtures/native/" name ".svg")]]
    (doseq [[index start] (map-indexed vector starts)
            :let [id (inc index)
                  back (if (= [name id] ["straight-equilibrium-heads" 4]) 3 4)
                  paths (mapv #(+ start %) [0 1 2 back])
                  {:keys [shaft head] :as comparison} (native-equilibrium-comparison document svg id paths)]]
      (is (< shaft 0.014) (str name " " id " " comparison))
      (is (< head 0.06) (str name " " id " " comparison)))))

(deftest native-mixed-barbs-follow-their-painted-shafts
  (let [name "mixed-equilibrium-barbs"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        svg (str "test/fixtures/native/" name ".svg")]
    (doseq [id (range 1 12)
            :let [start (* 6 (dec id))
                  {:keys [shaft head] :as comparison}
                  (native-equilibrium-comparison document svg id (mapv #(+ start %) [0 1 2 4]))]]
      (is (< shaft 0.02) (str id " " comparison))
      (is (< head 0.06) (str id " " comparison)))
    (is (empty? (chemdraw/arrow-warnings document)))
    (is (not-any? arrow-curves/group? (source/objects (chemdraw/write-for-transfer document))))))

(deftest authored-mixed-barbs-stay-on-separate-shafts-in-native-formats
  (let [arrow (assoc (editor/arrow-draft :equilibrium [40 68] [94 68]) :tail :half-right :shaft-spacing 4.8)
        document (assoc m/blank :objects {1 arrow})
        paths (fn [doc] (let [arrow (get-in doc [:objects 1])]
                          (arrows/painted-paths arrow (drawing/style doc arrow))))
        authored (paths document)]
    (is (some arrow-curves/group? (source/objects (chemdraw/write-for-transfer document))))
    (doseq [reopened [(cdxml/read (cdxml/write-for-transfer document))
                      (chemdraw/read (cdx/read (chemdraw/write-binary document)))]]
      (is (= [:equilibrium :half-left :half-right]
             ((juxt :arrow-type arrows/head-shape arrows/tail-shape) (get-in reopened [:objects 1]))))
      (is (= 4 (count (paths reopened))))
      (is (every? #(< % 0.002) (map path-difference authored (paths reopened)))))))

(deftest older-straight-equilibrium-curve-groups-keep-editable-heads
  (let [arrow (-> (editor/arrow-draft :equilibrium [60 80] [110 80])
                  (assoc :shaft-spacing 3 :equilibrium-head-profile :legacy)
                  (m/transform-object (v/reflection-through [60 80] [110 80])))
        style (drawing/style m/blank arrow)
        projected (arrow-curves/project {:id 1 :children []} arrow style (constantly 0)
                                        (let [id (atom 1)] #(swap! id inc)))
        legacy-group (update-in projected [:children 4 :properties 0x8]
                                (fn [marker]
                                  (->> (str/replace (apply str (map char marker)) " :equilibrium-head-profile :legacy" "")
                                       (mapv #(.charCodeAt % 0)))))
        restored (arrow-curves/restore legacy-group {0 "#000000"} (:line-width style))]
    (is (= :legacy (:equilibrium-head-profile restored)))
    (is (= :equilibrium (:arrow-type restored)))
    (is (every? #(< % 0.001)
                (map path-difference (arrows/painted-paths arrow style)
                     (arrows/painted-paths restored (:style restored)))))))

(defn arc-comparisons [document native specs]
  (mapv (fn [[id shaft-index & head-indexes]]
          (let [object (get-in document [:objects id])
                {:keys [shafts heads]} (arrows/arc-layout object (arrows/head-style (drawing/style document object)))
                actual (:path (first shafts)) expected (get native shaft-index)]
            {:id id :segments (count actual) :native-segments (count expected)
             :shaft (path-difference expected actual)
             :heads (mapv #(path-difference (get native %1) (:contour %2)) head-indexes heads)
             :head-count (count heads) :native-head-count (count head-indexes)})) specs))

(defn verify-arc-comparisons [comparisons shaft-tolerance head-tolerance]
  (doseq [{:keys [segments native-segments head-count native-head-count shaft heads] :as comparison} comparisons]
    (is (= native-segments segments) (str comparison))
    (is (= native-head-count head-count) (str comparison))
    (is (< shaft shaft-tolerance) (str comparison))
    (is (every? #(< % head-tolerance) heads) (str comparison))))

(deftest a-fitted-full-head-retains-its-join-on-native-resave
  (let [file "test/fixtures/native/tight-full-head"
        style (assoc (arrows/head-style m/reference-style) :line-width 3)
        arrow (assoc (editor/arrow-draft :normal [112 108] [124 108])
                     :arc {:center [118 108] :major [124 108] :minor [118 114] :angle -180})
        expected (vec (arrows/painted-paths arrow style))
        native-xml (cdxml/read (fs/readFileSync (str file ".cdxml") "utf8"))
        native-cdx (-> (fs/readFileSync (str file ".cdx")) cdx/read chemdraw/read)]
    (is (= [3 4] (mapv count expected)))
    (doseq [[document tolerance] [[native-xml 0.007] [native-cdx 0.0001]]]
      (let [[restored] (vals (:objects document))
            shapes (filter #(= 0x8008 (:tag %)) (source/objects (get-in document [:cdx-source :tree])))
            painted (mapv arrow-curves/unpacked-path shapes)]
        (is (= 1 (count (:objects document))))
        (is (= [3 4] (mapv count painted)))
        (is (every? #(< % tolerance) (map path-difference expected painted)))
        (is (= -180 (get-in restored [:arc :angle])))
        (is (< (abs (- 3 (get-in restored [:style :line-width]))) tolerance))
        (is (every? #(< % tolerance)
                    (map path-difference expected (arrows/painted-paths restored (drawing/style document restored)))))))))

(deftest both-fitted-equilibrium-joins-are-written-as-editable-curves
  (let [file "test/fixtures/transfer/tight-equilibrium-full-heads.cdxml"
        document (cdxml/read (fs/readFileSync file "utf8"))
        painted-paths (fn [doc] (let [[arrow] (vals (:objects doc))]
                                  (vec (arrows/painted-paths arrow (drawing/style doc arrow)))))
        expected (painted-paths document)
        binary (chemdraw/read (cdx/read (chemdraw/write-binary document)))
        xml (cdxml/read (cdxml/write-for-transfer document))]
    (is (= 4 (count expected)))
    (doseq [reopened [document binary xml]
            :let [tree (get-in reopened [:cdx-source :tree])
                  shapes (filter #(= 0x8008 (:tag %)) (source/objects tree))
                  curves (mapv arrow-curves/unpacked-path shapes)
                  [arrow] (vals (:objects reopened))]]
      (is (= 1 (count (:objects reopened))))
      (is (= [:equilibrium :full :full] ((juxt :arrow-type arrows/head-shape arrows/tail-shape) arrow)))
      (is (= (mapv count expected) (mapv count curves)))
      (is (every? #(< % 0.001) (map path-difference expected curves)))
      (is (every? #(< % 0.001) (map path-difference expected (painted-paths reopened)))))))

(deftest independent-native-arc-shafts-and-heads
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/arc-controls.cdxml" "utf8"))
        native (native-cubic-paths "test/fixtures/native/arc-controls.svg")
        specs [[1 0] [2 1] [3 2] [4 3] [5 4] [6 5]
               [7 6 7] [8 9 10] [9 12 13] [10 15 16] [11 18 19] [12 21 22]
               [13 24 25] [14 27 28] [15 30 31 33] [16 35] [17 36 37] [18 39]]
        comparisons (arc-comparisons document native specs)]
    (is (= 18 (count (filter :arc (vals (:objects document)))) (count comparisons)))
    (verify-arc-comparisons comparisons 0.003 0.04)))

(deftest reshaped-short-carbonyl-arc-matches-native-shaft-and-head
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/short-carbonyl-arc.cdxml" "utf8"))
        native (native-cubic-paths "test/fixtures/native/short-carbonyl-arc.svg")]
    (verify-arc-comparisons (arc-comparisons document native [[8 4 5]]) 0.01 0.15)))

(deftest shallow-bend-with-the-snap-override-survives-a-native-resave
  (let [name "arrow-drawer-shallow-bend"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        saved (-> (fs/readFileSync (str "test/fixtures/native/" name ".cdx")) cdx/read chemdraw/read)
        [_ original] (first (:objects document))
        [_ reopened] (first (:objects saved))
        paths (native-cubic-paths (str "test/fixtures/native/" name ".svg"))]
    (is (near? 5.7 (get-in original [:arc :angle])))
    (is (near? 5.7 (get-in reopened [:arc :angle])))
    (is (near-point? (:from original) (:from reopened)))
    (is (near-point? (:to original) (:to reopened)))
    (verify-arc-comparisons (arc-comparisons document paths [[1 0 1]]) 0.01 0.05)))

(deftest retargeted-arc-keeps-its-profile-and-oxygen-attachment-through-a-native-resave
  (let [file "retargeted-mechanism-arrow"
        source (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" file ".cdxml") "utf8"))
        native (-> (fs/readFileSync (str "test/fixtures/native/" file ".cdx")) cdx/read chemdraw/read)
        vector-paths (native-cubic-paths (str "test/fixtures/native/" file ".svg"))
        original (get-in source [:objects 8])
        [id roundtrip] (first (filter (comp :arc second) (:objects native)))]
    (is (= 3 (count (:bonds source)) (count (:bonds native))))
    (is (= :O (:elem (get-in native (get-in roundtrip [:anchors :to :item])))))
    (is (nil? (get-in roundtrip [:anchors :from])))
    (is (near? (get-in original [:arc :angle]) (get-in roundtrip [:arc :angle])))
    (doseq [end [:from :to]]
      (is (< (v/distance (original end) (roundtrip end)) 0.01)))
    (verify-arc-comparisons (arc-comparisons native vector-paths [[id 4 5]]) 0.015 0.05)))

(deftest a-curved-arrow-refitted-by-an-atom-label-keeps-its-bond-and-contour-in-chemdraw
  (let [file "mechanism-bond-label"
        source (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" file ".cdxml") "utf8"))
        saved (-> (fs/readFileSync (str "test/fixtures/native/" file ".cdx")) cdx/read chemdraw/read)
        paths (native-cubic-paths (str "test/fixtures/native/" file ".svg"))
        [_ original] (first (filter (comp :arc second) (:objects source)))
        [id opened] (first (filter (comp :arc second) (:objects saved)))]
    (is (= 8 (count (:bonds source)) (count (:bonds saved))))
    (is (= (:anchors original) (:anchors opened)))
    (doseq [end [:from :to]]
      (is (near-point? (original end) (opened end))))
    (verify-arc-comparisons (arc-comparisons saved paths [[id 8 9]]) 0.015 0.05)))

(deftest native-reference-arc-shafts-and-heads
  (when-let [source (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (when-let [target (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (-> (fs/readFileSync source) cdx/read chemdraw/read)
            comparisons (arc-comparisons document (native-cubic-paths target) [[5863 145 146] [5864 177 178]])]
        (is (= 2 (count (filter :arc (vals (:objects document)))) (count comparisons)))
        (println "Native reference arcs: largest shaft difference" (apply max (map :shaft comparisons))
                 "pt; largest head difference" (apply max (mapcat :heads comparisons)) "pt")
        (verify-arc-comparisons comparisons 0.001 0.04)))))

(deftest native-reference-straight-arrowheads
  (when-let [cdx-path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (when-let [svg-path (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (-> (fs/readFileSync cdx-path) cdx/read chemdraw/read)
            native (native-head-paths (fs/readFileSync svg-path "utf8"))
            errors (for [[id object] (:objects document)
                         :when (and (= :arrow (:kind object)) (= :full (:head object)) (nil? (:arc object)))
                         :let [expected (first (filter #(near-point? (:to object) (ffirst %)) native))
                               actual (get-in (arrows/layout object (drawing/style document object)) [:heads 0 :contour])]]
                     {:id id :error (if expected (path-difference expected actual) js/Infinity)})
            worst (apply max-key :error errors)]
        (is (= 8 (count errors)))
        (println "Native arrow-head comparison:" (count errors) "heads; largest contour difference" (:error worst) "pt")
        (is (< (:error worst) 0.04) (str worst))))))

(deftest reference-arrow-semantics
  (when-let [path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [document (-> (fs/readFileSync path) cdx/read chemdraw/read)
          objects (:objects document)
          first-arrow (get objects 5860)
          curved (get objects 5863)
          equilibrium (get objects 5866)
          moved (m/transform-selection document #{[:objects 5863]} #(v/translate % [10 7]))
          restored (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)]
      (is (= :cross (:no-go first-arrow)))
      (is (near? 5.4968683 (get-in first-arrow [:style :head-length])))
      (is (= :none (get-in objects [5862 :head])))
      (is (= :wavy (get-in objects [5862 :line-type])))
      (is (near? 62.1 (get-in curved [:arc :angle])))
      (is (= :equilibrium (:arrow-type equilibrium)))
      (is (= 3 (:equilibrium-ratio equilibrium)))
      (is (near-point? (get-in moved [:objects 5863 :arc :center]) (get-in restored [:objects 5863 :arc :center])))
      (is (= (get-in curved [:style :head-width]) (get-in restored [:objects 5863 :style :head-width]))))))
