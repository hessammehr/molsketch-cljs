(ns molsketch-cljs.annotations-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn- site [properties orders]
  (reduce (fn [document [pos order]]
            (let [[document id] (m/add-atom document pos)]
              (m/connect document 1 id {:order order})))
          (first (m/add-atom m/blank [60 60] properties))
          (map vector [[45 60] [75 60] [60 75] [60 45]] orders)))

(defn- pairs [document]
  (filterv #(= :lone-pair (:symbol %)) (drawing/atom-symbols document 1)))

(deftest an-automatic-charge-makes-room-for-positioned-marks
  (let [base (-> (site {:elem :O :charge -1} [1]) (annotations/adjust-charge 1 0 true))
        marks #(drawing/atom-symbols % 1)
        charge (first (marks base))
        offset (v/displacement (get-in base [:nodes 1 :pos]) (:pos charge))
        pair {:symbol :lone-pair :offset offset :separation [1.2 2.6]}
        nearby (update-in base [:nodes 1 :chemical-symbols] conj pair)
        [cleared pair] (marks nearby)
        pinned (assoc-in nearby [:nodes 1 :chemical-symbols 0 :offset] offset)]
    (is (= (:pos charge) (:pos pair)))
    (is (not= (:pos charge) (:pos cleared)))
    (is (not (v/boxes-intersect? (v/points-box (symbols/bounds cleared))
                                (v/points-box (symbols/bounds pair)))))
    (is (= (:pos charge) (:pos (first (marks pinned)))))
    (is (= -1 (get-in nearby [:nodes 1 :charge])))))

(deftest automatic-repositioning-keeps-the-pair-identity-and-skips-covered-ink
  (let [base (annotations/set-lone-pair (site {:elem :O :charge -1} [1]) 1 [82 60] true)
        original (first (pairs base))
        automatic (first (pairs (annotations/reset-lone-pair-position base 1 0)))
        [[l t] [r b]] (symbols/bounds automatic)
        panel (assoc (shapes/from-corners :rectangle [(- l 0.1) (- t 0.1)] [(+ r 0.1) (+ b 0.1)]) :filled? true)
        covered (assoc-in base [:objects (m/next-id base)] panel)
        moved (annotations/reset-lone-pair-position covered 1 0)
        available (first (pairs moved))]
    (is (< (second (:pos automatic)) 60))
    (is (not= (:pos automatic) (:pos available)))
    (is (= (:pair-id original) (:pair-id automatic) (:pair-id available)))
    (is (= (:bonds covered) (:bonds moved)))
    (is (= (:objects covered) (:objects moved)))
    (is (= -1 (get-in moved [:nodes 1 :charge])))))

(deftest move-a-pair-clear-of-own-ink-with-an-explicit-override
  (let [base (site {:elem :O :charge -1} [1])
        initial (annotations/add-lone-pair base 1)
        position (fn [drawing] (:pos (first (pairs drawing))))
        move (fn [drawing point options]
               (let [target (annotations/at drawing (position drawing) 2.5)]
                 (annotations/move-mark drawing target (v/displacement (:pos target) point) options)))
        label (v/box-center (apply into (:box (drawing/label-layout initial 1))))
        bond [51 61.2]
        overlapped (move initial bond {:allow-overlap? true})
        recovered (move initial [65 72] nil)]
    (is (thrown-with-msg? js/Error #"overlap an atom label" (move initial label nil)))
    (is (thrown-with-msg? js/Error #"overlap a bond" (move initial bond nil)))
    (is (= bond (position overlapped)))
    (is (= [50 61.2] (position (move overlapped [50 61.2] nil))))
    (is (= [65 72] (position recovered)))
    (is (= -1 (get-in recovered [:nodes 1 :charge])))
    (is (= (:bonds initial) (:bonds recovered)))))

(deftest keep-two-pairs-on-the-same-atom-distinguishable
  (let [document (-> (site {:elem :N :charge -1} [1])
                     (annotations/add-lone-pair 1) (annotations/add-lone-pair 1))
        [upper lower] (pairs document)
        move (fn [doc point options]
               (let [mark (annotations/resolve-mark doc {:atom 1 :symbol :lone-pair :pair-id (:pair-id lower)})]
                 (annotations/move-mark doc mark (v/displacement (:pos mark) point) options)))
        reposition #(annotations/set-lone-pair document 1 (:pos upper) true
                                             (symbols/pair-by-id (get-in document [:nodes 1]) (:pair-id lower)) %)
        stacked (move document (:pos upper) {:allow-overlap? true})
        clear-point [66 67]]
    (is (thrown-with-msg? js/Error #"overlap another lone pair" (move document (:pos upper) nil)))
    (is (thrown-with-msg? js/Error #"overlap another lone pair" (reposition nil)))
    (is (= (map :pos (pairs stacked)) (repeat 2 (:pos upper))))
    (is (< (v/distance (:pos upper) (:pos (second (pairs (reposition {:allow-overlap? true}))))) 1e-8))
    (is (= [(:pos upper) clear-point] (mapv :pos (pairs (move stacked clear-point nil)))))
    (is (= (mapv :pair-id (pairs document)) (mapv :pair-id (pairs stacked))))
    (is (= -1 (get-in stacked [:nodes 1 :charge])))
    (is (= 1 (m/hydrogens stacked 1)))))

(deftest the-native-resave-keeps-the-dragged-pair-and-circled-charge
  (doseq [fixture ["lone-pair-ink-clearance" "charge-next-to-lone-pair"]]
    (testing fixture
      (let [before (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" fixture ".cdxml") "utf8"))
            after (-> (fs/readFileSync (str "test/fixtures/native/" fixture ".cdx")) cdx/read chemdraw/read)
            marks #(drawing/atom-symbols % 2)
            [source-charge source-pair] (marks before)
            [native-charge native-pair] (marks after)]
        (is (= -1 (get-in before [:nodes 2 :charge]) (get-in after [:nodes 2 :charge])))
        (is (= [:circle-minus :lone-pair] (mapv :symbol (marks before)) (mapv :symbol (marks after))))
        (is (= [1 2] (m/ends (get-in before [:bonds 3])) (m/ends (get-in after [:bonds 3]))))
        (is (< (v/distance (:pos source-charge) (:pos native-charge)) 0.007))
        (is (every? #(< % 0.007) (map v/distance (symbols/dot-centres source-pair) (symbols/dot-centres native-pair))))))))

(deftest native-resave-keeps-two-pairs-and-the-chosen-mechanism-attachment
  (let [before (cdxml/read (fs/readFileSync "test/fixtures/transfer/two-addressable-lone-pairs.cdxml" "utf8"))
        after (-> (fs/readFileSync "test/fixtures/native/two-addressable-lone-pairs.cdx") cdx/read chemdraw/read)
        arrow #(first (filter (fn [object] (= :arrow (:kind object))) (vals (:objects %))))
        pair-marks #(filterv (fn [mark] (= :lone-pair (:symbol mark))) (drawing/atom-symbols % 2))
        [upper lower :as source-pairs] (pair-marks before)
        native-pairs (pair-marks after)]
    (is (= [-1 1] [(get-in before [:nodes 2 :charge]) (m/hydrogens before 2)]
                  [(get-in after [:nodes 2 :charge]) (m/hydrogens after 2)]))
    (is (= 2 (count native-pairs)))
    (is (not= (:pair-id upper) (:pair-id lower)))
    (is (= {:from {:item [:nodes 2] :pair-id (:pair-id upper)} :to {:item [:nodes 4]}}
           (:anchors (arrow before)) (:anchors (arrow after))))
    (doseq [[source native] (map vector source-pairs native-pairs)]
      (is (= (:pair-id source) (:pair-id native)))
      (is (every? #(< % 0.007) (map v/distance (symbols/dot-centres source) (symbols/dot-centres native)))))))

(deftest remove-several-marks-picked-from-one-drawing
  (let [donor (-> (site {:elem :O :charge -1} [1])
                  (annotations/add-lone-pair 1)
                  (annotations/add-lone-pair 1)
                  (annotations/adjust-charge 1 0 true)
                  (annotations/add-lone-pair 1))
        [first-pair second-pair charge last-pair] (drawing/atom-symbols donor 1)
        picked (mapv #(annotations/at donor (:pos %) 2) [first-pair second-pair charge])
        result (annotations/remove-marks donor picked)]
    (is (= [:lone-pair :lone-pair :circle-minus] (mapv :symbol picked)))
    (is (= [(:pair-id last-pair)] (mapv :pair-id (pairs result))))
    (is (= 0 (get-in result [:nodes 1 :charge] 0)))
    (is (= 1 (m/hydrogens result 1)))
    (is (= (:bonds donor) (:bonds result)))
    (is (= (get-in donor [:nodes 1 :pos]) (get-in result [:nodes 1 :pos])))))

(deftest lone-pair-capacity-counts-charge-hydrogen-bonds-and-unpaired-electrons
  (doseq [[label elem charge radical orders hydrogens capacity]
          [["methane" :C 0 0 [] 4 0]
           ["alkyl carbon" :C 0 0 [1] 3 0]
           ["carbanion" :C -1 0 [1] 2 1]
           ["carbocation" :C 1 0 [1] 2 0]
           ["alkyl radical" :C 0 2 [1] 2 0]
           ["singlet carbene" :C 0 1 [1 1] 0 1]
           ["triplet carbene" :C 0 3 [1 1] 0 0]
           ["ammonia" :N 0 0 [] 3 1]
           ["amide ion" :N -1 0 [] 2 2]
           ["ammonium" :N 1 0 [] 4 0]
           ["primary amine" :N 0 0 [1] 2 1]
           ["deprotonated primary amine" :N -1 0 [1] 1 2]
           ["primary ammonium" :N 1 0 [1] 3 0]
           ["imine" :N 0 0 [2] 1 1]
           ["nitrile" :N 0 0 [3] 0 1]
           ["pyridine nitrogen" :N 0 0 [2 1] 0 1]
           ["N-alkylpyridinium" :N 1 0 [2 1 1] 0 0]
           ["aminyl radical" :N 0 2 [1] 1 1]
           ["water" :O 0 0 [] 2 2]
           ["hydroxide" :O -1 0 [] 1 3]
           ["hydronium" :O 1 0 [] 3 1]
           ["alcohol" :O 0 0 [1] 1 2]
           ["alkoxide" :O -1 0 [1] 0 3]
           ["protonated alcohol" :O 1 0 [1] 2 1]
           ["carbonyl oxygen" :O 0 0 [2] 0 2]
           ["hydroxyl radical" :O 0 2 [] 1 2]
           ["phosphine" :P 0 0 [1 1 1] 0 1]
           ["pentavalent phosphorus" :P 0 0 [2 1 1 1] 0 0]
           ["sulfide" :S 0 0 [1 1] 0 2]
           ["tetravalent sulfur" :S 0 0 [2 1 1] 0 1]
           ["hexavalent sulfur" :S 0 0 [2 2 1 1] 0 0]
           ["borane" :B 0 0 [] 3 0]
           ["borohydride" :B -1 0 [] 4 0]
           ["alkyl fluoride" :F 0 0 [1] 0 3]
           ["chloride" :Cl -1 0 [] 0 4]
           ["hydrogen" :H 0 0 [1] 0 0]]]
    (testing label
      (let [document (site {:elem elem :charge charge :radical radical} orders)
            explicit (assoc-in document [:nodes 1 :hydrogen-count] hydrogens)]
        (is (= hydrogens (m/hydrogens document 1)))
        (is (= capacity (annotations/lone-pair-capacity document 1)
               (annotations/lone-pair-capacity explicit 1)))
        (is (= (pos? capacity) (annotations/can-add-pair? document 1))))))
  (testing "drawn hydrogens contribute through their bonds"
    (let [document (-> (site {:elem :N :charge -1} [1 1])
                       (assoc-in [:nodes 3 :elem] :H))]
      (is (zero? (m/hydrogens document 1)))
      (is (= 2 (annotations/lone-pair-capacity document 1)))))
  (testing "isotope, hidden hydrogens and base label styling leave the electron count alone"
    (let [document (site {:elem :O :isotope 18 :hide-hydrogens? true :label-face 1} [])]
      (is (= [2 2] [(m/hydrogens document 1) (annotations/lone-pair-capacity document 1)]))))
  (testing "opaque and fractional-valence source labels still accept explicit marks"
    (doseq [document [(site {:elem :O :label "opaque"} [])
                      (site {:elem :N} [1.5])
                      (site {:elem :Fe} [1])]]
      (is (nil? (annotations/lone-pair-capacity document 1)))
      (is (= 1 (count (pairs (annotations/add-lone-pair document 1))))))))

(deftest aromatic-nitrogen-charge-updates-written-hydrogens-and-pair-capacity
  (doseq [[hydrogens delta expected-charge expected-hydrogens capacity charged-capacity]
          [[1 -1 -1 0 1 2]
           [0 1 1 1 1 0]]]
    (let [neutral (site {:elem :N :hydrogen-count hydrogens} [1.5 1.5])
          marked (annotations/add-lone-pair neutral 1)
          charged (annotations/retain-lone-pairs marked (annotations/adjust-charge marked 1 delta true))
          restored (annotations/adjust-charge charged 1 (- delta) true)]
      (is (= capacity (annotations/lone-pair-capacity neutral 1)))
      (is (= expected-charge (get-in charged [:nodes 1 :charge])))
      (is (= expected-hydrogens (get-in charged [:nodes 1 :hydrogen-count])))
      (is (= charged-capacity (annotations/lone-pair-capacity charged 1)))
      (is (= (min capacity charged-capacity) (count (pairs charged))))
      (is (= hydrogens (get-in restored [:nodes 1 :hydrogen-count])))
      (is (= capacity (annotations/lone-pair-capacity restored 1))))))

(deftest repeated-placement-fills-available-sides-without-changing-the-ion
  (doseq [[properties orders capacity]
          [[{:elem :N :charge -1 :hydrogen-count 1} [1] 2]
           [{:elem :O :charge -1} [1] 3]
           [{:elem :Cl :charge -1} [] 4]
           [{:elem :O :charge 1} [1] 1]]]
    (let [document (site properties orders)
          full (nth (iterate #(annotations/add-lone-pair % 1) document) capacity)
          placed (pairs full)]
      (is (= capacity (count placed) (count (set (map :offset placed))) (count (set (map :pair-id placed)))))
      (is (= (m/hydrogens document 1) (m/hydrogens full 1)))
      (is (= (:charge properties) (get-in full [:nodes 1 :charge])))
      (is (= (:bonds document) (:bonds full)))
      (is (thrown-with-msg? js/Error #"different charge or hydrogen count" (annotations/add-lone-pair full 1)))))
  (let [document (site {:elem :N :charge -1} [1])
        once (annotations/set-lone-pair document 1 [60 0] true)]
    (is (= once (annotations/set-lone-pair once 1 [60 0] true)))
    (is (empty? (pairs (annotations/set-lone-pair once 1 [60 0] false))))))

(deftest changing-charge-or-bond-valence-reconciles-shown-pairs
  (let [anion (-> (site {:elem :N :charge -1 :hydrogen-count 1} [1])
                  (annotations/add-lone-pair 1) (annotations/add-lone-pair 1))
        linked-id (:pair-id (second (pairs anion)))
        anchored (assoc-in anion [:objects (m/next-id anion)]
                            {:kind :arrow :from [64 69] :to [86 80]
                             :anchors {:from {:item [:nodes 1] :pair-id linked-id}}})
        state (assoc (editor/create anchored) :selection #{[:nodes 1]})
        neutral (editor/adjust-charge state 1 true)
        doc (editor/document neutral)]
    (is (= [nil 2] ((juxt :charge :hydrogen-count) (get-in doc [:nodes 1]))))
    (is (= [linked-id] (mapv :pair-id (pairs doc))))
    (is (= linked-id (get-in doc [:objects (m/next-id anion) :anchors :from :pair-id])))
    (is (= anchored (editor/document (editor/undo neutral))))
    (let [triple (m/edit-bond anion (first (keys (:bonds anion))) {:order 3})]
      (is (= 1 (count (pairs (annotations/retain-lone-pairs anion triple))))))
    (let [no-h (m/edit-atom anion 1 (atoms/update-atom anion 1 {:hydrogen-count 0}))]
      (is (= (pairs anion) (pairs (annotations/retain-lone-pairs anion no-h)))))))

(deftest attached-marks-stop-near-the-atom-and-lone-pairs-turn
  (let [document (-> (site {:elem :O} [1])
                     (annotations/adjust-charge 1 -1 true)
                     (annotations/add-lone-pair 1))
        reach (annotations/attachment-reach document 1)
        directions [[1 0] [-1 2] [0 -1]]]
    (doseq [symbol [:circle-minus :lone-pair]
            direction directions]
      (let [mark (some #(when (= symbol (:symbol %)) %) (drawing/atom-symbols document 1))
            pick (annotations/at document (:pos mark) 2.5)
            destination (v/translate [60 60] (v/scale direction 600))
            moved (annotations/move-mark document pick (v/displacement (:pos mark) destination))
            result (some #(when (= symbol (:symbol %)) %) (drawing/atom-symbols moved 1))]
        (is (= symbol (:symbol pick)))
        (is (< (v/distance (v/normalize direction reach) (:offset result)) 1e-8))
        (is (= (:bonds document) (:bonds moved)))
        (is (= [-1 0] [(get-in moved [:nodes 1 :charge]) (m/hydrogens moved 1)]))
        (when (= symbol :lone-pair)
          (is (< (abs (v/inner-product (:offset result) (:separation result))) 1e-8))
          (is (= (:pair-id mark) (:pair-id result))))))
    (let [wide-label (assoc-in document [:nodes 1 :label] "XXXXXXXXXXXXXX")]
      (is (> (annotations/attachment-reach wide-label 1) reach))
      (is (<= (v/len (:offset (last (pairs (annotations/set-lone-pair wide-label 1 [120 80] true)))))
              (annotations/attachment-reach wide-label 1))))))

(deftest a-keyboard-nudge-moves-only-the-selected-atom-mark
  (let [charge (annotations/adjust-charge (site {:elem :O} [1]) 1 -1 true)
        label {:text "NH•" :size 12 :face 1 :color "#287080"}
        radical (site {:elem :N :radical 2 :hydrogen-count 1 :label "NH•" :label-runs [label]
                       :label-anchor :end :label-pos [69 60]} [1])]
    (doseq [[document symbol] [[charge :circle-minus] [radical :electron]]]
      (let [target {:atom 1 :symbol symbol}
            before (annotations/resolve-mark document target)
            state (assoc (editor/create document) :symbol-selection before)
            step (fn [state repeat?] (editor/nudge state "ArrowDown" [0 1] repeat?))
            preview (-> state (step false) (step true))
            pending (editor/document preview)
            committed (editor/finish-nudge preview)
            moved (editor/document committed)
            mark (editor/selected-symbol committed)
            beyond (reduce (fn [state _] (editor/nudge state "ArrowDown" [0 10] true))
                           (editor/nudge committed "ArrowDown" [0 10] false) (range 4))]
        (is (= document (editor/document (editor/cancel-nudge preview))))
        (is (= before (editor/selected-symbol (editor/cancel-nudge preview))))
        (is (= pending moved))
        (is (< (v/distance (v/translate (:pos before) [0 2]) (:pos mark)) 1e-8))
        (is (= (:bonds document) (:bonds moved)))
        (is (= (update-vals (:nodes document) :pos) (update-vals (:nodes moved) :pos)))
        (is (= (select-keys (get-in document [:nodes 1]) [:charge :radical :hydrogen-count])
               (select-keys (get-in moved [:nodes 1]) [:charge :radical :hydrogen-count])))
        (is (<= (v/len (get-in (editor/document beyond) [:nodes 1 :chemical-symbols 0 :offset]))
                (+ 1e-8 (annotations/attachment-reach moved 1))))
        (is (= document (editor/document (editor/undo committed))))))))

(deftest an-inline-electron-keeps-the-rest-of-its-styled-label-fixed-when-detached
  (let [label {:text "NH•" :size 12 :face 1 :color "#287080"}
        document (site {:elem :N :radical 2 :hydrogen-count 1 :label "NH•" :label-runs [label]
                        :label-anchor :end :label-pos [69 60]} [1])
        [a b] (:box (drawing/inline-doublet document 1))
        pos (v/box-center (into a b))
        pick (annotations/at document pos 2.5)
        moved (annotations/move-mark document pick [3 8])
        [mark] (drawing/atom-symbols moved 1)
        rest-of-label (fn [doc]
                        (mapv :pos (drawing/label-glyphs doc 1 (complement symbols/electron-glyph?))))]
    (is (= :electron (:symbol pick)))
    (is (= (update-vals (:nodes document) :pos) (update-vals (:nodes moved) :pos)))
    (is (= (:bonds document) (:bonds moved)))
    (is (= [(assoc label :text "NH")] (drawing/atom-runs moved 1)))
    (is (every? #(< % 1e-8) (map v/distance (rest-of-label document) (rest-of-label moved))))
    (is (< (v/distance (v/translate pos [3 8]) (:pos mark)) 1e-8))
    (is (= [2 1] ((juxt :radical :hydrogen-count) (get-in moved [:nodes 1]))))
    (is (= "#287080" (:color (drawing/style moved mark))))
    (is (nil? (drawing/inline-doublet moved 1)))
    (let [cleared (annotations/remove-mark document pick)]
      (is (= [nil 2] ((juxt :radical :hydrogen-count) (get-in cleared [:nodes 1])))))
    (let [duplicate-dot (-> document (assoc-in [:nodes 1 :label] "NH••")
                            (assoc-in [:nodes 1 :label-runs 0 :text] "NH••"))]
      (is (nil? (drawing/inline-doublet duplicate-dot 1))))))

(deftest detaching-a-native-doublet-keeps-its-bond-clearance
  (let [read-drawing #(cdxml/read (fs/readFileSync (str "test/fixtures/" %) "utf8"))
        before (read-drawing "transfer/legacy-keyboard-doublet.cdxml")
        native (read-drawing "native/moved-inline-doublet.cdxml")
        {[a b] :box} (drawing/inline-doublet before 2)
        mark (annotations/at before (v/box-center (into a b)) 2)
        after (annotations/move-mark before mark [-8 -12])
        axis #(drawing/visible-bond-axis % 1 2)
        glyphs #(mapv :pos (drawing/label-glyphs % 2 (complement symbols/electron-glyph?)))
        label-br #(get-in (drawing/label-layout % 2) [:native-box 1 0])]
    (is (= :electron (:symbol mark)))
    (is (= (glyphs before) (glyphs after)))
    (is (= (axis before) (axis after)))
    (is (< (label-br after) (label-br before)))
    (is (< (v/distance (second (axis after)) (second (axis native))) 0.005))))

(deftest separating-a-fixed-inline-charge-keeps-the-formula-in-place
  (doseq [[charge sign hydrogens symbol] [[1 "+" 3 :plus] [-1 "−" 1 :minus]]
          anchor [:end :middle :start]]
    (let [formula (cond-> [{:text "N" :size 12 :face 1} {:text "H" :size 12 :face 1}]
                    (> hydrogens 1) (conj {:text (str hydrogens) :size 12 :face 33}))
          label (conj formula {:text sign :size 12 :face 64 :color "#287080"})
          document (site {:elem :N :charge charge :hydrogen-count hydrogens
                          :label (apply str (map :text label)) :label-runs label
                          :label-anchor anchor :label-pos [63 63]} [1])
          mark (drawing/inline-unit-charge document 1)
          pos (v/box-center (into (first (:box mark)) (second (:box mark))))
          pick (annotations/at document pos 2.5)
          moved (annotations/move-mark document pick [3 -8])
          [graphic] (drawing/atom-symbols moved 1)
          circled-symbol (symbols/unit-charge-symbol charge true)
          glyphs #(mapv :pos (drawing/label-glyphs % 1 (fn [code] (not= sign (js/String.fromCodePoint code)))))]
      (testing (str charge " " anchor)
        (is (= symbol (:symbol pick) (:symbol graphic)))
        (is (nil? (drawing/inline-unit-charge moved 1)))
        (is (= formula (drawing/atom-runs moved 1)))
        (is (every? #(< % 1e-8) (map v/distance (glyphs document) (glyphs moved))))
        (is (< (v/distance (v/translate pos [3 -8]) (:pos graphic)) 1e-8))
        (is (= "#287080" (:color (drawing/style moved graphic))))
        (is (= [charge hydrogens] ((juxt :charge :hydrogen-count) (get-in moved [:nodes 1]))))
        (is (= (:bonds document) (:bonds moved)))
        (doseq [[source expected] [[document pos] [moved (:pos graphic)]]]
          (let [circled (annotations/set-charge-notation source 1 true)
                plain (annotations/set-charge-notation circled 1 false)
                [circle-mark] (drawing/atom-symbols circled 1)
                [plain-mark] (drawing/atom-symbols plain 1)]
            (is (= [circled-symbol symbol] (mapv :symbol [circle-mark plain-mark])))
            (is (every? #(< % 1e-8) (map #(v/distance expected (:pos %)) [circle-mark plain-mark])))
            (is (every? #(< % 1e-8) (map v/distance (glyphs document) (glyphs circled))))
            (is (= formula (drawing/atom-runs circled 1) (drawing/atom-runs plain 1)))
            (is (every? #(< % 1e-8) (map #(abs (- %1 (* symbols/circled-charge-scale %2)))
                                        (:span circle-mark) (:span plain-mark))))
            (is (= "#287080" (:color (drawing/style circled circle-mark)) (:color (drawing/style plain plain-mark))))
            (is (= [charge hydrogens] ((juxt :charge :hydrogen-count) (get-in plain [:nodes 1]))))
            (is (= (:bonds document) (:bonds circled) (:bonds plain)))))))))

(deftest unit-charge-preference-keeps-multiple-charges-in-formula-notation
  (let [initial (assoc (editor/create (site {:elem :Fe} [])) :selection #{[:nodes 1]})
        charge (fn [state delta] (editor/adjust-charge state delta true))
        symbols #(mapv :symbol (drawing/atom-symbols (editor/document %) 1))
        label #(apply str (map :text (drawing/atom-runs (editor/document %) 1)))
        one (charge initial 1)
        two (charge one 1)
        back (charge two -1)
        neutral (charge back -1)
        negative (charge neutral -1)]
    (is (= [:circle-plus] (symbols one) (symbols back)))
    (is (= "Fe2+" (label two)))
    (is (= "Fe" (label neutral) (label negative)))
    (is (empty? (symbols two)))
    (is (empty? (symbols neutral)))
    (is (= [:circle-minus] (symbols negative)))))

(deftest bracket-annotations-travel-with-the-pair-and-round-trip
  (doseq [shape [:square :round :curly]]
    (let [[document _] (brackets/add-pair (site {:elem :N} [1]) shape [31 38] [92 81] {})
          items (into #{} (map #(vector :objects %)) (keys (:objects document)))
          id (first (brackets/annotation-targets document items))
          charged (-> document (brackets/adjust-charge id -2) (brackets/toggle-transition-state id))
          annotation #(drawing/bracket-annotation % (get-in % [:objects id]))
          target (annotations/resolve-mark charged {:bracket id})
          moved (annotations/move-mark charged target [8 -12])
          shifted (m/transform-selection moved items #(v/translate % [13 9]))
          clamped (annotations/move-mark charged target [90 0])
          stretched (brackets/stretch-pair moved (brackets/selected-pair moved items) [1.2 1.3] [31 81])
          corner-relative #(v/displacement (brackets/annotation-end (get-in % [:objects id])) (:pos (annotation %)))
          copy (m/copy-document shifted items)]
      (is (= id (apply max (keys (:objects document)))))
      (is (= "‡ 2−" (:text (annotation shifted))))
      (is (= [8 -12] (v/displacement (:pos (annotation charged)) (:pos (annotation moved)))))
      (is (= [13 9] (v/displacement (:pos (annotation moved)) (:pos (annotation shifted)))))
      (is (< (apply v/distance (map corner-relative [moved stretched])) 1e-8))
      (is (< (abs (- (* 2 (get-in charged [:style :bond-length]))
                     (v/distance (:pos (annotation charged)) (:pos (annotation clamped))))) 1e-8))
      (is (= (:nodes document) (:nodes shifted)))
      (is (nil? (get-in (cdxml/read (cdxml/write charged)) [:objects id :annotation-pos])))
      (is (re-find #"‡ 2−" (svg/write shifted)))
      (doseq [format [:mol :sdf]]
        (is (some #(re-find #"omit overall bracket charges" %) (chemistry/mol-warnings shifted format))))
      (doseq [restored [copy (-> shifted cdxml/write cdxml/read)
                        (-> shifted chemdraw/write-binary cdx/read chemdraw/read)]]
        (is (= 2 (count (:objects restored))))
        (is (= "‡ 2−" (:text (annotation restored))))
        (is (< (apply v/distance (map corner-relative [shifted restored])) 0.001))
        (is (= #{id} (brackets/annotation-targets restored #{[:objects (dec id)]}))))
      (let [restored (-> shifted cdxml/write cdxml/read)
            excerpt (m/copy-document restored items)
            [pasted _ ids] (m/append-document restored excerpt [90 0])
            paste-id (ids [:objects id])
            reopened (-> pasted cdxml/write cdxml/read)
            cleared (-> restored (brackets/adjust-charge id 2) (brackets/toggle-transition-state id))
            rewritten (-> cleared cdxml/write cdxml/read)]
        (is (= 4 (count (:objects reopened))))
        (is (= "‡ 2−" (:text (annotation reopened))
               (:text (drawing/bracket-annotation reopened (get-in reopened [:objects paste-id])))))
        (is (nil? (annotation rewritten)))
        (is (nil? (get-in cleared [:objects id :annotation-pos])))
        (is (= 2 (count (:objects rewritten))))))))

(deftest native-resaves-retain-a-positioned-bracket-annotation
  (let [filename "positioned-bracket-annotation"
        read-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/" filename ".cdxml") "utf8"))
        original (read-xml "transfer")
        copies [(read-xml "native")
                (-> (fs/readFileSync (str "test/fixtures/native/" filename ".cdx")) cdx/read chemdraw/read)]
        marked #(some (fn [mark] (when (:transition-state? mark) mark)) (vals (:objects %)))
        offset (fn [document]
                 (let [mark (marked document)
                       pos (:pos (drawing/bracket-annotation document mark))]
                   (v/displacement (brackets/annotation-end mark) pos)))]
    (doseq [document copies]
      (is (= 2 (count (:objects document))))
      (is (= 6 (count (:bonds document))))
      (is (= "‡ −" (brackets/annotation-text (marked document))))
      (is (some? (:annotation-pos (marked document))))
      (is (< (v/distance (offset document) (offset original)) 0.01)))))
