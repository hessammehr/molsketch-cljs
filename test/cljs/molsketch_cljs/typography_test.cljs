(ns molsketch-cljs.typography-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn near? [a b] (< (abs (- a b)) 0.015))

(deftest measured-helvetica-label-bounds
  ;; Native ChemDraw reference: atom 24, OH, 10pt Helvetica, baseline below.
  (let [document (assoc m/blank :nodes {24 {:pos [75 111.70310974121094] :elem :O :hydrogen-count 1 :label-alignment :left}})
        layout (drawing/label-layout document 24)
        [x y] (:pos layout) [[left top] [right bottom]] (:box layout)]
    (is (near? 71.11083984375 x))
    (is (near? 115.38719177246094 y))
    (is (every? true? (map near? [71.50 108.02 85.37 115.60] [left top right bottom])))))

(deftest generated-isolated-formulas-match-native-order-and-neutral-bounds
  (let [draft (native/read (fs/readFileSync "test/fixtures/transfer/isolated-formulas.molsketch" "utf8"))
        saved (cdxml/read (fs/readFileSync "test/fixtures/native/isolated-formulas.cdxml" "utf8"))
        pairs (for [id (sort (keys (:nodes draft)))]
                [(drawing/label-layout draft id) (drawing/label-layout saved id)])
        label-text #(str/replace (apply str (map :text (:runs %))) "−" "-")
        neutral (filter #(= :right (:alignment (second %))) pairs)]
    (is (= 24 (count (:nodes saved)) (count pairs)))
    (is (= 9 (count neutral)))
    (doseq [[actual recorded] pairs]
      (is (= (label-text recorded) (label-text actual)))
      (is (= (:alignment recorded) (:alignment actual))))
    (doseq [[actual recorded] neutral]
      (is (every? #(< (abs %) 0.005) (map - (:pos actual) (:pos recorded))))
      (is (every? #(< (abs %) 0.005) (map - (flatten (:box actual)) (flatten (:box recorded))))))))

(defn native-svg-text [{:keys [attrs] :as node}]
  (let [[scale _ _ _ x y] (map js/parseFloat (re-seq #"-?[0-9.]+" (attrs "transform")))
        size (js/parseFloat (second (re-find #"([0-9]+)px" (attrs "style"))))]
    {:text (str/trim (cdxml/contents node)) :x x :y y :size (* scale size)}))

(defn text-offsets [runs]
  (reductions + 0 (map (comp count :text) runs)))

(defn- svg-path-translation [elements]
  (let [matrix (get-in (first (filter #(= "path" (:name %)) elements)) [:attrs "transform"])]
    (mapv js/parseFloat (take-last 2 (re-seq #"-?[0-9.]+" matrix)))))

(defn- compare-label-positions [document ids native-runs [sx sy] [x-limit y-limit]]
  (reduce (fn [remaining id]
            (let [{:keys [style runs pos anchor]} (drawing/label-layout document id)
                  layout (typography/layout style runs)
                  actual (for [{:keys [x y size line run]} (:runs layout)]
                           {:text (:text run) :size size
                            :x (+ (first pos) x (typography/anchor-offset layout anchor line) sx)
                            :y (+ (second pos) y sy)})
                  electron? (some #(= :electron (:symbol %)) (get-in document [:nodes id :chemical-symbols]))
                  length (cond-> (last (text-offsets actual)) electron? inc)
                  [target remainder] (split-at (count (take-while #(< % length) (text-offsets remaining))) remaining)
                  target (if electron? (butlast target) target)
                  at-offset (zipmap (text-offsets actual) actual)
                  coordinates (juxt :x :y :size)]
              (is (= (apply str (map :text target)) (apply str (map :text actual))) (str "Atom " id))
              (doseq [[run offset] (map vector target (text-offsets target))]
                (let [[dx dy ds :as error] (map - (coordinates run) (coordinates (at-offset offset)))]
                  (is (and (< (abs dx) x-limit) (< (abs dy) y-limit) (zero? ds))
                      (str "Atom " id ", run at " offset ", error " error))))
              remainder))
          native-runs ids))

(deftest selected-atom-labels-match-native-italic-isotope-metrics
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/selected-atom-labels.cdxml" "utf8"))
        svg (xml/parse (fs/readFileSync "test/fixtures/native/selected-atom-labels.svg" "utf8"))
        native (mapv native-svg-text (filter #(= "text" (:name %))
                                            (:children (xml/element-tree (.-documentElement svg)))))
        drawn (vec (for [[id node] (sort-by key (:nodes document)) :when (= :O (:elem node))
                         :let [{:keys [pos style runs]} (drawing/label-layout document id)]
                         {:keys [x y size run]} (:runs (typography/layout style runs))]
                     {:text (:text run) :x (+ (first pos) x) :y (+ (second pos) y) :size size}))
        relative (fn [runs]
                   (let [{x0 :x y0 :y} (first runs)]
                     (mapv (fn [{:keys [x y size]}] [(- x x0) (- y y0) size]) runs)))]
    (is (= ["18" "O" "18" "OH"] (mapv :text drawn) (mapv :text native)))
    (is (every? #(< (abs %) 0.001)
                (map - (flatten (relative drawn)) (flatten (relative native)))))))

(deftest isolated-formulas-match-absolute-positions-in-the-native-vector
  (let [authored (native/read (fs/readFileSync "test/fixtures/transfer/isolated-formulas.molsketch" "utf8"))
        imported (cdxml/read (fs/readFileSync "test/fixtures/native/isolated-formulas.cdxml" "utf8"))
        binary (-> authored chemdraw/write-binary cdx/read chemdraw/read)
        editable-xml (-> authored cdxml/write cdxml/read)
        svg (xml/parse (fs/readFileSync "test/fixtures/native/isolated-formulas.svg" "utf8"))
        texts (filter #(= "text" (:name %)) (:children (xml/element-tree (.-documentElement svg))))
        native-runs (map native-svg-text texts)
        ids (sort (keys (:nodes authored)))
        ;; The unchanged, centred 8pt caption registers the SVG to the page
        ;; independently of the atom-label positions under test.
        witness (first (filter #(and (= "C" (:text %)) (= 8 (:size %))) native-runs))
        caption (first (filter #(= "C" (:text %)) (vals (:objects authored))))
        note (typography/layout (drawing/style authored caption) (captions/runs caption))
        [cx cy] (:pos caption)
        shift-x (- (:x witness) (+ cx (typography/anchor-offset note (:text-anchor caption) 0)))
        shift-y (- (:y witness) cy)
        authored-runs (map (fn [run]
                             (if (= "-" (:text run))
                               (-> run (assoc :text "−") (update :x + 0.8) (update :y - 0.6))
                               run)) native-runs)]
    (compare-label-positions authored ids authored-runs [shift-x shift-y] [0.008 0.002])
    (compare-label-positions imported ids native-runs [shift-x shift-y] [0.008 0.002])
    (doseq [document [binary editable-xml]]
      (compare-label-positions document ids authored-runs [shift-x shift-y] [0.008 0.002]))
    (let [id 27
          pos (v/translate (get-in imported [:nodes id :label-pos]) [2 -2])
          manual (assoc-in imported [:nodes id :label-pos] pos)]
      (is (= pos (:pos (drawing/label-layout manual id)))))
    (is (= 2 (get-in binary [:nodes 35 :radical])))
    (is (= [:electron] (mapv :symbol (drawing/atom-symbols binary 35))))))

(deftest a-native-formula-edit-invalidates-the-formal-minus-marker
  (let [drawing (assoc m/blank :nodes {1 {:pos [50 50] :elem :Br :charge -1}})
        source (cdxml/write drawing)
        read-back (cdxml/read source)
        revised (cdxml/read (str/replace source ">Br-</s>" ">Cl-</s>"))]
    (is (= ["Br" "−"] (mapv :text (:runs (drawing/label-layout read-back 1)))))
    (is (= ["Cl" "-"] (mapv :text (:runs (drawing/label-layout revised 1)))))
    (is (= -1 (get-in revised [:nodes 1 :charge])))))

(deftest bonded-script-positions-match-the-rendered-native-artwork
  (let [read-xml #(cdxml/read (fs/readFileSync % "utf8"))
        draft (read-xml "test/fixtures/transfer/inline-label-baselines.cdxml")
        recorded (read-xml "test/fixtures/native/inline-label-baselines.cdxml")
        svg (xml/parse (fs/readFileSync "test/fixtures/native/inline-label-baselines.svg" "utf8"))
        children (:children (xml/element-tree (.-documentElement svg)))
        translation (svg-path-translation children)
        native-runs (map native-svg-text (filter #(= "text" (:name %)) children))
        ids (sort (keep (fn [[id node]] (when (seq (:label-runs node)) id)) (:nodes recorded)))]
    (is (= 16 (count ids)))
    (doseq [document [draft recorded]]
      (is (empty? (compare-label-positions document ids native-runs translation [0.009 0.002]))))
    (let [id (first ids)
          original (get-in recorded [:nodes id :label-pos])
          {:keys [pos native-pos]} (drawing/label-layout recorded id)
          shifted (v/translate original [0 -2])
          custom (assoc-in recorded [:nodes id :label-pos] shifted)]
      (is (< 0.8 (- (second original) (second pos))))
      (is (= (first original) (first native-pos)))
      (is (= shifted (:pos (drawing/label-layout custom id)))))))

(deftest stacked-formulas-anchor-the-atom-and-pack-the-script-rows
  (doseq [fixture ["stacked-helvetica-10" "stacked-arial-15"]
          :let [source (fs/readFileSync (str "test/fixtures/native/" fixture ".cdxml") "utf8")
                saved (cdxml/read source)
                draft (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" fixture ".cdxml") "utf8"))
                svg (xml/parse (fs/readFileSync (str "test/fixtures/native/" fixture ".svg") "utf8"))
                children (:children (xml/element-tree (.-documentElement svg)))
                shift-y (->> (get-in (first (filter #(= "path" (:name %)) children)) [:attrs "transform"])
                             (re-seq #"-?[0-9.]+") last js/parseFloat)
                neutral (take 4 (map native-svg-text (filter #(= "text" (:name %)) children)))
                labels #(into {} (map (juxt (comp :text :run) identity))
                              (:runs (typography/layout (:style %) (:runs %))))]]
    (is (= source (cdxml/write saved)))
    (doseq [document [draft saved]
            [id name-order] [[102 ["N" "H"]] [108 ["H" "N"]]
                             [114 ["N" "H" "2" "+"]] [120 ["+" "H" "2" "N"]]
                             [126 ["15" "N" "H"]] [132 ["H" "15" "N"]]
                             [138 ["15" "N" "H" "2" "+"]] [144 ["+" "H" "2" "15" "N"]]]
            :let [{:keys [style runs pos] :as label} (drawing/label-layout document id)
                  layout (typography/layout style runs)
                  [x y] (get-in document [:nodes id :pos])
                  principal (typography/attachment style layout "N" false)
                  by-text (labels label)
                  rows (map #(reduce typography/union-box nil (map :box %))
                            (partition-by :line (:runs layout)))]]
      (is (= name-order (mapv (comp :text :run) (:runs layout))))
      (is (< (abs (- (+ (first pos) (:x principal)) x)) 0.012))
      (is (< (abs (- (+ (second pos) (:y principal)) y (/ (:ascent principal) 2))) 0.02))
      (is (= (:x (by-text "N")) (:x (by-text "H"))))
      (when-let [charge (by-text "+")]
        (is (= (:x (by-text "N")) (:x charge))))
      (is (every? (fn [[upper lower]] (< (get-in upper [1 1]) (get-in lower [0 1]))) (partition 2 1 rows))))
    (doseq [[id target] (map vector [102 108] (partition 2 neutral))
            :let [{:keys [style runs pos]} (drawing/label-layout saved id)
                  actual (:runs (typography/layout style runs))]]
      (doseq [[run reference] (map vector actual target)]
        (is (< (abs (- (+ (second pos) (:y run) shift-y) (:y reference))) 0.055))))
    (let [offset [0 -2]
          id 120
          shifted (-> saved (update-in [:nodes id :label-pos] v/translate offset)
                      (update-in [:nodes id :label-box] #(mapv (fn [point] (v/translate point offset)) %)))]
      (is (= (get-in shifted [:nodes id :label-pos]) (:pos (drawing/label-layout shifted id)))))))

(deftest native-resaves-restore-a-stack-only-for-the-saved-formula-and-bond-directions
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/stacked-ring-labels-resaved.cdx"))
        restored (chemdraw/read tree)
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/stacked-ring-labels-resaved.cdxml" "utf8"))
        id 5
        neighbour (first (sort (m/neighbours restored id)))
        path (get-in restored [:nodes neighbour :cdx-path])
        moved (assoc-in tree (conj path :properties 0x200)
                        (cdx/point (v/translate (get-in restored [:nodes neighbour :pos]) [1 -1])))
        atom-path (get-in restored [:nodes id :cdx-path])
        changed (assoc-in tree (conj atom-path :properties 0x421) (cdx/bytes 2 1))
        alignments #(mapv (fn [id] (:alignment (drawing/label-layout % id))) [5 15])]
    (is (= [:above :below] (alignments restored) (alignments xml)))
    (is (= [:left :below] (alignments (chemdraw/read moved))))
    (is (= [:left :below] (alignments (chemdraw/read changed))))
    (is (some #(str/includes? % "ChemDraw can reflow stacked atom labels") (chemdraw/export-warnings restored)))
    (is (some #(str/includes? % "ChemDraw can reflow stacked atom labels") (cdxml/export-warnings xml)))))

(deftest imported-script-labels-use-the-ink-for-picking-and-cropping
  (let [source (fs/readFileSync "test/fixtures/native/isolated-formulas.cdxml" "utf8")
        document (cdxml/read source)
        id 27
        {:keys [runs style pos anchor box native-box]} (drawing/label-layout document id)
        stored-top (get-in native-box [0 1])
        ink-top (get-in box [0 1])
        horizontal (inc (get-in box [0 0]))
        phantom [horizontal (/ (+ stored-top ink-top) 2)]
        ink [horizontal (inc ink-top)]
        rebuilt (-> document (dissoc :cdx-source) chemdraw/write-binary cdx/read chemdraw/read)]
    (is (< 3 (- ink-top stored-top) 4))
    (is (= box (typography/bounds style {:text-anchor anchor} runs pos)))
    (is (= (vec (flatten box)) (drawing/bounds document [id] [])))
    (is (= native-box (get-in document [:nodes id :label-box])))
    (is (= native-box (get-in rebuilt [:nodes id :label-box])))
    (is (nil? (editor/atom-at document phantom 0.5)))
    (is (= id (editor/atom-at document ink 0.5)))
    (is (= source (cdxml/write document)))))

(deftest measured-kerning-and-subscript-position
  (let [font m/default-style
        caption (typography/measure-run font {:text "Vancomycin"})
        ammonium (typography/layout font (drawing/formula-runs "NH2"))]
    (is (near? 53.076171875 (get-in caption [:box 1 0])))
    (is (near? 2.3 (:y (last (:runs ammonium)))))
    (is (= 7.5 (:size (last (:runs ammonium)))))
    (is (not (.includes (str (drawing/rich-text m/blank {} (drawing/formula-runs "NH2") [0 0])) "baseline-shift")))))

(deftest kerning-uses-portable-inline-css
  (let [text (drawing/rich-text m/blank {} [{:text "Vancomycin"}] [0 0])
        exported (xml/hiccup text)]
    (is (= {:font-kerning "normal"} (get-in text [1 :style])))
    (is (.includes exported "style=\"font-kerning:normal\""))))

(deftest nearly-vertical-bonds-keep-hydroxyl-labels-balanced
  (let [document (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [0.066 30] :elem :O}}
                        :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        layout (drawing/label-layout document 2)]
    (is (= :left (drawing/automatic-label-alignment document 2)))
    (is (= "OH" (apply str (map :text (:runs layout)))))))

(deftest two-letter-elements-attach-at-the-near-character
  (let [document (assoc m/blank :nodes {1 {:pos [0 0] :elem :Cl} 2 {:pos [-30 0]}}
                        :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        left (drawing/label-layout document 1)
        right (drawing/label-layout (assoc-in document [:nodes 2 :pos] [30 0]) 1)]
    ;; The C faces the bond on the left, and the l faces it on the right.
    (is (near? -3.18115234375 (first (:pos left))))
    (is (near? 0.439453125 (first (:pos right))))
    (is (near? 3.58642578125 (second (:pos left))))
    (is (near? 3.58642578125 (second (:pos right))))))

(deftest reversed-labels-keep-charges-at-the-outer-end
  (let [document (assoc m/blank :nodes {1 {:pos [0 0] :elem :N :charge 1 :isotope 15} 2 {:pos [30 0]}}
                        :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        layout (drawing/label-layout document 1)]
    (is (= "+H315N" (apply str (map :text (:runs layout)))))
    (is (near? 2.8466796875 (first (:pos layout))))))

(deftest caption-bounds-include-styled-lines-and-anchors
  (let [runs [{:text "W\ni" :face 1 :size 20}]
        entity {:kind :text :pos [50 80] :text-anchor "end" :runs runs}
        document (assoc m/blank :objects {1 entity})
        measured (typography/bounds m/default-style entity runs (:pos entity))
        [left top right bottom] (drawing/bounds document)]
    (is (= [left top right bottom] (vec (flatten measured))))
    (is (< left 32))
    (is (> bottom 90))
    (is (< right 51))))

(deftest binary-captions-encode-chemical-scripts-as-formatting
  (let [text "−¹³C, H₂O, BF₄⁻, café · λ = 450 nm · 室温"
        caption {:kind :text :text text :pos [180 90] :text-anchor "middle"
                 :runs [{:text text :face 3 :color "#3b7e88" :size 12 :font "Arial"}]}
        document (assoc-in m/blank [:objects 1] caption)
        binary (-> document chemdraw/write-binary cdx/read chemdraw/read)
        reopened (get-in binary [:objects 1])]
    (is (= [["−" 3] ["13" 67] ["C, H" 3] ["2" 35] ["O, BF" 3] ["4" 35] ["−" 67]
            [", café · λ = 450 nm · 室温" 3]]
           (mapv (juxt :text :face) (:runs reopened))))
    (is (every? #(= ["Arial" 12 "#3b7e88"] ((juxt :font :size :color) %)) (:runs reopened)))
    (is (= ["middle" [180 90]] ((juxt :text-anchor :pos) reopened)))
    (is (= text (get-in (cdxml/read (cdxml/write document)) [:objects 1 :text])))
    (is (empty? (chemdraw/export-warnings document)))))

(deftest typed-subscript-matches-native-caption-metrics
  (let [document (native/read (fs/readFileSync "test/fixtures/transfer/click-linked-route.molsketch" "utf8"))
        id (-> document :schemes vals first first :above first :object)
        caption (get-in document [:objects id])
        native (xml/parse (fs/readFileSync "test/fixtures/native/click-linked-route.svg" "utf8"))
        children (:children (xml/element-tree (.-documentElement native)))
        [offset-x offset-y] (svg-path-translation children)
        reference (map native-svg-text (filter #(= "text" (:name %)) children))
        rendered (xml/parse (svg/write document))
        spans (array-seq (.getElementsByTagName rendered "tspan"))
        actual (map (fn [element]
                      (mapv #(js/parseFloat (.getAttribute element %)) ["x" "y" "font-size"])) spans)
        expected (map (fn [{:keys [x y size]}] [(- x offset-x) (- y offset-y) size]) (take 3 reference))]
    (is (= ["H" "2" ", 2 equiv"] (mapv #(.-textContent %) spans)))
    (is (every? #(< (abs %) 0.001) (map - (mapcat identity actual) (mapcat identity expected))))
    (is (= "H₂, 2 equiv" (:text caption) (get-in (svg/read (svg/write document)) [:objects id :text])))))

(deftest unmeasured-east-asian-glyphs-use-a-full-em-for-layout-and-picking
  (let [style {:font "Helvetica" :font-size 12}
        runs [{:text "室温"}]
        [first-glyph last-glyph] (typography/glyph-ink style {} runs [0 0])]
    (is (near? 24 (:width (typography/measure-run style (first runs)))))
    (is (= [0 0] (:pos first-glyph)))
    (is (= [12 0] (:pos last-glyph)))
    (is (near? 24 (typography/ink-support last-glyph 0)))
    (is (= 2 (typography/caret-offset style "start" runs [0 0] [22 0])))
    (is (= {:width 12 :box nil}
           (select-keys (typography/measure-run style {:text "　"}) [:width :box])))))

(deftest authored-caption-keeps-its-baselines-and-caret-through-editable-formats
  (let [caption {:kind :text :pos [100 90] :text "First\nH2O\nLast" :style {:font-size 12}
                 :runs [{:text "First\nH"} {:text "2" :face 32} {:text "O\nLast"}]}
        document (assoc-in m/blank [:objects 1] caption)
        baselines (fn [document]
                    (let [caption (get-in document [:objects 1])]
                      (mapv :y (:runs (typography/layout (drawing/style document caption) (:runs caption))))))]
    (doseq [reopened [(cdxml/read (cdxml/write-for-transfer document))
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)]]
      (let [caption (get-in reopened [:objects 1])
            style (drawing/style reopened caption)
            runs (captions/editing-runs caption)
            scaled (captions/scale-type caption (:font-size style) 0.5)]
        (is (near? 14.4 (typography/line-spacing style)))
        (is (every? true? (map near? (baselines document) (baselines reopened))))
        (is (= 10 (typography/caret-offset style "start" runs (:pos caption) [100 118.8])))
        (is (near? 7.2 (typography/line-spacing (drawing/style reopened scaled))))))))

(deftest native-caption-spacing-inherits-and-retains-local-overrides
  (let [source (str "<CDXML CaptionLineHeight=\"14.4\"><page id=\"1\">"
                    "<t id=\"2\" p=\"40 40\"><s>Inherit\nSpacing</s></t>"
                    "<t id=\"3\" p=\"70 40\" CaptionLineHeight=\"15.25\" LineHeight=\"13\"><s>Local\nSpacing</s></t>"
                    "<t id=\"4\" p=\"100 40\" LineHeight=\"10.5\"><s>Legacy\nSpacing</s></t>"
                    "<t id=\"5\" p=\"130 40\" CaptionLineHeight=\"variable\"><s>Variable\nSpacing</s></t>"
                    "<t id=\"6\" p=\"160 40\" CaptionLineHeight=\"auto\"><s>Auto\nSpacing</s></t>"
                    "</page></CDXML>")
        document (cdxml/read source)
        spacing #(mapv (fn [id] (get-in % [:objects id :style :line-spacing])) [2 3 4 5 6])]
    (is (= [14.4 15.25 10.5 :variable :auto] (spacing document)))
    (doseq [reopened [(cdxml/read (cdxml/write-for-transfer document))
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)]]
      (is (= (spacing document) (spacing reopened))))))

(deftest long-caption-spacing-matches-the-native-fixed-height-within-one-native-unit
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/long-caption.cdxml" "utf8"))
        caption (first (filter #(= :text (:kind %)) (vals (:objects document))))
        layout (typography/layout (drawing/style document caption) (:runs caption))
        svg (xml/parse (fs/readFileSync "test/fixtures/native/long-caption.svg" "utf8"))
        texts (filter #(= "text" (:name %)) (:children (xml/element-tree (.-documentElement svg))))
        native (keep #(when (= "Entry" (:text %)) (:y %)) (map native-svg-text texts))
        authored (keep (fn [{:keys [run y]}] (when (re-matches #"Entry \d+" (:text run)) y)) (:runs layout))
        spacings #(map (fn [[previous next]] (- next previous)) (partition 2 1 %))]
    (is (= 20 (count authored) (count native)))
    (is (every? #(near? 14.4 %) (spacings authored)))
    (is (every? #(< % 0.051) (map #(abs (- %1 %2)) (spacings authored) (spacings native))))))

(deftest native-caption-modes-follow-font-and-ink-metrics
  (doseq [[fixture count-tested] [["caption-leading" 34]
                                  ["caption-leading-scripts" 26]
                                  ["caption-leading-script-modes" 28]]]
    (let [path (str "test/fixtures/native/" fixture)
          document (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
          svg (xml/parse (fs/readFileSync (str path ".svg") "utf8"))
          texts (filter #(= "text" (:name %)) (:children (xml/element-tree (.-documentElement svg))))
          by-color (group-by #(get-in % [:attrs "fill"]) texts)
          captions (:objects document)]
      (is (= count-tested (count captions)) fixture)
      (doseq [[id caption] captions]
        (let [style (drawing/style document caption)
              runs (:runs (typography/layout style (:runs caption)))
              native (remove (comp str/blank? :text)
                             (map native-svg-text (get by-color (some :color (:runs caption)))))
              placed (remove #(str/blank? (get-in % [:run :text])) runs)
              relative (fn [ys] (map #(- % (first ys)) ys))]
          (is (= (map :text native) (map #(get-in % [:run :text]) placed)) (str fixture " " id))
          (is (every? #(< (abs %) 0.31)
                      (map - (relative (map :y native)) (relative (map :y placed))))
              (str fixture " " id)))))))

(deftest edited-caption-modes-survive-both-chemdraw-resaves
  (let [path "test/fixtures/native/authored-caption-spacing"
        svg (xml/parse (fs/readFileSync (str path ".svg") "utf8"))
        native (->> (:children (xml/element-tree (.-documentElement svg)))
                    (filter #(= "text" (:name %)))
                    (map (comp :y native-svg-text))
                    (partition-by #(js/Math.round (* 100 %)))
                    (map first)
                    (partition 4))
        relative (fn [baselines] (map #(- % (first baselines)) baselines))]
    (is (= 2 (count native)))
    (doseq [document [(cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
                      (-> (fs/readFileSync (str path ".cdx")) cdx/read chemdraw/read)]]
      (let [captions (sort-by (comp first :pos) (vals (:objects document)))]
        (is (= 6 (count (:bonds document))))
        (is (= ["Uniform\nWg\nyp\nAb" "Varied g\nWg\nyp\nAb"] (map :text captions)))
        (is (= [:auto :variable] (map #(get-in % [:style :line-spacing]) captions)))
        (is (= ["Helvetica" "Times New Roman"] (map #(get-in % [:runs 0 :font]) captions)))
        (doseq [[caption expected] (map vector captions native)]
          (let [layout (typography/layout (drawing/style document caption) (:runs caption))]
            (is (= 4 (count (:baselines layout))))
            (is (every? #(< (abs %) 0.31)
                        (map - (relative (:baselines layout)) (relative expected))))))))))

(deftest native-soft-wraps-keep-the-paragraph-and-the-painted-lines
  (let [path "test/fixtures/native/soft-wrapped-captions"
        source (fs/readFileSync (str path ".cdxml") "utf8")
        svg (xml/parse (fs/readFileSync (str path ".svg") "utf8"))
        native (->> (:children (xml/element-tree (.-documentElement svg)))
                    (filter #(= "text" (:name %)))
                    (map native-svg-text)
                    (partition-by :y)
                    (mapv first))
        xml (cdxml/read source)]
    (is (= source (cdxml/write xml)))
    (doseq [document [xml (-> (fs/readFileSync (str path ".cdx")) cdx/read chemdraw/read)]
            [id width starts native-lines] [[10 60 [0 13 25] (subvec native 0 3)]
                                           [12 90 [0 17] (subvec native 6 8)]]]
      (let [{:keys [pos text text-anchor] :as caption} (get-in document [:objects id])
            anchor (or text-anchor "start")
            style (drawing/style document caption)
            runs (captions/editing-runs caption)
            layout (typography/layout style runs caption)
            baselines (:baselines layout)
            native-y (:y (first native-lines))
            line (dec (count starts))
            margin (typography/anchor-offset layout anchor line)]
        (is (= width (:wrap-width caption)))
        (is (= starts (:line-starts layout)))
        (is (= text (apply str (map #(get-in % [:run :text]) (:runs layout)))))
        (is (every? #(< (abs %) 0.16) (map #(- %1 (- (:y %2) native-y)) baselines native-lines)))
        (is (every? true? (map-indexed #(near? (typography/anchor-offset layout anchor %1)
                                              (- (:x %2) 46))
                                       native-lines)))
        (is (= (peek starts)
               (typography/caret-offset style anchor runs pos (v/translate pos [margin (peek baselines)]) caption)))))))

(deftest native-resaves-keep-the-wrap-and-baselines-of-a-dragged-condition
  (let [path "test/fixtures/native/dragged-caption-wrap"
        svg (xml/parse (fs/readFileSync (str path ".svg") "utf8"))
        native (->> (:children (xml/element-tree (.-documentElement svg)))
                    (filter #(= "text" (:name %)))
                    (map native-svg-text)
                    (partition-by :y))
        rows (mapv #(str/join " " (map :text %)) native)
        ys (mapv (comp :y first) native)]
    (is (= ["Stir at room" "temperature" "overnight"] rows))
    (is (every? #(near? 10 (:size %)) (mapcat identity native)))
    (doseq [document [(cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
                      (-> (fs/readFileSync (str path ".cdx")) cdx/read chemdraw/read)]]
      (let [[first-step second-step & extra] (mapcat val (:schemes document))
            caption (get-in document [:objects 40])
            layout (typography/layout (drawing/style document caption) (captions/runs caption) caption)]
        (is (= 17 (count (:bonds document))))
        (is (and first-step second-step (empty? extra)))
        (is (= [{:object 40}] (:above first-step)))
        (is (empty? (:above second-step)))
        (is (= "Stir at room temperature overnight" (:text caption)))
        (is (= 60 (:wrap-width caption)))
        (is (= [0 13 25] (:line-starts layout)))
        (is (= [0 12 24] (:baselines layout)))
        (is (every? true? (map near? (:baselines layout) (map #(- % (first ys)) ys))))))))

(deftest native-binary-reaction-captions-keep-the-subscript-baselines
  (let [document (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/styled-reaction-captions.cdx")))
        svg (xml/parse (fs/readFileSync "test/fixtures/native/styled-reaction-captions.svg" "utf8"))
        texts (filter #(= "text" (:name %)) (:children (xml/element-tree (.-documentElement svg))))
        runs (drop-while #(not= "–H" (str/trim (cdxml/contents %))) texts)
        metrics (mapv (comp (juxt :x :y :size) native-svg-text) (take 3 runs))
        [x y] (first metrics)
        [first-step second-step] (first (vals (:schemes document)))
        source (get-in document [:objects 59])
        actual (:runs (typography/layout (drawing/style document source) (:runs source)))]
    (is (= ["–H" "2" "O"] (mapv (comp str/trim cdxml/contents) (take 3 runs))))
    (is (= ["–H2O" "H2 / Pd"] (mapv #(get-in document [:objects (get-in % [:above 0 :object]) :text])
                                      [first-step second-step])))
    (is (= [56] (:pluses first-step)))
    (doseq [[[native-x native-y size] run] (map vector metrics actual)]
      (is (every? true? (map near? [(- native-x x) (- native-y y) size] ((juxt :x :y :size) run)))))))

(deftest label-clearance-follows-the-ink-in-the-bond-direction
  (let [document (assoc (assoc-in m/blank [:style :margin] 2) :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [-30 0]}}
                        :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        left (drawing/clip-label document 1 [-30 0])
        diagonal (drawing/clip-label document 1 [-30 17.3205])
        nitrogen (assoc-in document [:nodes 1 :elem] :N)
        bottom (drawing/clip-label nitrogen 1 [0 30])]
    (is (< (abs (- (v/distance left [0 0]) 5.5)) 0.1))
    (is (< 5.5 (v/distance diagonal [0 0]) 6.1))
    ;; The subscript sits to the side; it must not extend a vertical bond gap.
    (is (< 5.4 (v/distance bottom [0 0]) 5.8))
    (is (= [-30 0] (drawing/clip-label document 2 [0 0])))))

(deftest bond-clearance-reflects-label-edits-and-stroke-margins
  (let [document (-> m/blank
                     (assoc :nodes {1 {:pos [0 0]} 2 {:pos [14 0] :elem :O}})
                     (m/connect 1 2))
        axis (fn [doc margin] (drawing/visible-bond-axis doc 1 2 0.9 margin))
        ordinary (axis document 1)
        wider (axis document 3)
        [bonded carbon] (m/add-atom document [25 7])
        ether (m/connect bonded 2 carbon)
        turned (assoc-in document [:nodes 2 :pos] [0 14])]
    (is (= ["O" "H"] (mapv :text (drawing/atom-runs document 2))))
    (is (= ["O"] (mapv :text (drawing/atom-runs ether 2))))
    (is (> (get-in ordinary [1 0]) (get-in wider [1 0])))
    (is (= 0 (get-in (axis turned 1) [1 0])))
    (is (= ordinary (axis document 1)))))

(deftest narrow-bond-margins-still-clear-the-painted-label
  (let [document (-> (assoc m/blank :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [-20 0]} 3 {:pos [20 0]}})
                     (m/connect 1 2) (m/connect 1 3))
        {:keys [box native-box]} (drawing/label-layout document 1)
        ink-right (get-in box [1 0])
        [endpoint _] (drawing/clip-label document 1 [20 0] 1 0)]
    (is (> (- ink-right (get-in native-box [1 0])) 0.39))
    (is (near? ink-right endpoint))))

(deftest parallel-strokes-clear-scripts-and-keep-the-chosen-gap
  (doseq [[angle spacing] [[150 6.2] [165 4.2] [165 6.2] [225 6.2] [255 6.2]]]
    (let [theta (* angle (/ js/Math.PI 180))
          direction [(js/Math.cos theta) (js/Math.sin theta)]
          normal [(- (second direction)) (first direction)]
          document (-> (assoc m/blank :nodes {1 {:pos [0 0] :elem :C :isotope 13 :hydrogen-count 2}
                                             2 {:pos (v/scale direction 25)}})
                       (m/connect 1 2 {:order 2 :style {:bond-spacing-abs spacing}}))
          strokes (mapv second (drawing/bond-primitives (drawing/bond document 3)))
          offsets (mapv #(v/inner-product [(:x1 %) (:y1 %)] normal) strokes)
          {:keys [style pos runs anchor]} (drawing/label-layout document 1)]
      (is (= 2 (count strokes)))
      (is (< (abs (- spacing (abs (apply - offsets)))) 1e-6))
      (doseq [[{:keys [x1 y1 x2 y2 stroke-width]} distance] (map vector strokes offsets)]
        (let [start (v/inner-product [x1 y1] direction)
              ink (typography/label-clearance style {:text-anchor anchor} runs pos
                                              (v/scale normal distance) theta 0 stroke-width)]
          (is (>= (+ start 1e-6) ink) (str "The stroke overlaps the isotope at " angle "° and " spacing " pt"))
          (is (> (v/inner-product [x2 y2] direction) start)))))))

(deftest axial-strokes-of-multiple-bonds-clear-visible-label-ink
  (doseq [[label order side angle width margin]
          [[{:elem :N :isotope 15} 3 0 175 0.91 0.3]
           [{:elem :N :isotope 15} 3 0 170 3.5 1.6]
           [{:elem :O :isotope 18} 1.5 0 230 0.91 0.3]
           [{:elem :C :label "N3SiMe" :label-runs [{:text "N"} {:text "3" :face 32} {:text "SiMe"}]}
            2 1 315 0.91 0.3]]]
    (let [theta (* angle (/ js/Math.PI 180))
          direction [(js/Math.cos theta) (js/Math.sin theta)]
          normal [(- (second direction)) (first direction)]
          document (-> (assoc m/blank :nodes {1 (assoc label :pos [0 0]) 2 {:pos (v/scale direction 30)}})
                       (m/connect 1 2 {:order order :double-side side
                                       :style {:bond-spacing-abs 3.6 :line-width width :margin margin}}))
          strokes (mapv second (drawing/bond-primitives (drawing/bond document 3)))
          {:keys [style pos runs anchor]} (drawing/label-layout document 1)
          offsets (sort (map #(v/inner-product [(:x1 %) (:y1 %)] normal) strokes))]
      (is (= (if (= order 3) 3 2) (count strokes)))
      (is (every? #(near? % 3.6) (map - (next offsets) offsets)))
      (when (= order 3)
        (is (every? #(near? % (v/inner-product [(:x1 (first strokes)) (:y1 (first strokes))] direction))
                    (map #(v/inner-product [(:x1 %) (:y1 %)] direction) strokes))))
      (doseq [{:keys [x1 y1 stroke-width]} strokes]
        (is (< (typography/stroke-label-clearance style {:text-anchor anchor} runs pos [x1 y1] theta 0 stroke-width) 1e-6)
            (str label " with order " order " at " angle " degrees"))))))

(defn- native-bond-polygons [svg]
  (for [{:keys [name attrs]} (:children (xml/element-tree (.-documentElement svg))) :when (= "path" name)]
    (mapv (fn [[x y]] [(* 0.05 (js/parseFloat x)) (* 0.05 (js/parseFloat y))])
          (partition 2 (re-seq #"-?[0-9]+(?:\.[0-9]+)?" (attrs "d"))))))

(deftest terminal-nitrile-strokes-match-the-shared-native-trim
  (let [name "tight-isotope-nitrile"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
        outline-length (fn [[a b c d]]
                         (v/distance (v/scale (v/translate a b) 0.5) (v/scale (v/translate c d) 0.5)))
        native-lengths (map outline-length (rest (native-bond-polygons native)))
        strokes (map second (drawing/bond-primitives (drawing/bond document 5)))
        lengths (map (fn [{:keys [x1 y1 x2 y2]}] (v/distance [x1 y1] [x2 y2])) strokes)]
    (is (= 3 (count native-lengths) (count lengths)))
    (is (every? #(near? (first lengths) %) lengths))
    (is (every? #(< (abs %) 0.4) (map - lengths native-lengths)))))

(deftest underlines-contribute-ink-to-single-and-parallel-bond-clearance
  (let [name "underlined-label-clearance"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
        native-ink (filter #(<= 4 (count %)) (native-bond-polygons native))
        min-y #(apply min (map second %))]
    (is (= 10 (count native-ink)))
    ;; ChemDraw places the underline without changing its incoming stroke.
    (doseq [[plain decorated] [[0 1] [2 5] [3 6] [8 9]]]
      (is (near? 61 (- (min-y (nth native-ink decorated)) (min-y (nth native-ink plain))))))
    (doseq [[plain decorated] [[13 21] [29 37] [45 53]]
            :let [atom (second (m/ends (get-in document [:bonds decorated])))
                  {:keys [pos runs style]} (drawing/label-layout document atom)
                  [[_ _] [_ ink-bottom]] (:underline-box (typography/measure-run style (first runs)))
                  minimum (+ (second pos) ink-bottom (:margin style))
                  ends (fn [id]
                         (mapv (fn [[_ {:keys [y1 y2]}]] (min y1 y2))
                               (filter #(= :line (first %)) (drawing/bond-primitives (drawing/bond document id)))))
                  strokes (ends decorated)]]
      (is (= (count strokes) (count (ends plain)) (if (= plain 29) 2 1)))
      (doseq [[actual control] (map vector strokes (ends plain))]
        (is (near? minimum actual))
        (is (< 0.4 (- actual control 61))))
      (is (= (count (:text (first runs))) (count (drawing/label-glyphs document atom (constantly true))))))))

(deftest label-clearance-responds-to-stroke-width-without-a-pixel-grid
  (let [name "label-width-and-position"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
        polygons (native-bond-polygons native)
        gap (fn [[[id bond] outline]]
              (let [[_ atom] (m/ends bond)
                    origin (get-in document [:nodes atom :pos])
                    end (peek (::drawing/axis (meta (drawing/bond document id))))
                    caps (for [[a b] (take 2 (partition 2 outline))] (v/scale (v/translate a b) 0.5))]
                [(v/distance origin end) (apply min (map #(v/distance origin %) caps))]))
        rows (partition 11 (map gap (map vector (sort-by key (:bonds document)) polygons)))
        spread (fn [values] (- (apply max values) (apply min values)))]
    (is (= 110 (count polygons) (count (:bonds document))))
    (doseq [row rows]
      (is (< (spread (map first (take 4 row))) 0.00003))
      (is (every? (fn [[actual expected]] (< (abs (- actual expected)) 0.11)) (take 7 row))))
    (let [chlorine (nth rows 7)
          phases (map second (take 4 chlorine))
          widths (map #(nth chlorine %) [4 0 5 6])]
      (is (< 0.06 (spread phases) 0.08))
      (is (apply < (map first widths)))
      (is (apply < (map second widths)))
      ;; Native label clearance still uses the document margin on these bonds.
      (is (< (spread (map second (cons (first chlorine) (drop 7 chlorine)))) 0.005)))))

(deftest a-ring-nitrogen-clears-three-bonds-like-the-native-render
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/ring-on-explicit-amine.cdxml" "utf8"))
        native (xml/parse (fs/readFileSync "test/fixtures/native/ring-on-explicit-amine.svg" "utf8"))
        polygons (native-bond-polygons native)
        bonds (sort-by key (:bonds document))
        nitrogen (first (keep (fn [[id node]] (when (= :N (:elem node)) id)) (:nodes document)))
        position (get-in document [:nodes nitrogen :pos])
        errors (for [[[id bond] polygon] (map vector bonds polygons)
                     :when (contains? (:nodes bond) nitrogen)
                     :let [distance #(v/distance position %)
                           corners (take 2 (sort-by distance (distinct polygon)))
                           expected (v/scale (apply v/translate corners) 0.5)
                           actual (first (sort-by distance (::drawing/axis (meta (drawing/bond document id)))))]]
                 (v/distance expected actual))]
    (is (= 12 (count bonds) (count polygons)))
    (is (= 3 (count errors)))
    (is (every? #(< % 0.06) errors) (str errors))))

(deftest native-label-clearance
  (let [path (or (.-MOLSKETCH_LABELS_CDXML js/process.env) "test/fixtures/native/label-directions.cdxml")]
    (let [document (cdxml/read (fs/readFileSync path "utf8"))
          native (xml/parse (fs/readFileSync (or (.-MOLSKETCH_LABELS_SVG js/process.env)
                                                "test/fixtures/native/label-directions.svg") "utf8"))
          polygons (native-bond-polygons native)
          errors (for [[[id b] polygon] (map vector (sort-by key (:bonds document)) polygons)
                       :let [[_ n] (m/ends b) p (get-in document [:nodes n :pos])
                             centers (map #(v/scale (reduce v/translate [0 0] %) 0.5) (take 2 (partition 2 polygon)))
                             expected (first (sort-by #(v/distance p %) centers))
                             actual (drawing/clip-label document n (get-in document [:nodes (first (m/ends b)) :pos]))]]
                   {:bond id :error (v/distance expected actual)})
          worst (take 5 (sort-by :error > errors))]
      (is (= 36 (count errors)))
      (println "Native label clearances:" (count errors) "bonds; largest endpoint difference" (:error (first worst)) "pt")
      (is (< (:error (first worst)) 0.12) (str worst))
      (when-not (.-MOLSKETCH_LABELS_CDXML js/process.env)
        (is (every? #(< (:error %) 0.025) (filter #(#{103 105} (:bond %)) errors))
            "The two shallow C–Cl strokes clear the narrow letter at their actual stroke width")
        (let [id 103
              origin (get-in document [:nodes (second (m/ends (get-in document [:bonds id]))) :pos])
              endpoint (fn [doc] (peek (::drawing/axis (meta (drawing/bond doc id)))))
              wide (assoc-in document [:bonds id :style :line-width] 2)]
          (is (> (v/distance origin (endpoint wide)) (+ 0.15 (v/distance origin (endpoint document)))))))
      (let [automatic (update document :nodes #(into {} (for [[id node] %]
                                                        [id (dissoc node :label-pos :label-box :label-anchor
                                                                    :label-alignment :label-reverse?)])))
            ids (sort (keep (fn [[id node]] (when (:label-pos node) id)) (:nodes document)))
            differences (for [id ids]
                          (v/distance (get-in document [:nodes id :label-pos])
                                      (:native-pos (drawing/label-layout automatic id))))]
        (is (< (apply max differences) 0.015) (str "Automatic label origin difference: " (apply max differences)))
        (when-not (.-MOLSKETCH_LABELS_CDXML js/process.env)
          (let [children (:children (xml/element-tree (.-documentElement native)))
                translation (svg-path-translation children)
                labels (map native-svg-text (filter #(= "text" (:name %)) children))]
            (is (= 36 (count ids)))
            (doseq [doc [document automatic]]
              (is (empty? (compare-label-positions doc ids labels translation [0.012 0.012]))))))))))
