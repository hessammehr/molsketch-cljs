(ns molsketch-cljs.visual-test
  (:require [clojure.string :as str]
            [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.visual-fixtures :as fixtures]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]
            [reagent.dom.server :as server]
            ["fs" :as fs]))

(defn comparable-artwork [svg]
  ;; Linux and macOS can differ in the last bits of a coordinate. Round only
  ;; geometry in the comparison, keeping the saved SVG and fixtures untouched.
  (str/replace svg
               #"( (?:viewBox|width|height|d|points|transform|[xy][12]?|c[xy]|r[xy]?)=\")([^\"]*)\"(?=[^<>]*>)"
               (fn [[_ prefix value]]
                 (str prefix
                      (str/replace value #"-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?"
                                   #(.toFixed (js/Number %) 10))
                      "\""))))

(deftest artwork-comparison-preserves-visible-changes
  (let [svg "<svg><path d=\"M 1 2 L 231.84159443459842 4\" stroke-width=\"1.1\"/><text>1.1</text></svg>"
        matches? #(= (comparable-artwork svg) (comparable-artwork %))]
    (is (matches? (str/replace svg "231.84159443459842" "231.84159443459845")))
    (is (not (matches? (str/replace svg "231.84159443459842" "231.84159444"))))
    (is (not (matches? (str/replace svg " L " " M "))))
    (is (not (matches? (str/replace svg ">1.1<" ">1.100000000001<"))))
    (is (not (matches? (str/replace svg "width=\"1.1\"" "width=\"1.100000000001\""))))))

(deftest native-atom-joins-retain-the-shared-element-and-separated-arms
  (let [relative (fn [document]
                   (let [[origin :as points] (sort (map :pos (vals (:nodes document))))]
                     (map #(v/displacement origin %) points)))]
    (doseq [[name element hydrogen] [["aligned-ether-join" :O 0] ["written-amine-join" :N 1]]
            :let [native (str "test/fixtures/native/" name)
                  authored (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                  binary (-> (fs/readFileSync (str native ".cdx")) cdx/read chemdraw/read)
                  xml (cdxml/read (fs/readFileSync (str native ".cdxml") "utf8"))]
            document [binary xml]]
      (let [atom (ffirst (filter #(= element (:elem (val %))) (:nodes document)))]
        (is (= 4 (count (:nodes document))))
        (is (= 3 (count (:bonds document))))
        (is (= 2 (count (m/neighbours document atom))))
        (is (= hydrogen (m/hydrogens document atom)))
        (when (= :N element)
          (is (= 1 (get-in document [:nodes atom :hydrogen-count])))
          (is (= "NH" (apply str (map :text (drawing/atom-runs document atom))))))
        (is (every? #(< % 0.008) (map v/distance (relative authored) (relative document))))))))

(deftest native-wedged-branch-join-retains-geometry-and-stereochemistry
  (async done
    (let [name "wedged-branch-join"
          native (str "test/fixtures/native/" name)
          authored (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
          binary (-> (fs/readFileSync (str native ".cdx")) cdx/read chemdraw/read)
          xml (cdxml/read (fs/readFileSync (str native ".cdxml") "utf8"))
          bonds (fn [document] (into {} (map (fn [[id bond]] [id [(m/ends bond) (:display bond :solid)]]))
                                     (:bonds document)))]
      (doseq [[document tolerance] [[binary 0.00002] [xml 0.005]]]
        (is (= (bonds authored) (bonds document)))
        (is (= (set (keys (:nodes authored))) (set (keys (:nodes document)))))
        (doseq [[id {:keys [pos]}] (:nodes authored)]
          (is (< (v/distance pos (get-in document [:nodes id :pos])) tolerance))))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [authored binary xml])))
          (.then (fn [smiles]
                   (is (= (repeat 3 "F[C@H](Cl)CC1CCCCC1") (array-seq smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest default-circled-charges-have-a-larger-diameter
  (let [oxygen (fn [x charge symbol]
                 {:elem :O :pos [x 72] :charge charge :chemical-symbols [{:symbol symbol}]})
        document (-> (assoc m/blank :nodes {1 {:pos [42 72]} 2 (oxygen 56.4 1 :circle-plus)
                                           3 {:pos [92 72]} 4 (oxygen 106.4 -1 :circle-minus)})
                     (m/connect 1 2) (m/connect 3 4))
        from-cdx (-> document chemdraw/write-binary cdx/read chemdraw/read)
        from-cdxml (-> document cdxml/write cdxml/read)
        prefix "test/fixtures/native/circled-charge-size"
        native-xml (cdxml/read (fs/readFileSync (str prefix ".cdxml") "utf8"))
        native-binary (-> (fs/readFileSync (str prefix ".cdx")) cdx/read chemdraw/read)
        diameter (* 0.46 10 1.35)
        near? (fn [actual expected] (< (abs (- actual expected)) 0.001))]
    (doseq [drawing [document from-cdx from-cdxml]
            [id symbol] [[2 :circle-plus] [4 :circle-minus]]
            :let [mark (first (drawing/atom-symbols drawing id))
                  [[mark-left _]] (symbols/bounds mark)
                  [[_ _] [label-right _]] (:box (drawing/label-layout drawing id))]]
      (is (= symbol (:symbol mark)))
      (is (every? #(near? % diameter) (:span mark)))
      (is (near? (- mark-left label-right) 2.3)))
    (doseq [native [native-xml native-binary]
            [id symbol charge [x y]] [[2 :circle-plus 1 [77.57492 65.76392]]
                                     [5 :circle-minus -1 [146.09787 65.76392]]]
            :let [mark (first (drawing/atom-symbols native id))]]
      (is (= charge (get-in native [:nodes id :charge])))
      (is (= symbol (:symbol mark)))
      (is (every? #(< (abs (- % diameter)) 0.015) (:span mark)))
      (is (< (v/distance [x y] (:pos mark)) 0.01)))
    (let [legacy (update-in document [:nodes 2 :chemical-symbols 0] assoc :span [4.6 4.6] :offset [8 -4])
          fixed (first (drawing/atom-symbols legacy 2))]
      (is (= [4.6 4.6] (:span fixed)))
      (is (= [64.4 68] (:pos fixed))))))

(deftest read-native-circled-charge-point-and-axis-handles
  (doseq [[handle diameter] [["70 62" 7.42566] ["76.17 62" 6.22566]]]
    (let [source (str "<CDXML><page id='3'><fragment id='4'><n id='1' Element='8' Charge='1' p='60 70'/>"
                      "<graphic id='2' GraphicType='Symbol' SymbolType='CirclePlus' BoundingBox='70 62 " handle
                      "'><represent object='1' attribute='Charge'/></graphic></fragment></page></CDXML>")
          mark (first (drawing/atom-symbols (cdxml/read source) 1))]
      (is (= [70 62] (:pos mark)))
      (is (every? #(< (abs (- diameter %)) 0.001) (:span mark))))))

(deftest native-saves-keep-chemical-symbols-and-plain-brackets-editable
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/chemical-toolbar.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/chemical-toolbar.cdx") cdx/read chemdraw/read)
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/chemical-toolbar.cdxml" "utf8"))]
    (doseq [document [input binary xml]
            :let [oxygen (ffirst (filter #(= :O (:elem (val %))) (:nodes document)))
                  radical (ffirst (filter #(= 2 (:radical (val %))) (:nodes document)))
                  brackets (into #{} (keep (fn [[id object]]
                                             (when (= :square (:bracket-type object)) [:objects id])))
                                 (:objects document))]]
      (is (= 1 (get-in document [:nodes oxygen :charge])))
      (is (= #{:circle-plus :lone-pair} (set (map :symbol (drawing/atom-symbols document oxygen)))))
      (is (every? #(< (abs (- 4.6 %)) 0.011)
                  (:span (some #(when (= :circle-plus (:symbol %)) %) (drawing/atom-symbols document oxygen)))))
      (is (= [:electron] (mapv :symbol (drawing/atom-symbols document radical))))
      (is (= 1 (count (filter :overall-charge? (vals (:objects document))))))
      (is (= 2 (count brackets)))
      (is (= brackets (m/expand-selection document #{(first brackets)})))
      (is (not-any? #(= :bracketed-group (:feature %)) (:warnings document))))))

(deftest native-re-saves-keep-both-authored-lone-pair-offsets
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/lone-pair-co-drawing.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/lone-pair-co-drawing.cdx") cdx/read chemdraw/read)
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/lone-pair-co-drawing.cdxml" "utf8"))
        offsets (fn [document]
                  (let [oxygen (first (filter #(= :O (:elem %)) (vals (:nodes document))))]
                    (sort-by second (map :offset (filter #(= :lone-pair (:symbol %)) (:chemical-symbols oxygen))))))]
    (is (= 2 (count (offsets input))))
    (is (< (second (first (offsets input))) 0 (second (last (offsets input)))))
    (doseq [document [binary xml]]
      (is (= 2 (count (offsets document))))
      (is (every? #(< % 0.015) (map v/distance (offsets input) (offsets document))))
      (is (= 2 (count (filter #(= :round (:bracket-type %)) (vals (:objects document))))))
      (is (= 1 (count (filter #(= 2 (:radical %)) (vals (:nodes document)))))))))

(defn fixture-lone-pairs [document]
  (for [id (sort (keys (:nodes document)))
        mark (drawing/atom-symbols document id)
        :when (= :lone-pair (:symbol mark))]
    mark))

(deftest chem-draw-saves-keep-the-lone-pair-arrow-attachment
  (let [edited (cdxml/read (fs/readFileSync "test/fixtures/transfer/lone-pair-arrow.cdxml" "utf8"))
        name "test/fixtures/native/lone-pair-arrow"
        binary (-> (fs/readFileSync (str name ".cdx")) cdx/read chemdraw/read)
        xml-source (fs/readFileSync (str name ".cdxml") "utf8")
        xml (cdxml/read xml-source)
        arrow (fn [document] (first (filter #(= :arrow (:kind (val %))) (:objects document))))
        original (second (arrow edited))]
    (doseq [document [edited binary xml]
            :let [[id {:keys [from to anchors]}] (arrow document)
                  {source :item pair-id :pair-id} (:from anchors)
                  target (get-in anchors [:to :item])
                  target-node (get-in document target)
                  pair (symbols/pair-by-id (get-in document source) pair-id)
                  copy (m/copy-document document #{[:objects id]})]]
      (is (= :O (:elem (get-in document source))))
      (is (= :lone-pair (:symbol pair)))
      (is (and (= :nodes (first target)) (:pos target-node) (= :C (:elem target-node :C))))
      (is (empty? (:schemes document)))
      (is (< (v/distance from (:from original)) 0.005))
      (is (< (v/distance to (:to original)) 0.005))
      (is (nil? (get-in copy [:objects id :anchors]))))
    (let [mapped (cdxml/read (str/replace xml-source "ReactionStepArrows=\"7\""
                                              "ReactionStepArrows=\"7\" ReactionStepAtomMap=\"1 4\""))]
      (is (= [[1 4]] (get-in mapped [:schemes 15 0 :atom-map]))))))

(defn native-svg-circles [source]
  (for [path (array-seq (js/Array.from (.getElementsByTagName (xml/parse source) "path")))
        :let [arc (re-find #"^M ([-.0-9]+),([-.0-9]+) A ([.0-9]+),[.0-9]+ 0 1 0" (.getAttribute path "d"))]
        :when arc
        :let [[x y radius] (map js/Number (rest arc))
              [scale _ _ _ tx ty] (map js/Number (re-seq #"[-.0-9]+" (.getAttribute path "transform")))]]
    {:pos [(+ tx (* scale (+ x radius))) (+ ty (* scale y))]
     :source-pos [(* scale (+ x radius)) (* scale y)]
     :radius (* scale radius)}))

(deftest editable-circled-charges-match-chemdraw-centres-and-diameters
  (let [actual (native-svg-circles (fs/readFileSync "test/fixtures/native/circled-charge-size.svg" "utf8"))
        centres [[77.57492 65.76392] [146.09787 65.76392]]]
    (is (= 2 (count actual)))
    (doseq [[centre circle] (map vector centres actual)]
      (is (< (v/distance centre (:source-pos circle)) 0.02))
      (is (< (abs (- 6.21 (* 2 (:radius circle)))) 0.02)))))

(deftest native-lone-pair-artwork-matches-both-formats
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/lone-pair-directions.cdxml" "utf8"))
        native "test/fixtures/native/lone-pair-directions"
        binary (-> (fs/readFileSync (str native ".cdx")) cdx/read chemdraw/read)
        cdxml (cdxml/read (fs/readFileSync (str native ".cdxml") "utf8"))
        pairs (fixture-lone-pairs input)
        dots (mapcat symbols/dot-centres pairs)
        actual (native-svg-circles (fs/readFileSync (str native ".svg") "utf8"))
        shift (v/displacement (first dots) (:pos (first actual)))]
    (is (= 3 (count pairs)))
    (is (= 6 (count dots) (count actual)))
    (doseq [document [binary cdxml]
            :let [imported (fixture-lone-pairs document)]]
      (is (= 3 (count imported)))
      (doseq [[authored saved] (map vector pairs imported)]
        (is (< (v/distance (:offset authored) (:offset saved)) 0.015))
        (is (< (v/distance (:separation authored) (:separation saved)) 0.015))))
    (doseq [[point native-dot] (map vector dots actual)]
      (is (< (v/distance (v/translate point shift) (:pos native-dot)) 0.002))
      (is (< (abs (- (/ 3 4.5) (:radius native-dot))) 0.0001)))))

(deftest edited-crossing-keeps-its-independent-items-in-native-saves
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/edited-crossing.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/edited-crossing-resaved.cdx") cdx/read chemdraw/read)
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/edited-crossing-resaved.cdxml" "utf8"))
        pos #(get-in %1 [:nodes %2 :pos])
        graph (fn [document] [(update-vals (:nodes document) :elem)
                              (into #{} (map (juxt :nodes :order)) (vals (:bonds document)))])
        [caption] (vals (:objects input))]
    (is (= "Edited" (:text caption)))
    (doseq [native [binary xml]
            :let [[native-caption] (vals (:objects native))
                  delta (v/displacement (pos input 1) (pos native 1))]]
      (is (= 2 (count (m/components native))))
      (is (= (graph input) (graph native)))
      (is (= [:text "Edited"] ((juxt :kind :text) native-caption)))
      (is (< (v/distance (v/translate (:pos caption) delta) (:pos native-caption)) 0.01))
      (is (every? (fn [[id node]] (< (v/distance (v/translate (:pos node) delta) (pos native id)) 0.015))
                  (:nodes input))))))

(deftest corpus-integrity
  (let [ids (map :id (fixtures/cases))
        expected (map #(subs % 0 (- (count %) 4))
                      (filter #(.endsWith % ".svg") (fs/readdirSync (str fixtures/fixture-root "expected"))))]
    (is (= (count ids) (count (distinct ids))) "Each case needs its own baseline")
    (is (= (set ids) (set expected)) "Case and expected-render inventories must agree")))

(defn verify-case! [{:keys [id smiles identity cdxml]} document]
  (let [actual (fixtures/artwork document)]
    (fixtures/output! id actual)
    (let [expected (fs/readFileSync (str fixtures/fixture-root "expected/" id ".svg") "utf8")
          matches? (or (= expected actual) (= (comparable-artwork expected) (comparable-artwork actual)))
          restored (svg/read (svg/write document))
          binary (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
      (is matches? (str id ": render changed; inspect " fixtures/actual-root "index.html"))
      (is (not (re-find #"NaN|Infinity" actual)) (str id ": invalid geometry"))
      (is (str/starts-with? (server/render-to-static-markup [:svg (drawing/structure document)]) "<svg")
          (str id ": canvas markup"))
      (is (= (chemdraw/compact-source document) restored) (str id ": editable SVG round trip"))
      (is (= (count (:nodes document)) (count (:nodes binary))) (str id ": CDX atom count"))
      (is (= (count (:bonds document)) (count (:bonds binary))) (str id ": CDX bond count"))
      (cond
        (or smiles identity) (-> (chemistry/canonical-smiles (or smiles identity))
                   (.then (fn [expected]
                            (-> (chemistry/write-smiles document)
                                (.then #(is (= expected %) (str id ": molecular identity")))))))
        cdxml (is (= (fs/readFileSync (str fixtures/fixture-root cdxml) "utf8") (cdxml/write document))
                  (str id ": untouched CDXML source"))))))

(deftest drawing-corpus
  (async done
    (let [cases (fixtures/cases)]
      (-> (reduce (fn [promise fixture]
                    (.then promise (fn [_] (-> (fixtures/load-document fixture)
                                              (.then #(verify-case! fixture %))))))
                  (js/Promise.resolve nil) cases)
          (.then (fn [_] (fixtures/gallery! cases) (done)))
          (.catch (fn [error] (fixtures/gallery! cases) (is false (str error)) (done)))))))

(deftest copied-branches-match-chemdraw-geometry-and-bond-orders
  (letfn [(xml [filename]
            (cdxml/read (fs/readFileSync (str "test/fixtures/" filename ".cdxml") "utf8")))
          (centred [document]
            (let [nodes (:nodes document)
                  origin (v/scale (reduce v/translate [0 0] (map :pos (vals nodes))) (/ 1 (count nodes)))]
              (update-vals nodes #(update % :pos (partial v/displacement origin)))))
          (edges [document atom-id]
            (set (for [bond (vals (:bonds document))]
                   [(into #{} (map atom-id) (:nodes bond)) (:order bond 1)])))]
    (let [formyl (xml "transfer/copied-triformyl-reference")
          hydrazide (xml "transfer/copied-tricarbohydrazide-reference")
          binary (-> (fs/readFileSync "test/fixtures/native/copied-tricarbohydrazide-resaved.cdx") cdx/read chemdraw/read)]
      (doseq [[browser native] [[formyl (xml "native/hand-triformyl")]
                                [hydrazide (xml "native/hand-tricarbohydrazide")]
                                [hydrazide (xml "native/copied-tricarbohydrazide-resaved")]
                                [hydrazide binary]]]
        (let [source (centred browser) target (centred native)
              kind (juxt :elem (comp boolean :abbreviation))
              pairs (for [[id node] source
                          :let [distance #(v/distance (:pos node) (:pos (val %)))
                                choices (filter #(= (kind node) (kind (val %))) target)
                                [closest :as nearest] (apply min-key distance choices)]]
                      [id closest (distance nearest)])
              matches (into {} (map (fn [[id other]] [id other])) pairs)]
          (is (= (count source) (count target) (count (set (vals matches)))))
          (is (every? #(< (nth % 2) 0.005) pairs))
          (is (= (edges browser matches) (edges native identity))))))))

(deftest ecdysteroid-matches-reference-coordinates-and-wedge-ends
  (when-let [filename (aget js/process.env "MOLSKETCH_REFERENCE_CDXML")]
    (let [reference (cdxml/read (fs/readFileSync filename "utf8"))
          drawn (cdxml/read (fs/readFileSync "test/fixtures/transfer/standalone-ecdysteroid.cdxml" "utf8"))
          atoms (m/component reference 901)
          carbonyl-oxygen (first (for [[id atom] (:nodes drawn)
                                       :when (and (= :O (:elem atom)) (= 2 (m/bond-order drawn id)))]
                                   id))
          shift (v/displacement (get-in reference [:nodes 901 :pos]) (get-in drawn [:nodes carbonyl-oxygen :pos]))
          matches (into {}
                        (for [id atoms
                              :let [target (v/translate (get-in reference [:nodes id :pos]) shift)
                                    distance #(v/distance target (get-in drawn [:nodes % :pos]))
                                    nearest (apply min-key distance (keys (:nodes drawn)))]]
                          [id [nearest (distance nearest)]]))
          mapping (update-vals matches first)
          edges (into {} (map (juxt :nodes identity)) (vals (:bonds drawn)))]
      (is (= 34 (count atoms) (count (:nodes drawn)) (count (set (vals mapping)))))
      (is (every? #(< % 0.015) (map second (vals matches))))
      (let [bonds (filter #(every? atoms (:nodes %)) (vals (:bonds reference)))
            shape (fn [bond] (let [display (:display bond :solid)]
                               (if (m/reversed-wedge? bond) (m/opposite-wedge-end display) display)))]
        (is (= 37 (count bonds) (count edges)))
        (doseq [before bonds :let [after (edges (into #{} (map mapping) (:nodes before)))]]
          (is (= [(:order before 1) (shape before) (mapping (m/wedged-atom before))]
                 [(:order after 1) (shape after) (m/wedged-atom after)])))))))

(deftest chemdraw-resave-preserves-the-pointer-drawn-ecdysteroid
  (async done
    (let [original (cdxml/read (fs/readFileSync "test/fixtures/transfer/standalone-ecdysteroid.cdxml" "utf8"))
          resaved (-> (fs/readFileSync "test/fixtures/native/standalone-ecdysteroid-resaved.cdx") cdx/read chemdraw/read)
          atoms #(update-vals (:nodes %) (juxt :elem :pos))
          bonds (fn [document]
                  (update-vals (:bonds document)
                    (fn [{:keys [order display] :as bond}]
                      [(m/ends bond) order display (m/wedged-atom bond)
                       (when (= 2 order) (drawing/double-side document bond))])))]
      (is (= 34 (count (:nodes resaved))))
      (is (= 37 (count (:bonds resaved))))
      (is (= (atoms original) (atoms resaved)))
      (is (= (bonds original) (bonds resaved)))
      (is (= (fixtures/artwork original) (fixtures/artwork resaved)) "Reopen with the same vector artwork")
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [original resaved])))
          (.then (fn [smiles]
                   (is (= (aget smiles 0) (aget smiles 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest ouabain-template-assembly-matches-the-reference-pose
  (when-let [filename (aget js/process.env "MOLSKETCH_REFERENCE_CDX")]
    (let [reference (-> (fs/readFileSync filename) cdx/read chemdraw/read)
          authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/ouabain-assembly.cdxml" "utf8"))
          atoms (m/component reference 799)
          pos #(get-in %1 [:nodes %2 :pos])
          delta (v/displacement (pos reference 837) (pos authored 10))
          nearest (fn [id]
                    (let [target (v/translate (pos reference id) delta)
                          element (get-in reference [:nodes id :elem])
                          choices (filter (fn [[_ node]] (= element (:elem node))) (:nodes authored))]
                      (first (apply min-key #(v/distance target (:pos (val %))) choices))))
          mapping (into {} (map (juxt identity nearest)) atoms)
          edges (fn [document ids]
                  (into #{} (keep (fn [bond]
                                   (when (every? ids (:nodes bond))
                                     [(into #{} (map ids) (:nodes bond)) (:order bond 1)
                                      (some->> (m/wedged-atom bond) ids)])))
                        (vals (:bonds document))))
          drawn (zipmap (keys (:nodes authored)) (keys (:nodes authored)))]
      (is (= 43 (count atoms) (count (:nodes authored)) (count (set (vals mapping)))))
      (is (every? (fn [[id matched]] (< (v/distance (v/translate (pos reference id) delta)
                                                    (pos authored matched)) 0.12))
                  mapping))
      (is (= (edges reference mapping) (edges authored drawn))))))

(deftest specimen-re-saved-in-chemdraw
  (async done
    (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/specimen-resaved.cdxml" "utf8"))
          expected (str/trim (fs/readFileSync "test/fixtures/native/specimen-identity.smi" "utf8"))
          objects (vals (:objects document))]
      (is (= [121 121 8 22] (mapv #(count (get document %)) [:nodes :bonds :groups :objects])))
      (is (= 4 (count (filter #(= :arrow (:kind %)) objects))))
      (is (some #(= "Kanamycin A" (:text %)) objects))
      (is (some #(= "MeOH, H⁺" (:text %)) objects))
      (-> (chemistry/write-smiles document)
          (.then (fn [smiles] (is (= expected smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
