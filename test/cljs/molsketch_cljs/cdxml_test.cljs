(ns molsketch-cljs.cdxml-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [cljs.reader :as reader]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.cdxml-schema :as schema]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-mol-data :as mol-data]
            [molsketch-cljs.formats.cdx-source :as source-tree]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.model-test :refer [ethanol]]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.symbols :as symbols]
            ["fs" :as fs]))

(def source
  (str "<?xml version='1.0' encoding='UTF-8'?>\n<!-- before --><?review keep?>"
       "<CDXML LabelFont='3' LabelSize='10' BondLength='30' MarginWidth='2' Extra='root'>"
       "<fonttable Note='keep'><font id='3' name='Helvetica' charset='x-mac-roman' Note='font'/></fonttable>"
       "<colortable Note='palette'><color r='1' g='1' b='1' Note='white'/><color r='0' g='0' b='0'/></colortable>"
       "<page id='1'><fragment id='2' Extra='fragment'>"
       "<n id='3' p='0.0 0.00' Z='-1'/><n id='4' p='30 0' Element='8' NumHydrogens='1' Extra='node'>"
       "<t id='5' p='26.11084 3.68408' LabelAlignment='Left' Extra='label'>"
       "<s font='3' size='10' face='96' Extra='run'>OH</s></t></n><b id='6' B='3.0' E='4' Extra='bond'/></fragment>"
       "<t id='7' p='0 40'><s font='3' size='12'>αβ…</s></t>"
       "<mystery key='value'><![CDATA[preserve <this>]]></mystery><!-- inside -->"
       "</page></CDXML><!-- after -->\n"))

(defn parsed [source] (xml/element-tree (.-documentElement (xml/parse source))))

(deftest tagged-data-captions-use-the-current-native-member-ids
  (let [id (m/next-id ethanol)
        data {:field "C=O / état" :atoms #{3} :bonds #{5} :anchor 3}
        document (assoc-in ethanol [:objects id] {:kind :text :pos [18 34] :text "Assignment" :mol-data data})
        tree (chemdraw/write document)
        remap (into {} (keep (fn [{:keys [id]}] (when (pos? id) [id (+ 200 id)]))) (source-tree/objects tree))
        moved (source-tree/remap-tree tree remap {} {} [0 0] {} {})
        restored (chemdraw/read moved)
        xml (cdxml/write document)
        modelled (cdxml/read xml)
        without-tag (fn strip [object]
                      (update object :children #(if (= 5 (:id object))
                                                  (filterv (fn [child] (not (mol-data/tag-bytes? (get-in child [:properties 0x8])))) %)
                                                  (mapv strip %))))
        partial (chemdraw/read (without-tag tree))
        selection (m/selected-document modelled #{[:objects id]})]
    (is (= data (get-in modelled [:objects id :mol-data])))
    (is (= xml (cdxml/write modelled)))
    (is (= (assoc data :atoms #{203} :bonds #{205} :anchor 203)
           (get-in restored [:objects (+ id 200) :mol-data])))
    (is (= "Assignment" (get-in partial [:objects id :text])))
    (is (nil? (get-in partial [:objects id :mol-data])))
    (is (some #(= :incomplete-mol-data (:kind %)) (:warnings partial)))
    (is (not (str/includes? (cdxml/write selection) "/molsketch/mol-data/")))))

(deftest copied-data-captions-need-complete-distinct-translations
  (let [id (m/next-id ethanol)
        basis {:field "Assignment" :atoms #{3} :bonds #{5} :anchor 3}
        document (assoc-in ethanol [:objects id] {:kind :text :pos [18 34] :text "Ethanol" :mol-data basis})
        tree (chemdraw/write document)
        page (first (keep-indexed #(when (= 0x8001 (:tag %2)) %1) (:children tree)))
        members [:children page :children]
        duplicate (fn [offset shift]
                    (let [ids (into {} (keep (fn [{:keys [id]}] (when (pos? id) [id (+ offset id)])))
                                    (source-tree/objects tree))]
                      (get-in (source-tree/remap-tree tree ids {} {} shift {} {}) members)))
        copy (duplicate 200 [70 20])
        copies (chemdraw/read (update-in tree members into (into copy (duplicate 400 [-40 53]))))
        overlap (chemdraw/read (update-in tree members into (duplicate 200 [0 0])))
        shift-caption (fn [objects delta]
                        (mapv #(if (= (+ id 200) (:id %)) (source-tree/translate-tree % delta) %) objects))
        rounded (chemdraw/read (update-in tree members into (shift-caption copy [0.01 -0.01])))
        displaced (chemdraw/read (update-in tree members into (shift-caption copy [1 0])))
        data (fn [doc offset] (get-in doc [:objects (+ id offset) :mol-data]))
        expected (fn [offset] (assoc basis :atoms #{(+ offset 3)} :bonds #{(+ offset 5)} :anchor (+ offset 3)))]
    (doseq [offset [0 200 400]]
      (is (= (expected offset) (data copies offset))))
    (is (= (expected 200) (data rounded 200)))
    (doseq [doc [overlap displaced]]
      (is (= ["Ethanol" "Ethanol"] (mapv :text (vals (:objects doc)))))
      (is (nil? (data doc 0)))
      (is (nil? (data doc 200)))
      (is (some #(= :incomplete-mol-data (:kind %)) (:warnings doc))))))

(deftest scope-native-geometry-and-property-definitions
  (let [input (fs/readFileSync "test/fixtures/transfer/native-geometry-and-name.cdxml" "utf8")
        document (cdxml/read input)
        partial (m/copy-document document #{[:bonds 21] [:objects 30]})
        erased (m/delete-selection document #{[:nodes 12]})
        definitions (fn [tree] (into (sorted-map)
                                     (keep #(when (or (#{0x8021 0x8022} (:tag %)) (source-tree/chemical-property? %))
                                              [(:id %) %])) (source-tree/objects tree)))
        original (definitions (get-in document [:cdx-source :tree]))
        binary #(cdx/read (chemdraw/write-binary %))
        text #(get-in (cdxml/read (cdxml/write-for-transfer %)) [:cdx-source :tree])
        payloads #(update-vals (definitions %) :properties)]
    (is (= input (cdxml/write document)))
    (is (empty? (:warnings document)))
    (is (= [40 41 42 43 44] (vec (keys original))))
    (is (= 37.5 (cdx/read-double (get-in original [40 :properties 0xb81]))))
    (is (= [1 0 0 0] (get-in original [44 :properties 0xbb0])))
    (doseq [export [binary text]]
      (is (= (update-vals original :properties) (payloads (export document))))
      (is (= (select-keys (update-vals original :properties) [41]) (payloads (export partial))))
      (is (= (select-keys (update-vals original :properties) [41 44]) (payloads (export erased)))))
    (doseq [warnings [cdxml/export-warnings chemdraw/export-warnings]]
      (is (not-any? #(str/includes? % "basis objects") (warnings document)))
      (doseq [cut [partial erased]]
        (is (some #(str/includes? % "basis objects") (warnings cut)))))))

(deftest native-analysis-retains-its-types-display-and-basis-across-formats
  (let [cdx-source (fs/readFileSync "test/fixtures/native/ethanol-live-analysis.cdx")
        cdxml-source (fs/readFileSync "test/fixtures/native/ethanol-live-analysis.cdxml" "utf8")
        binary #(cdx/read (chemdraw/write-binary %))
        xml-tree #(get-in (cdxml/read (cdxml/write-for-transfer %)) [:cdx-source :tree])
        definitions (fn [tree] (filter source-tree/chemical-property? (source-tree/objects tree)))
        wire-numbers #(schema/integers % 4)
        props (fn [tree] (mapv :properties (definitions tree)))
        cdxml-root #(get-in % [:cdx-source :tree :properties])
        native (cdx/read cdx-source)
        binary-drawing (chemdraw/read native)
        xml-drawing (cdxml/read cdxml-source)]
    (is (= [2 3 4] (wire-numbers (get-in (first (definitions native)) [:properties 0xbb0]))))
    (is (= (props native) (props (xml-tree binary-drawing)) (props (binary xml-drawing))))
    (doseq [property (concat (range 0xbb4 0xbc5) [0xbc9 0xbca])]
      (is (= (get-in native [:properties property]) (get (cdxml-root xml-drawing) property)
             (get-in (xml-tree binary-drawing) [:properties property]))))
    (let [[combined] (m/append-document binary-drawing xml-drawing [100 40])
          combined (-> combined svg/write svg/read)]
      (doseq [tree [(binary combined) (xml-tree combined)]]
        (let [entries (definitions tree)
              by-id (into {} (map (juxt :id identity)) (source-tree/objects tree))]
          (is (= 2 (count entries)))
          (is (= 2 (count (into #{} (map #(get-in % [:properties 0xbb1])) entries))))
          (is (= 2 (count (into #{} (map #(get-in % [:properties 0xb82])) entries))))
          (doseq [{:keys [properties]} entries]
            (let [display (by-id (cdx/integer (properties 0xbb1) false))
                  tags (sort (map (comp :tag by-id) (wire-numbers (properties 0xb82))))]
              (is (= [2 3 4] (wire-numbers (properties 0xbb0))))
              (is (= 0x8006 (:tag display)))
              (is (= [0x8003 0x8004 0x8004 0x8004 0x8005 0x8005] tags)))))))
    (let [partial (m/copy-document binary-drawing #{[:bonds 7] [:objects 8]})]
      (is (empty? (definitions (binary partial))))
      (is (empty? (definitions (xml-tree partial))))
      (is (some #(str/includes? % "basis objects") (cdxml/export-warnings partial))))
    (is (= "border" (cdxml/tag-name {:tag 0x8020 :properties {}})))
    (is (= "chemicalproperty" (cdxml/tag-name {:tag 0x8026 :properties {}})))))

(deftest chemdraw-recalculates-only-the-edited-analysis-record
  (let [document (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/independent-live-analysis-resaved.cdx")))
        output (cdxml/write-for-transfer document)
        reloaded (cdxml/read output)
        tree (get-in reloaded [:cdx-source :tree])
        records (filter source-tree/chemical-property? (source-tree/objects tree))
        display (fn [{:keys [properties]}]
                  (get-in reloaded [:objects (cdx/integer (properties 0xbb1) false) :text]))]
    (is (= 21 (count (:bonds document)) (count (:bonds reloaded))))
    (is (= 2 (count (mapcat val (:schemes reloaded)))))
    (is (= [[2 3 4] [2 3 4]] (mapv #(schema/integers (get-in % [:properties 0xbb0]) 4) records)))
    (is (= #{"Chemical Formula: C2H7N\nExact Mass: 45.06\nMolecular Weight: 45.09"
             "Chemical Formula: C2H6O\nExact Mass: 46.04\nMolecular Weight: 46.07"}
           (set (map display records))))))

(deftest carry-a-native-analysis-caption-only-with-its-complete-basis
  (let [input (fs/readFileSync "test/fixtures/native/ethanol-live-analysis.cdxml" "utf8")
        document (cdxml/read input)
        basis {:atoms #{3 4 5} :bonds #{6 7} :whole? true :rows [[:formula "Chemical Formula: "]
                                                   [:exact-mass "Exact Mass: "]
                                                   [:average-mass "Molecular Weight: "]]}
        whole (m/molecular-items document (:atoms basis))
        move #(v/translate % [23 67])
        moved (m/transform-selection document whole move)
        lone (m/transform-selection document #{[:nodes 3]} move)
        caption [:objects 8]
        position (conj caption :pos)
        metadata (conj caption :analysis-basis)
        legacy (-> document (update-in caption dissoc :analysis-basis)
                   (update-in (into [:cdx-source :baseline] caption) dissoc :analysis-basis))
        page-fixed (cdxml/read (str/replace input "ChemicalPropertyIsActive=\"yes\""
                                          "ChemicalPropertyIsActive=\"yes\" PositioningType=\"absolute\""))]
    (is (= basis (get-in document metadata) (get-in (-> legacy native/write native/read) metadata)))
    (is (= (move (get-in document position)) (get-in moved position)))
    (is (= (get-in document position) (get-in lone position)))
    (is (= #{8} (set (keys (:objects (m/copy-document document whole))))))
    (is (nil? (get-in (m/copy-document document #{caption}) metadata)))
    (is (nil? (get-in (m/delete-selection document #{[:bonds 7]}) metadata)))
    (is (= basis (get-in (-> moved svg/write svg/read) metadata)))
    (is (= (get-in page-fixed position) (get-in (m/transform-selection page-fixed whole move) position)))
    (is (true? (get-in page-fixed (conj metadata :page-fixed?))))))

(deftest analysis-refresh-does-not-guess-the-composition-of-a-partial-basis
  (let [input (fs/readFileSync "test/fixtures/native/ethanol-live-analysis.cdxml" "utf8")
        partial (cdxml/read (str/replace input "BasisObjects=\"2 3 4 5 6 7\"" "BasisObjects=\"3 4 6\""))
        caption [:objects 8]
        before (get-in partial caption)
        edited (analysis/reconcile partial (assoc-in partial [:nodes 3 :elem] :N))
        manual (assoc-in partial caption (captions/with-runs before [{:text "Saved sample"}]))
        disconnected (analysis/reconcile partial (m/delete-selection partial #{[:bonds 6]}))]
    (is (= #{3 4} (get-in before [:analysis-basis :atoms])))
    (is (= :stale (get-in edited (conj caption :analysis-refresh))))
    (is (= (:text before) (get-in edited (conj caption :text))))
    (is (= :stale (get-in disconnected (conj caption :analysis-refresh))))
    (is (nil? (:analysis-refresh (captions/with-runs (get-in disconnected caption) [{:text "Saved sample"}]))))
    (is (true? (get-in manual (into caption [:analysis-basis :manual?]))))
    (is (= "Saved sample" (get-in (analysis/reconcile manual (assoc-in manual [:nodes 3 :elem] :N))
                                 (conj caption :text))))))

(deftest pruning-a-whole-analysis-retains-the-native-record-and-placement
  (async done
    (let [input (fs/readFileSync "test/fixtures/native/ethanol-live-analysis.cdxml" "utf8")
          document (cdxml/read (str/replace input "ChemicalPropertyIsActive=\"yes\""
                                      "ChemicalPropertyIsActive=\"yes\" PositioningType=\"absolute\" PositioningOffset=\"157.32 182.59\""))
          caption [:objects 8]
          before (get-in document caption)]
      (-> (chemistry/ready!)
          (.then (fn [_]
                   (let [[with-neighbour _] (m/add-atom document [40 40] {:elem :F})
                         edited (analysis/reconcile document (m/delete-selection with-neighbour #{[:nodes 5]}))
                         analysis (get-in edited caption)
                         tree (cdx/read (chemdraw/write-binary edited))
                         records (filterv source-tree/chemical-property? (source-tree/objects tree))
                         [record] records
                         split (analysis/reconcile document (m/delete-selection document #{[:bonds 6]}))
                         split-tree (cdx/read (chemdraw/write-binary split))
                         split-record (first (filter source-tree/chemical-property? (source-tree/objects split-tree)))
                         [first-piece second-piece & members] (chemdraw/id-list split-record 0xb82)
                         fragments (into #{} (keep #(when (= 0x8003 (:tag %)) (:id %))) (source-tree/objects split-tree))]
                     (is (= 1 (count records)))
                     (is (= 9 (:id record)))
                     (is (= [2 3 4 6] (chemdraw/id-list record 0xb82)))
                     (is (= [3] (get-in record [:properties 0xd06])))
                     (is (= (cdx/point [157.32 182.59]) (get-in record [:properties 0xd08])))
                     (is (= "Chemical Formula: C2H6\nExact Mass: 30.05\nMolecular Weight: 30.07" (:text analysis)))
                     (is (= (:pos before) (:pos analysis)))
                     (is (not-any? #(str/includes? % "basis objects") (chemdraw/export-warnings edited)))
                     (is (str/starts-with? (get-in split (conj caption :text)) "Chemical Formula: C2H8O\n"))
                     (is (= #{first-piece second-piece} fragments))
                     (is (= [3 4 5 7] members)))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest portable-drawings-reserve-hidden-ids-when-pasting-then-drawing
  (let [host (cdxml/read (str "<CDXML><page id='1'><fragment id='2'>"
                              "<n id='3' p='45 54'/><n id='4' p='60 54'/><b id='5' B='3' E='4'/>"
                              "</fragment></page></CDXML>"))
        [merged] (m/append-document host host [80 0])
        stored (native/write merged)
        payload (reader/read-string stored)
        reserved (source-tree/maximum-id (get-in payload [:cdx-source :tree]))
        older (pr-str (assoc payload :last-id (dec (m/next-id merged))))]
    (is (> reserved (dec (m/next-id merged))))
    (is (>= (:last-id payload) reserved))
    (doseq [text [stored older]]
      (let [document (native/read text)
            [document a] (m/add-atom document [45 90])
            [document b] (m/add-atom document [60 90])
            edited (m/connect document a b)
            cdx (cdx/read (chemdraw/write-binary edited))
            identifiers (keep (fn [{:keys [id tag]}] (when (and (pos? id) (not= tag 0x8011)) id))
                              (source-tree/objects cdx))
            xml (cdxml/read (cdxml/write-for-transfer edited))]
        (is (> a reserved))
        (is (= (count identifiers) (count (set identifiers))))
        (is (= (m/all-items edited) (m/all-items xml) (m/all-items (chemdraw/read cdx))))
        (is (= 3 (count (:bonds xml))))))))

(deftest cdxml-transfer-encodes-literal-scripts-on-authored-captions
  (let [text "−H₂O and x²⁻"
        styled {:text text :face 2 :font "Arial" :size 11 :color "#394e53"}
        authored (assoc m/blank :objects {2 {:kind :text :text text :runs [styled] :pos [50 60]}
                                         3 {:kind :text :text "y²" :runs [{:text "y²" :face 64}] :pos [50 90]}})
        archive (cdxml/read (cdxml/write authored))
        transfer (cdxml/read (cdxml/write-for-transfer authored))
        runs (get-in transfer [:objects 2 :runs])]
    (is (= text (get-in archive [:objects 2 :text])))
    (is (= "−H2O and x2−" (get-in transfer [:objects 2 :text])))
    (is (= [["−H" 2] ["2" 34] ["O and x" 2] ["2−" 66]]
           (mapv (juxt :text :face) runs)))
    (is (every? #(= ["Arial" 11 "#394e53"] ((juxt :font :size :color) %)) runs))
    (is (= "y²" (get-in transfer [:objects 3 :text])))
    (is (empty? (cdxml/export-warnings authored)))))

(deftest cdxml-transfer-retains-an-untouched-native-caption
  (let [file (str "<CDXML><page id='1'><t id='2' p='60 60' Extra='keep'><s>H₂O</s></t>"
                  "<t id='3' p='60 90'><s>Heat</s></t></page></CDXML>")
        document (cdxml/read file)
        edited (update-in document [:objects 3] assoc :text "SO₄²⁻" :runs [{:text "SO₄²⁻"}])
        exported (cdxml/write-for-transfer edited)
        reopened (cdxml/read exported)]
    (is (= file (cdxml/write-for-transfer document)))
    (is (= "H₂O" (get-in reopened [:objects 2 :text])))
    (is (str/includes? exported "Extra=\"keep\""))
    (is (= ["SO" "4" "2−"] (mapv :text (get-in reopened [:objects 3 :runs]))))
    (is (= [0 32 64] (mapv :face (get-in reopened [:objects 3 :runs]))))))

(deftest atom-number-display-inherits-and-can-be-overridden
  (let [xml (str "<CDXML ShowAtomNumber='yes'><page id='1'><fragment id='2'>"
                 "<n id='3' p='40 40' AtomNumber='12a'/><n id='4' p='54.4 40' AtomNumber='13' ShowAtomNumber='no'/>"
                 "<b id='5' B='3' E='4'/></fragment></page></CDXML>")
        original (cdxml/read xml)
        hidden (cdxml/read (str/replace xml " ShowAtomNumber='yes'" ""))
        [pasted _] (m/append-document m/blank original [90 68])
        reopened (cdxml/read (cdxml/write pasted))
        moved (assoc-in original [:nodes 4 :pos] [54.4 42])
        edited (-> original (update-in [:nodes 3] dissoc :atom-number)
                   (update-in [:nodes 4] #(-> % (assoc :atom-number "6′") (dissoc :atom-number-hidden?))))
        reread (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= "12a" (get-in original [:nodes 3 :atom-number])))
    (is (= #{3} (set (keys (drawing/atom-number-layouts original)))))
    (is (= "13" (get-in hidden [:nodes 4 :atom-number])))
    (is (empty? (drawing/atom-number-layouts hidden)))
    (is (= ["12a"] (mapv (comp :text first :runs) (vals (drawing/atom-number-layouts reopened)))))
    (is (= #{3} (set (keys (drawing/atom-number-layouts (cdxml/read (cdxml/write moved)))))))
    (is (nil? (get-in reread [:nodes 3 :atom-number])))
    (is (= "6′" (get-in reread [:nodes 4 :atom-number])))
    (is (= #{4} (set (keys (drawing/atom-number-layouts reread)))))
    (is (= "6′" (get-in (cdxml/read (cdxml/write edited)) [:nodes 4 :atom-number])))
    (is (= 1 (m/bond-order reread 4)))))

(defn find-element [tree name id]
  (first (filter #(and (= name (:name %)) (= (str id) (get-in % [:attrs "id"])))
                 (tree-seq #(seq (:children %)) :children tree))))

(deftest untouched-source-is-exact
  (let [document (cdxml/read source)]
    (is (= source (cdxml/write document)))
    (is (= "αβ…" (get-in document [:objects 7 :text])))
    (is (= 2 (count (:nodes document))))
    (is (= 1 (count (:bonds document))))
    (is (seq (:warnings document)))
    (is (seq (chemdraw/export-warnings document)))
    (is (empty? (cdxml/export-warnings document)))))

(deftest new-native-documents-match-caption-and-atom-label-defaults
  (let [document (assoc-in m/blank [:style :font-size] 11.5)
        binary (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
    (doseq [drawing [document binary]
            :let [attrs (:attrs (parsed (cdxml/write drawing)))]]
      (is (= "11.5" (get attrs "LabelSize") (get attrs "CaptionSize")))
      (is (= (get attrs "LabelFont") (get attrs "CaptionFont")))
      (is (= "0" (get attrs "CaptionFace"))))))

(deftest edited-native-captions-are-literal-text
  (let [runs [{:text "H"} {:text "2" :face 32} {:text "O"}]]
    (doseq [interpretation [nil "yes" "no"]]
      (let [source (str/replace source "<t id='7' p='0 40'>"
                                (str "<t id='7' p='0 40' VendorNote='condition'"
                                     (when interpretation (str " InterpretChemically='" interpretation "'")) ">"))
            document (cdxml/read source)
            layout (assoc-in document [:objects 7 :text-anchor] "middle")
            edited (update-in document [:objects 7] assoc :text "H2O" :runs runs)
            xml (parsed (cdxml/write edited))
            binary (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)
            from-binary (parsed (cdxml/write binary))
            caption #(find-element % "t" 7)]
        (is (= source (cdxml/write document)))
        (is (= interpretation (get-in (caption (parsed (cdxml/write layout))) [:attrs "InterpretChemically"])))
        (is (= "condition" (get-in (caption xml) [:attrs "VendorNote"])))
        (doseq [tree [xml from-binary]]
          (let [text (caption tree)]
            (is (= "no" (get-in text [:attrs "InterpretChemically"])))
            (is (= "H2O" (cdxml/contents text)))
            (is (= "32" (get-in (second (cdxml/children text "s")) [:attrs "face"])))
            (is (= "OH" (cdxml/contents (find-element tree "t" 5))))))))))

(deftest removing-a-condition-or-product-retains-the-surviving-native-step
  (let [source (str "<CDXML><page id='1'><fragment id='2'><n id='3' p='10 40' Element='7'/></fragment>"
                    "<fragment id='4'><n id='5' p='90 40' Element='8'/></fragment>"
                    "<graphic id='7' GraphicType='Line' SupersededBy='8' BoundingBox='30 40 70 40'/>"
                    "<arrow id='8' Tail3D='30 40 0' Head3D='70 40 0' ArrowheadHead='Full'/>"
                    "<t id='9' p='42 22'><s>Heat</s></t>"
                    "<scheme id='10' VendorNote='scheme'><step id='11' VendorNote='step' ReactionStepReactants='2' "
                    "ReactionStepProducts='4' ReactionStepArrows='7' ReactionStepObjectsAboveArrow='9'>"
                    "<!-- keep native step metadata --></step></scheme></page></CDXML>")
        document (cdxml/read source)
        removed (m/delete-selection document #{[:objects 9]})
        exported (cdxml/write removed)
        tree (parsed exported)
        step (find-element tree "step" 11)
        without-product (m/delete-selection removed #{[:nodes 5]})
        open-source (cdxml/write without-product)
        open-step (get-in (cdxml/read open-source) [:schemes 10 0])]
    (is (= [{:object 9}] (get-in document [:schemes 10 0 :above])))
    (is (= [8] (get-in document [:schemes 10 0 :arrows])))
    (is (empty? (get-in (cdxml/read exported) [:schemes 10 0 :above])))
    (is (= "7" (get-in step [:attrs "ReactionStepArrows"])))
    (is (= "step" (get-in step [:attrs "VendorNote"])))
    (is (= "scheme" (get-in (find-element tree "scheme" 10) [:attrs "VendorNote"])))
    (is (str/includes? exported "<!-- keep native step metadata -->"))
    (is (nil? (find-element tree "t" 9)))
    (is (= [[3]] (:reactants open-step)))
    (is (empty? (:products open-step)))
    (is (= [8] (:arrows open-step)))
    (is (str/includes? open-source "<!-- keep native step metadata -->"))
    (let [blank-step (m/delete-selection without-product #{[:nodes 3]})]
      (is (nil? (find-element (parsed (cdxml/write blank-step)) "step" 11))))))

(deftest explicit-abnormal-valence-survives-binary-interchange
  (let [original (str/replace source "Z='-1'" "Z='-1' AbnormalValence='yes'")
        document (cdxml/read original)
        binary (-> document chemdraw/write cdx/write cdx/read)
        node (first (filter #(= 3 (:id %)) (tree-seq #(seq (:children %)) :children binary)))
        restored (-> binary chemdraw/read cdxml/write parsed)]
    (is (= original (cdxml/write document)))
    (is (= [] (get-in node [:properties 0x429])))
    (is (= "yes" (get-in (find-element restored "n" 3) [:attrs "AbnormalValence"])))))

(deftest unrelated-source-survives-an-edit
  (let [document (cdxml/read source)
        moved (m/transform-selection document #{[:nodes 4]} #(v/translate % [5 2]))
        result (cdxml/write moved) root (parsed result)
        restored (cdxml/read result)]
    (is (= [35 2] (get-in restored [:nodes 4 :pos])))
    (is (= "root" (get-in root [:attrs "Extra"])))
    (is (= "node" (get-in (find-element root "n" 4) [:attrs "Extra"])))
    (is (= "label" (get-in (find-element root "t" 5) [:attrs "Extra"])))
    (is (= "run" (get-in (first (cdxml/children (find-element root "t" 5) "s")) [:attrs "Extra"])))
    (is (str/includes? result "<![CDATA[preserve <this>]]>"))
    (is (every? #(str/includes? result %) ["<!-- before -->" "<?review keep?>" "<!-- inside -->" "<!-- after -->"]))
    (is (= (:children (first (cdxml/children (parsed source) "fonttable")))
           (:children (first (cdxml/children root "fonttable")))))))

(deftest label-edits-and-resource-additions-preserve-metadata
  (let [document (cdxml/read source)
        changed (-> document
                    (update-in [:nodes 4] #(-> % (dissoc :label-runs :label :label-pos :label-box)
                                                 (assoc :elem :N :hydrogen-count 2 :style {:font "Arial" :color "#e54438"})))
                    (assoc-in [:objects 7 :runs] [{:text "γδ…" :font "Arial" :size 12 :face 1 :color "#21773f"}]))
        result (cdxml/write changed) root (parsed result) restored (cdxml/read result)
        table (first (cdxml/children root "fonttable"))
        palette (first (cdxml/children root "colortable"))]
    (is (= "label" (get-in (find-element root "t" 5) [:attrs "Extra"])))
    (is (= "run" (get-in (first (cdxml/children (find-element root "t" 5) "s")) [:attrs "Extra"])))
    (is (= "keep" (get-in table [:attrs "Note"])))
    (is (= "font" (get-in (first (cdxml/children table "font")) [:attrs "Note"])))
    (is (= "palette" (get-in palette [:attrs "Note"])))
    (is (= "white" (get-in (first (cdxml/children palette "color")) [:attrs "Note"])))
    (is (= :N (get-in restored [:nodes 4 :elem])))
    (is (= "γδ…" (get-in restored [:objects 7 :text])))
    (is (= "Arial" (get-in restored [:objects 7 :runs 0 :font])))
    (is (= "#21773f" (get-in restored [:objects 7 :runs 0 :color])))))

(deftest unsupported-inline-metadata-loss-is-explicit
  (let [original (str/replace source "<s font='3' size='12'>" "<s font='3' size='12' Extra='caption'>")
        document (cdxml/read original)
        reformatted (assoc-in document [:objects 7 :runs] [{:text "α" :size 12} {:text "β…" :size 10}])]
    (is (empty? (cdxml/export-warnings document)))
    (is (some #(str/includes? % "inline CDXML metadata") (cdxml/export-warnings reformatted)))))

(deftest new-documents-and-conversion-diagnostics
  (let [restored (cdxml/read (cdxml/write ethanol))]
    (is (= 3 (count (:nodes restored))))
    (is (= 2 (count (:bonds restored))))
    (is (= [24 0] (get-in restored [:nodes 3 :pos]))))
  (let [tree (-> (chemdraw/write ethanol)
                 (assoc-in [:properties 0x4001] [1 2])
                 (update :children conj {:tag 0x8fff :id 100 :properties {} :children []}))
        document (chemdraw/read tree)
        result (cdxml/write document)]
    (is (= 1 (count (cdxml/export-warnings document))))
    (is (not (str/includes? result "objecttag")))
    (is (= 3 (count (:nodes (cdxml/read result)))))))

(deftest absolute-bond-spacing-and-edited-source-styles
  (let [original (cdxml/read source)
        edited (-> original (assoc-in [:style :bond-spacing-abs] 4.5) (assoc-in [:style :line-width] 1.75)
                   (assoc-in [:bonds 6 :style] {:bond-spacing-abs 2 :line-width 0.75}))
        xml (cdxml/read (cdxml/write edited))
        binary (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]
    (doseq [restored [xml binary]]
      (is (= 4.5 (get-in restored [:style :bond-spacing-abs])))
      (is (= 1.75 (get-in restored [:style :line-width])))
      (is (= 2 (get-in restored [:bonds 6 :style :bond-spacing-abs])))
      (is (= 0.75 (get-in restored [:bonds 6 :style :line-width])))
      (is (= 2 (drawing/bond-separation restored (get-in restored [:bonds 6])))))
    (let [cleared (assoc-in xml [:bonds 6 :style :bond-spacing-abs] nil)
          restored (cdxml/read (cdxml/write cleared))]
      (is (nil? (get-in restored [:bonds 6 :style :bond-spacing-abs])))
      (is (= 4.5 (drawing/bond-separation restored (get-in restored [:bonds 6])))))
    (is (= "bond" (get-in (find-element (parsed (cdxml/write edited)) "b" 6) [:attrs "Extra"])))))

(deftest per-bond-spacing-takes-precedence-over-document-spacing
  (let [text (-> source
                 (str/replace "BondLength='30'" "BondLength='30' BondSpacing='12' BondSpacingAbs='5.5'")
                 (str/replace "Extra='bond'" "Extra='bond' Order='2' BondSpacing='8'"))
        document (cdxml/read text)
        absolute (assoc-in document [:bonds 6 :style :bond-spacing-abs] 1.5)
        inherited (update-in document [:bonds 6 :style] dissoc :bond-spacing)
        [pasted _ ids] (m/append-document m/blank document [100 100])
        separation #(drawing/bond-separation %1 (get-in %1 [:bonds %2]))]
    (doseq [reopened [document (cdxml/read (cdxml/write document))
                      (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (= 2.4 (separation reopened 6))))
    (is (= 1.5 (separation absolute 6)))
    (is (= 5.5 (separation inherited 6)))
    (is (= 2.4 (separation pasted (ids [:bonds 6]))))))

(deftest copied-bonds-retain-spacing-across-document-defaults
  (let [control (str/replace source "Extra='bond'" "Extra='bond' Order='2'")
        relative (cdxml/read (str/replace control "BondLength='30'" "BondLength='30' BondSpacing='8'"))
        absolute (cdxml/read (str/replace control "BondLength='30'" "BondLength='30' BondSpacingAbs='5.5'"))]
    (doseq [[target fragment host-gap copied-gap] [[absolute relative 5.5 2.4] [relative absolute 2.4 5.5]]
            :let [[merged _ ids] (m/append-document target fragment [100 100])
                  copied (ids [:bonds 6])]
            reopened [merged (cdxml/read (cdxml/write merged))
                      (-> merged chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (= host-gap (drawing/bond-separation reopened (get-in reopened [:bonds 6]))))
      (is (= copied-gap (drawing/bond-separation reopened (get-in reopened [:bonds copied])))))))

(deftest clearing-native-absolute-spacing-clears-its-signed-marker
  (let [text (fs/readFileSync "test/fixtures/native/absolute-spacing.cdxml" "utf8")
        document (cdxml/read text)
        signed (-> text (str/replace "6535.4" "-18.2") (str/replace "6546.2" "-7.4") cdxml/read)
        old-drawing (-> document (assoc-in [:style :bond-spacing] 65.354)
                        (assoc-in [:bonds 101 :style :bond-spacing] 65.462))
        separation #(drawing/bond-separation % (get-in % [:bonds 101]))]
    (is (= text (cdxml/write document)))
    (is (= (:style document) (:style signed)))
    (is (= 0.18 (get-in document [:style :bond-spacing])))
    (is (nil? (get-in document [:bonds 101 :style :bond-spacing])))
    (is (= 2.25 (separation document) (separation signed) (separation old-drawing)))
    (doseq [original [document old-drawing]
            :let [cleared (-> original
                              (update :style dissoc :bond-spacing-abs)
                              (update-in [:bonds 101 :style] dissoc :bond-spacing-abs))
                  xml (cdxml/write cleared)]
            restored [cleared (cdxml/read xml) (-> cleared chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (< (abs (- 10.8 (separation restored))) 1e-9))
      (is (not (str/includes? xml "BondSpacingAbs=")))
      (is (not-any? #(str/includes? xml %) ["6535.4" "6546.2"])))))

(deftest native-browser-bond-style-edits
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/bond-style-edits-input.cdxml" "utf8"))
        native (cdxml/read (fs/readFileSync "test/fixtures/native/absolute-spacing.cdxml" "utf8"))]
    ;; The native save establishes field retention, not equivalent contours.
    ;; Its independently captured SVG remains in the review gallery.
    (doseq [document [input native]]
      (is (= 24 (count (:nodes document))))
      (is (= 16 (count (:bonds document))))
      (is (= 5.5 (get-in document [:style :bond-spacing-abs])))
      (is (= 1.25 (get-in document [:style :line-width])))
      (is (= 2.25 (get-in document [:bonds 101 :style :bond-spacing-abs])))
      (is (= 0.75 (get-in document [:bonds 101 :style :line-width])))
      (is (= 1 (get-in document [:bonds 103 :double-side])))
      (is (nil? (get-in document [:bonds 125 :display2])))
      (is (= 2 (get-in document [:bonds 125 :order])))
      (is (= :dash (get-in document [:bonds 102 :display2])))
      (doseq [warnings [(cdxml/export-warnings document) (chemdraw/export-warnings document)]]
        (is (some #(str/includes? % "Absolute bond spacing") warnings))))
    (is (= 2 (get-in input [:bonds 102 :order])))
    (is (= 1.5 (get-in native [:bonds 102 :order])))
    (is (not-any? #(str/includes? % "Absolute bond spacing") (cdxml/export-warnings m/blank)))))

(deftest browser-point-gap-exports-recover-both-style-scopes-after-native-save
  (let [file "point-spacing-export"
        input (fs/readFileSync (str "test/fixtures/transfer/" file ".cdxml") "utf8")
        original (cdxml/read input)
        binary (-> (fs/readFileSync (str "test/fixtures/native/" file ".cdx")) cdx/read chemdraw/read)
        xml (cdxml/read (fs/readFileSync (str "test/fixtures/native/" file ".cdxml") "utf8"))
        explicit-native-edit (cdxml/read (str/replace-first input "BondSpacing=\"11.3\"" "BondSpacing=\"32\""))
        effective (fn [doc]
                    (let [row #(get-in doc [:nodes (first (m/ends %)) :pos 1])]
                      (mapv #(drawing/bond-separation doc %) (sort-by row (vals (:bonds doc))))))]
    (doseq [document [original binary xml]]
      (is (= 5.5 (get-in document [:style :bond-spacing-abs])))
      (is (= [2.25 2.25 5.5 5.5] (effective document)))
      (is (= 8 (count (:nodes document))))
      (is (= [2 2 2 3] (sort (map :order (vals (:bonds document)))))))
    (is (= 0.32 (get-in explicit-native-edit [:bonds 3 :style :bond-spacing])))
    (is (nil? (get-in explicit-native-edit [:bonds 3 :style :bond-spacing-abs])))
    (let [single (-> original (assoc-in [:bonds 3 :order] 1) cdxml/write cdxml/read)
          cleared (-> original (update :style dissoc :bond-spacing-abs) cdxml/write cdxml/read)]
      (is (= 2.25 (get-in single [:bonds 3 :style :bond-spacing-abs])))
      (is (nil? (get-in cleared [:bonds 9 :style :bond-spacing])))
      (is (nil? (get-in cleared [:style :bond-spacing-abs]))))
    (let [narrow (assoc-in original [:bonds 3 :style :bond-spacing-abs] 0.5)]
      (doseq [warnings [(cdxml/export-warnings narrow) (chemdraw/export-warnings narrow)]]
        (is (some #(str/includes? % "outside ChemDraw's supported range") warnings))))))

(deftest text-resources-precede-drawing-objects
  (doseq [document [(assoc m/blank :nodes {1 {:elem :C :pos [50 50] :radical 2 :hydrogen-count 3}})
                    (-> (cdxml/read source)
                        (assoc-in [:objects 7 :runs] [{:text "αβ…" :font "Arial" :size 12 :color "#21773f"}]))]]
    (let [root (parsed (cdxml/write document))
          names (vec (keep :name (:children root)))
          page (.indexOf names "page")]
      (is (< -1 (.indexOf names "fonttable") page))
      (is (< -1 (.indexOf names "colortable") page)))))

(deftest native-doublet-resource-order-regression
  (let [input (fs/readFileSync "test/fixtures/transfer/doublet-resources-input.cdxml" "utf8")
        native (fs/readFileSync "test/fixtures/transfer/doublet-resources-native.cdxml" "utf8")
        supplied (cdxml/read input)
        restored (cdxml/read native)
        root (parsed native)
        node (find-element root "n" 6)
        doublet (assoc m/blank :nodes {1 {:elem :C :pos [50 50] :radical 2 :hydrogen-count 3}})
        binary (-> doublet chemdraw/write-binary cdx/read chemdraw/read)
        custom (assoc-in doublet [:nodes 1 :label] "Custom group")]
    ;; Native evidence is independent of our own writer/reader round trip.
    (is (= {:elem :C :radical 2 :hydrogen-count 3}
           (select-keys (get-in supplied [:nodes 6]) [:elem :radical :hydrogen-count])
           (select-keys (get-in restored [:nodes 6]) [:elem :radical :hydrogen-count])))
    (is (nil? (get-in node [:attrs "Warning"])))
    (is (not= "Unspecified" (get-in node [:attrs "NodeType"])))
    (is (= 17 (count (:nodes restored))))
    (is (= 5 (count (:bonds restored))))
    (is (empty? (cdxml/export-warnings doublet)))
    (is (= 2 (get-in binary [:nodes 1 :radical])))
    (is (= [:electron] (mapv :symbol (drawing/atom-symbols binary 1))))
    (is (empty? (chemdraw/export-warnings doublet)))
    (is (some #(str/includes? % "Editable SVG retains the original atom properties") (chemdraw/export-warnings custom)))
    ;; The separate native triplet conversion is still reported.
    (is (some #(str/includes? % "triplet") (cdxml/export-warnings supplied)))))

(deftest native-triplet-tags-require-two-electrons-and-matching-atom-chemistry
  (let [fixture #(str "test/fixtures/native/triplet-carbene." %)
        raw (fs/readFileSync (fixture "cdxml") "utf8")
        tree (cdx/read (fs/readFileSync (fixture "cdx")))
        xml (cdxml/read raw)
        binary (chemdraw/read tree)
        isotope-path (conj (get-in binary [:nodes 7 :cdx-path]) :properties 0x420)
        edited (chemdraw/read (assoc-in tree isotope-path (cdx/bytes 14 2)))
        removed-dot (cdxml/read (str/replace raw #"<graphic\s+id=\"15\"[\s\S]*?</graphic>" ""))
        untagged (cdxml/read (str/replace raw #"<objecttag[^>]*triplet-radical[^>]*/>" ""))
        states #(mapv (fn [id] (get-in % [:nodes id :radical])) [2 7])]
    (is (= "Singlet" (get-in (find-element (parsed raw) "n" 7) [:attrs "Radical"])))
    (is (= [1 3] (states xml) (states binary)))
    (is (= [1 1] (states edited) (states removed-dot) (states untagged)))
    (is (= "Triplet" (get-in (find-element (parsed (cdxml/write-for-transfer xml)) "n" 7) [:attrs "Radical"])))
    (is (some #(str/includes? % "triplets as singlets") (cdxml/export-warnings xml)))
    (doseq [doc [xml binary]]
      (is (= 13 (get-in doc [:nodes 7 :isotope])))
      (is (= 0 (m/hydrogens doc 7)))
      (is (= [:electron :electron] (mapv :symbol (drawing/atom-symbols doc 7)))))))

(deftest native-saves-retain-a-fishhook-on-a-positioned-electron
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/radical-fishhook.cdxml" "utf8"))
        fixture #(str "test/fixtures/native/radical-fishhook-resaved." %)
        raw (fs/readFileSync (fixture "cdxml") "utf8")
        binary (-> (fs/readFileSync (fixture "cdx")) cdx/read chemdraw/read)
        arrow #(some (fn [[_ object]] (when (= :arrow (:kind object)) object)) (:objects %))
        initial (arrow source)
        removed (cdxml/read (str/replace raw #"<graphic\s+id=\"14\"[\s\S]*?</graphic>" ""))
        isotope-changed (cdxml/read (str/replace raw "Isotope=\"13\"" "Isotope=\"14\""))]
    (is (= "Doublet" (get-in (find-element (parsed raw) "n" 2) [:attrs "Radical"])))
    (doseq [drawing [source binary (cdxml/read raw)]
            :let [{:keys [anchors from to arrow-type]} (arrow drawing)
                  source (get-in anchors [:from :item])
                  donor (get-in drawing source)]]
      (is (= :fishhook arrow-type))
      (is (= [:nodes 2] source))
      (is (= [:nodes 6] (get-in anchors [:to :item])))
      (is (= [13 3] ((juxt :isotope :radical) donor)))
      (is (= 2 (count (:chemical-symbols donor))))
      (is (= :electron (:symbol (symbols/electron-by-id donor (get-in anchors [:from :electron-id])))))
      (is (empty? (:schemes drawing)))
      (is (< (v/distance from (:from initial)) 0.004))
      (is (< (v/distance to (:to initial)) 0.004)))
    (is (= 2 (get-in removed [:nodes 2 :radical]) (get-in isotope-changed [:nodes 2 :radical])))
    (is (nil? (get-in (arrow removed) [:anchors :from])))
    (is (< (v/distance (:from (arrow removed)) (:from initial)) 0.004))
    (let [dots-only (cdxml/write-for-transfer (assoc source :objects {}))
          reopened (cdxml/read dots-only)
          cleared (m/edit-atom reopened 2 (dissoc (get-in reopened [:nodes 2]) :radical :chemical-symbols))]
      (is (str/includes? dots-only "/molsketch/arrow-anchor/electron/"))
      (is (not (str/includes? (cdxml/write-for-transfer cleared) "/molsketch/arrow-anchor/electron/"))))))

(deftest chemdraw-binary-doublet-can-be-written-as-a-hydrogen-count-and-a-tagged-dot
  (let [fixture #(str "test/fixtures/native/inline-doublet-fishhook-resaved." %)
        tree (cdx/read (fs/readFileSync (fixture "cdx")))
        binary (chemdraw/read tree)
        xml (cdxml/read (fs/readFileSync (fixture "cdxml") "utf8"))
        path (get-in binary [:nodes 2 :cdx-path])
        without-owner (chemdraw/read (update-in tree (conj path :children)
                                              #(filterv (fn [child] (not= 0x8011 (:tag child))) %)))
        saturated (chemdraw/read (assoc-in tree (conj path :properties 0x42b) (cdx/bytes 3 2)))
        singlet (chemdraw/read (assoc-in tree (conj path :properties 0x422) [1]))
        atom-radical #(get-in % [:nodes 2 :radical])
        arrow #(some (fn [object] (when (= :arrow (:kind object)) object)) (vals (:objects %)))]
    (is (nil? (get-in tree (conj path :properties 0x422))))
    (is (= [2 0] (get-in tree (conj path :properties 0x42b))))
    (is (nil? (atom-radical without-owner)))
    (is (nil? (atom-radical saturated)))
    (is (= 1 (atom-radical singlet)))
    (doseq [drawing [binary xml]
            :let [{:keys [anchors from to arrow-type head]} (arrow drawing)
                  [dot] (drawing/atom-symbols drawing 2)]]
      (is (= 2 (atom-radical drawing) (m/hydrogens drawing 2)))
      (is (= :fishhook arrow-type))
      (is (= :half-left head))
      (is (= :electron (:symbol dot)))
      (is (= {:item [:nodes 2] :electron-id (:electron-id dot)} (:from anchors)))
      (is (< (v/distance [117.172119140625 56.303466796875] (:pos dot)) 0.005))
      (is (< (v/distance [117.68992367875823 53.48623183733478] from) 0.005))
      (is (< (v/distance [164.172119140625 39.303466796875] to) 0.005)))))

(deftest a-saved-inline-doublet-gets-a-native-electron-on-binary-transfer
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/legacy-keyboard-doublet.cdxml" "utf8"))
        old (-> (fs/readFileSync "test/fixtures/native/legacy-keyboard-doublet-before.cdx") cdx/read chemdraw/read)
        fixed (-> (fs/readFileSync "test/fixtures/native/legacy-keyboard-doublet-fixed.cdx") cdx/read chemdraw/read)
        transfer (-> input chemdraw/write-binary cdx/read chemdraw/read)
        radical #(ffirst (filter (fn [[_ node]] (= 2 (:radical node))) (:nodes %)))]
    (is (radical input))
    (is (nil? (radical old)))
    (is (empty? (drawing/atom-symbols input (radical input))))
    (doseq [document [fixed transfer]]
      (is (= [:electron] (mapv :symbol (drawing/atom-symbols document (radical document)))))
      (is (= 2 (count (:nodes document))))
      (is (= 1 (count (:bonds document)))))))

(deftest custom-doublets-keep-their-label-ink-and-gain-a-native-electron
  (let [original (native/read (fs/readFileSync "test/fixtures/transfer/custom-label-doublets.molsketch" "utf8"))
        editable (-> original svg/write svg/read)
        sources [(-> original cdxml/write-for-transfer cdxml/read)
                 (-> original chemdraw/write-binary cdx/read chemdraw/read)]
        labels {1 "R*", 3 "Ligand·B", 5 "Site·A", 7 "Site C"}
        first-glyph (fn [document id] (:pos (first (drawing/label-glyphs document id #(not (symbols/electron-glyph? %))))))
        electron (fn [document id] (first (drawing/atom-symbols document id)))
        original-dot (fn [id]
                       (or (electron original id)
                           (drawing/glyph-electron (get-in original [:nodes id])
                                                   (last (drawing/label-glyphs original id symbols/electron-glyph?)))))]
    (is (= (:nodes original) (:nodes editable)))
    (doseq [document sources
            [id label] labels
            :let [node (get-in document [:nodes id])
                  mark (electron document id)
                  expected (original-dot id)]]
      (is (= [label 2 2] ((juxt :label :radical :hydrogen-count) node)))
      (is (= [:electron] (mapv :symbol (drawing/atom-symbols document id))))
      (is (< (v/distance (:pos mark) (:pos expected)) 0.001))
      (is (< (v/distance (:span mark) (:span expected)) 0.001))
      (is (< (v/distance (first-glyph document id) (first-glyph original id)) 0.001)))
    (doseq [document sources]
      (is (= [["Site·A" "#376d70"]]
             (mapv (juxt :text :color) (get-in document [:nodes 5 :label-runs]))))
      (is (= "#376d70" (get-in (electron document 5) [:style :color])))
      (is (= (update-vals (:bonds original) #(select-keys % [:ends :order]))
             (update-vals (:bonds document) #(select-keys % [:ends :order]))))
      (doseq [id (keys (:bonds original))]
        (is (every? #(< % 0.001)
                    (map (fn [a b] (abs (- a b)))
                         (drawing/bond-ink-box (drawing/bond original id))
                         (drawing/bond-ink-box (drawing/bond document id)))))))))

(deftest native-resaves-keep-custom-doublets-editable-and-visible
  (let [fixture #(str "test/fixtures/native/custom-label-doublets." %)
        exported (cdxml/read (fs/readFileSync "test/fixtures/transfer/custom-label-doublets.cdxml" "utf8"))
        xml-source (fs/readFileSync (fixture "cdxml") "utf8")
        native-xml (cdxml/read xml-source)
        native-cdx (-> (fs/readFileSync (fixture "cdx")) cdx/read chemdraw/read)
        native-svg (parsed (fs/readFileSync (fixture "svg") "utf8"))
        ids [1 3 5 7]
        marks (fn [document] (mapv #(first (drawing/atom-symbols document %)) ids))
        native-dots (for [path (:children native-svg)
                           :when (= "path" (:name path))
                           :let [attrs (:attrs path)
                                 [_ x y radius] (re-find #"M ([0-9.]+),([0-9.]+) A ([0-9.]+)," (get attrs "d" ""))
                                 [_ scale] (re-find #"matrix\(([0-9.]+) " (get attrs "transform" ""))]
                           :when (and radius scale)]
                       (let [[x y radius scale] (map js/Number [x y radius scale])]
                         {:pos [(* (+ x radius) scale) (* y scale)] :radius (* radius scale)}))
        properties #(mapv (fn [id] (select-keys (get-in % [:nodes id]) [:label :radical :pos])) ids)]
    (is (= 4 (count native-dots)))
    (doseq [[{:keys [pos radius]} mark] (map vector native-dots (marks exported))]
      (is (< (abs (- radius (symbols/electron-radius (drawing/style exported mark)))) 0.002))
      (is (< (v/distance pos (:pos mark)) 0.002)))
    (doseq [document [native-cdx native-xml]]
      (is (= (properties exported) (properties document)))
      (is (= 4 (count (:bonds document))))
      (is (= [:electron :electron :electron :electron] (mapv :symbol (marks document))))
      (is (= "#376d70" (get-in (nth (marks document) 2) [:style :color])))
      (doseq [[expected actual] (map vector (marks exported) (marks document))]
        (is (< (v/distance (:pos expected) (:pos actual)) 0.007))))
    (is (some #(str/includes? % "hydrogen count") (cdxml/export-warnings exported)))))

(deftest native-condensed-electrons-survive-a-rotation-and-expansion
  (async done
    (let [load-native #(cdxml/read (fs/readFileSync (str "test/fixtures/native/" % ".cdxml") "utf8"))
          collapsed (load-native "condensed-radical-marks")
          native-expanded (load-native "expanded-condensed-radical-marks")
          binary (-> collapsed chemdraw/write-binary cdx/read chemdraw/read)
          expanded (abbreviations/expand-all collapsed)
          reopened (abbreviations/expand-all binary)
          rotation (fn [document id]
                     (let [path (get-in document [:objects id :cdx-path])]
                       (cdx/integer (get-in (chemdraw/write document) (conj path :properties 0x205)) true)))
          sites (fn [document]
                  (sort-by :elem (filter :radical (vals (:nodes document)))))]
      (is (= 2 (count (abbreviations/expandable-ids collapsed (m/all-items collapsed)))))
      (is (= [983040 983040] (mapv (partial rotation collapsed) [5 15])
             (mapv (partial rotation binary) [5 15])))
      (doseq [document [expanded reopened native-expanded]]
        (let [radicals (sites document)]
          (is (= 8 (count (:nodes document))))
          (is (= 6 (count (:bonds document))))
          (is (= [[:C 2 2] [:N 2 0]] (mapv (juxt :elem :radical :hydrogen-count) radicals)))
          (is (= [[:electron] [:electron]] (mapv #(mapv :symbol (:chemical-symbols %)) radicals)))))
      (doseq [[a b] (map vector (sites expanded) (sites reopened))]
        (is (< (v/distance (get-in a [:chemical-symbols 0 :offset])
                           (get-in b [:chemical-symbols 0 :offset])) 0.01)))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [expanded reopened native-expanded])))
          (.then (fn [results]
                   (is (= ["CC[N]CO.[CH2]CC" "CC[N]CO.[CH2]CC" "CC[N]CO.[CH2]CC"] (vec (array-seq results))))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest rotated-captions-preserve-native-geometry-and-use-oriented-picking
  (let [source (fs/readFileSync "test/fixtures/native/expanded-condensed-radical-marks.cdxml" "utf8")
        document (cdxml/read source)
        caption (get-in document [:objects 5])
        corners (drawing/caption-corners document caption)
        [left top right bottom :as bounds] (selection/object-box document 5)
        direction (v/displacement (first corners) (second corners))
        edited (update-in document [:objects 5] assoc :text "First attachment" :runs [{:text "First attachment"}])
        reversed (assoc-in edited [:objects 5 :rotation] -37.5)
        cleared (update-in reversed [:objects 5] dissoc :rotation)
        pass-through (fn [doc] (-> doc cdxml/write cdxml/read))
        binary (fn [doc] (-> doc chemdraw/write-binary cdx/read chemdraw/read))
        legacy (-> document
                   (update-in [:objects 5] dissoc :rotation)
                   (update-in [:cdx-source :baseline :objects 5] dissoc :rotation))
        migrated (native/read (pr-str legacy))]
    (is (= 15 (:rotation caption)))
    (is (= source (cdxml/write document) (cdxml/write migrated)))
    (is (= caption (get-in migrated [:objects 5])))
    (is (< (abs (- (/ (second direction) (first direction)) (js/Math.tan (/ js/Math.PI 12)))) 1e-8))
    (is (< (v/distance [left top] [52.85 70.33]) 2))
    (is (< (v/distance [right bottom] [122.93 95.78]) 2))
    (is (= [0 5] (selection/object-hit document (v/box-center bounds) 2)))
    (is (= [2 nil] (selection/object-hit document [right top] 2)))
    (is (= #{[:objects 5]}
           (selection/lasso document (mapv #(v/translate %1 %2) corners [[-1 -1] [1 -1] [1 1] [-1 1]]))))
    (doseq [round-trip [pass-through binary]]
      (is (= ["First attachment" 15] ((juxt :text :rotation) (get-in (round-trip edited) [:objects 5]))))
      (is (= -37.5 (get-in (round-trip reversed) [:objects 5 :rotation])))
      (is (nil? (get-in (round-trip cleared) [:objects 5 :rotation]))))
    (is (= "-2457600" (get-in (find-element (parsed (cdxml/write reversed)) "t" 5) [:attrs "RotationAngle"])))))

(deftest a-browser-authored-condensed-electron-keeps-its-position-in-chemdraw
  (let [document (-> (fs/readFileSync "test/fixtures/native/expanded-positioned-doublet.cdx")
                     cdx/read chemdraw/read)
        [site] (filter :radical (vals (:nodes document)))
        [mark] (:chemical-symbols site)]
    (is (= [3 2] (mapv #(count (document %)) [:nodes :bonds])))
    (is (= [:C 2 2] ((juxt :elem :radical :hydrogen-count) site)))
    (is (= :electron (:symbol mark)))
    (is (< (v/distance [8.8 -7.2] (:offset mark)) 0.001))))

(deftest native-constructed-rings-retain-chemistry-and-coordinates
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/constructed-rings-input.cdxml" "utf8"))
        saved (fs/readFileSync "test/fixtures/native/constructed-rings.cdxml" "utf8")
        native (cdxml/read saved) root (parsed saved)]
    (is (= 15 (count (:nodes input)) (count (:nodes native))))
    (is (= 16 (count (:bonds input)) (count (:bonds native))))
    (doseq [[id node] (:nodes input)]
      (is (= (select-keys node [:elem :charge :isotope :radical :hydrogen-count])
             (select-keys (get-in native [:nodes id]) [:elem :charge :isotope :radical :hydrogen-count])))
      (is (< (v/distance (:pos node) (get-in native [:nodes id :pos])) 0.008))
      (is (nil? (get-in (find-element root "n" id) [:attrs "Warning"]))))
    (doseq [[id bond] (:bonds input)]
      (is (= (select-keys bond [:nodes :ends :order]) (select-keys (get-in native [:bonds id]) [:nodes :ends :order]))))))

(deftest caption-alignment-and-scripted-colours
  (let [runs [{:text "αβ…" :font "Arial" :face 1 :size 12 :color "#e54438"}
              {:text "−2" :font "Helvetica" :face 64 :size 10 :color "#21773f"}]
        document (assoc ethanol :objects {20 {:kind :text :pos [50 60] :text-anchor "end" :runs runs}})
        restored (cdxml/read (cdxml/write document))]
    (is (= "end" (get-in restored [:objects 20 :text-anchor])))
    (is (= runs (mapv #(select-keys % [:text :font :face :size :color]) (get-in restored [:objects 20 :runs]))))
    (let [edited (assoc-in restored [:objects 20 :text-anchor] "middle")]
      (is (= "middle" (get-in (cdxml/read (cdxml/write edited)) [:objects 20 :text-anchor]))))))

(deftest unsupported-chemistry-is-preserved-and-reported
  (doseq [order ["4" "Any"]]
    (let [original (str/replace source "B='3.0' E='4'" (str "B='3.0' E='4' Order='" order "'"))
          document (cdxml/read original)]
      (is (= original (cdxml/write document)))
      (is (thrown-with-msg? js/Error #"unsupported source chemistry" (chemistry/write-mol document)))))
  (let [document (assoc ethanol :mol-chiral 1)
        restored (cdxml/read (cdxml/write document))]
    (is (= 1 (:mol-chiral restored)))))

(deftest atomic-formula-runs-retain-native-semantics
  (let [document (assoc m/blank :nodes {1 {:pos [20 20] :elem :N :isotope 15 :charge 1}
                                       2 {:pos [50 20]}}
                        :bonds {3 {:ends [1 2] :nodes #{1 2}}})
        root (parsed (cdxml/write document))
        label (first (cdxml/children (find-element root "n" 1) "t"))
        restored (cdxml/read (cdxml/write document))]
    (is (= ["15" "NH3+"] (mapv cdxml/contents (cdxml/children label "s"))))
    (is (= ["64" "96"] (mapv #(get-in % [:attrs "face"]) (cdxml/children label "s"))))
    (is (= "Right" (get-in label [:attrs "Justification"])))
    (is (= "Right" (get-in label [:attrs "LabelJustification"])))
    (is (= "15NH3+" (get-in restored [:nodes 1 :label])))
    (is (= 64 (:face (last (get-in restored [:nodes 1 :label-runs])))))))

(deftest new-artwork-is-placed-inside-the-native-page
  (let [document (assoc ethanol :objects {20 {:kind :text :pos [-30 -40] :text "caption"}})
        placed (chemdraw/place-on-page document)
        [left top] (drawing/bounds placed)
        imported (cdxml/read source)]
    (is (<= 36 left))
    (is (<= 36 top))
    (is (= (v/displacement (get-in document [:nodes 1 :pos]) (get-in document [:nodes 3 :pos]))
           (v/displacement (get-in placed [:nodes 1 :pos]) (get-in placed [:nodes 3 :pos]))))
    (is (= (:bonds document) (:bonds placed)))
    (is (identical? imported (chemdraw/place-on-page imported)))))

(deftest oversized-artwork-keeps-its-scale-on-one-native-canvas
  (letfn [(exported-page [document]
            (first (cdxml/children (parsed (cdxml/write-for-transfer document)) "page")))
          (document-with-caption [pos]
            (assoc ethanol :objects {20 {:kind :text :pos pos :text "Control" :rotation 35}}))]
    (is (nil? (get-in (exported-page (document-with-caption [240 100])) [:attrs "DrawingSpace"])))
    (doseq [pos [[610 40] [40 790] [610 790]]]
      (let [document (document-with-caption pos)
            placed (chemdraw/place-on-page document)
            [_ _ right bottom] (drawing/bounds placed)
            width (max 523 (js/Math.ceil (+ right 36)))
            height (max 720 (js/Math.ceil (+ bottom 36)))
            attrs (:attrs (exported-page document))
            bytes (chemdraw/write-binary document)
            tree (cdx/read bytes)
            page (get-in tree (chemdraw/page-path tree))
            restored (chemdraw/read tree)]
        (is (= "poster" (attrs "DrawingSpace")))
        (is (= [width height] (mapv js/Number [(attrs "Width") (attrs "Height")])))
        (is (= (str "0 0 " width " " height) (attrs "BoundingBox")))
        (is (= [1] (chemdraw/prop page 0x811)))
        (is (= [width height] (mapv #(cdx/read-coordinate (chemdraw/prop page %)) [0x812 0x813])))
        (is (= (get-in placed [:objects 20 :pos]) (get-in restored [:objects 20 :pos])))
        (is (= (update-vals (:bonds placed) m/ends) (update-vals (:bonds restored) m/ends)))
        (is (every? #(= 1 (:order %)) (vals (:bonds restored))))))))

(deftest native-source-keeps-its-page-and-a-wide-selection-gets-a-poster
  (let [source (str "<CDXML><page id='1' BoundingBox='0 0 523 770' WidthPages='1' HeightPages='1'>"
                    "<t id='2' p='40 50'><s>Starting caption</s></t>"
                    "<t id='3' p='620 50'><s>Wide caption</s></t></page></CDXML>")
        document (cdxml/read source)
        original (cdxml/write-for-transfer document)
        in-page-edit (assoc-in document [:objects 2 :text] "Edited caption")
        selection (m/selected-document document #{[:objects 3]})
        selected (parsed (cdxml/write-for-transfer selection))
        page (first (cdxml/children selected "page"))
        poster (str/replace source "WidthPages='1' HeightPages='1'"
                             "DrawingSpace='Poster' Width='523' Height='770' PageOverlap='0'")]
    (is (= source original))
    (is (= "0 0 523 770" (get-in (first (cdxml/children (parsed (cdxml/write-for-transfer in-page-edit)) "page"))
                                      [:attrs "BoundingBox"])))
    (is (= "poster" (get-in page [:attrs "DrawingSpace"])))
    (is (nil? (get-in page [:attrs "WidthPages"])))
    (is (= 1 (count (cdxml/children page "t"))))
    (is (= "Wide caption" (cdxml/contents (first (cdxml/children (first (cdxml/children page "t")) "s")))))
    (let [tree (get-in (cdxml/read poster) [:cdx-source :tree])
          native (get-in tree (chemdraw/page-path tree))]
      (is (= [1] (chemdraw/prop native 0x811)))
      (is (= [523 770 0] (mapv #(cdx/read-coordinate (chemdraw/prop native %)) [0x812 0x813 0x814]))))))

(deftest edited-native-document-bounds-include-new-artwork
  (let [source (str "<CDXML BoundingBox='10 15 95 95'><page id='1' BoundingBox='0 0 523 770' WidthPages='1' HeightPages='1'>"
                    "<t id='2' p='40 50'><s>Old label</s></t></page></CDXML>")
        original (cdxml/read source)
        edited (assoc-in original [:objects 7] {:kind :text :pos [130 170] :rotation 18 :text "New label"})
        tree (parsed (cdxml/write-for-transfer edited))
        box (fn [node] (mapv js/Number (str/split (get-in node [:attrs "BoundingBox"]) #"\s+")))
        [left top right bottom] (box tree)
        [_ _ ink-right ink-bottom] (drawing/bounds edited)
        native (cdx/read (chemdraw/write-binary edited))]
    (is (= source (cdxml/write-for-transfer original)))
    (is (= [10 15] [left top]))
    (is (<= ink-right right (+ ink-right (/ 1 65536))))
    (is (<= ink-bottom bottom (+ ink-bottom (/ 1 65536))))
    (is (= [0 0 523 770] (box (first (cdxml/children tree "page")))))
    (is (= [left top right bottom]
           (into [] cat (map (comp cdx/read-point vec) (partition 8 (chemdraw/prop native 0x204))))))))

(deftest edited-native-sheet-grid-grows-only-on-the-crossed-axes
  (let [original (str "<CDXML><page id='1' BoundingBox='0 0 1046 1540' WidthPages='2' HeightPages='2'"
                      " Header='Header' Footer='Footer' PrintTrimMarks='yes'><t id='2' p='67 69'>"
                      "<s>Original artwork</s></t></page></CDXML>")
        document (cdxml/read original)
        save-page (fn [doc] (:attrs (first (cdxml/children (parsed (cdxml/write-for-transfer doc)) "page"))))
        add-caption (fn [pos] (assoc-in document [:objects 3] {:kind :text :pos pos :text "New material"}))]
    (is (= original (cdxml/write-for-transfer document)))
    (doseq [[pos extent columns rows] [[[600 1700] "0 0 1046 2310" "2" "3"]
                                       [[1110 600] "0 0 1569 1540" "3" "2"]
                                       [[1110 1700] "0 0 1569 2310" "3" "3"]]]
      (let [page (save-page (add-caption pos))]
        (is (= extent (page "BoundingBox")))
        (is (= [columns rows] (mapv page ["WidthPages" "HeightPages"])))
        (is (= ["Header" "Footer" "yes"] (mapv page ["Header" "Footer" "PrintTrimMarks"])))
        (is (nil? (page "DrawingSpace")))))
    (let [tiny (cdxml/read (str/replace original "0 0 1046 1540" "0 0 0.05 0.05"))
          too-many-sheets (assoc-in tiny [:objects 3] {:kind :text :pos [2000 100] :text "New material"})]
      (is (thrown-with-msg? js/Error #"page count range" (cdxml/write-for-transfer too-many-sheets))))))

(deftest a-growing-native-poster-keeps-its-original-width-and-tiling
  (let [source (str "<CDXML><page id='1' BoundingBox='0 0 540 680' DrawingSpace='Poster'"
                    " Width='540' Height='680' PageOverlap='20'><t id='2' p='500 90'>"
                    "<s>Source</s></t></page></CDXML>")
        document (cdxml/read source)
        edited (-> document (assoc-in [:objects 2 :text] "In")
                   (assoc-in [:objects 3] {:kind :text :pos [150 755] :rotation 18 :text "New row"}))
        [_ _ _ ink-bottom] (drawing/bounds edited)
        height (js/Math.ceil (+ ink-bottom 36))
        page (:attrs (first (cdxml/children (parsed (cdxml/write-for-transfer edited)) "page")))]
    (is (= source (cdxml/write-for-transfer document)))
    (is (= ["Poster" "540" (str height) "20"] (mapv page ["DrawingSpace" "Width" "Height" "PageOverlap"])))
    (is (= (str "0 0 540 " height) (page "BoundingBox")))))

(deftest extending-before-a-native-page-translates-its-source-artwork-and-tags
  (let [source (fs/readFileSync "test/fixtures/transfer/typed-object-tags.cdxml" "utf8")
        document (cdxml/read source)
        edited (assoc-in document [:objects 30] {:kind :text :pos [-40 -65] :text "New material"})
        exported (cdxml/write-for-transfer edited)
        root (parsed exported)
        page (first (cdxml/children root "page"))
        node (find-element root "n" 3)
        [page-tag relative-tag] (take 2 (cdxml/children node "objecttag"))
        restored (cdxml/read exported)
        binary (chemdraw/read (cdx/read (chemdraw/write-binary edited)))]
    (is (= source (cdxml/write-for-transfer document)))
    (is (= ["0 0 1224 1584" "2" "2"] (mapv (:attrs page) ["BoundingBox" "WidthPages" "HeightPages"])))
    (is (= "697 882" (get-in page-tag [:attrs "PositioningOffset"])
           (get-in (first (cdxml/children page-tag "t")) [:attrs "p"])))
    (is (= "3 8" (get-in relative-tag [:attrs "PositioningOffset"])))
    (doseq [result [restored binary]]
      (is (= [572 727] (get-in result [:objects 30 :pos])))
      (is (= (update-vals (:bonds edited) m/ends) (update-vals (:bonds result) m/ends)))
      (is (= [612 792] (v/displacement (get-in edited [:nodes 3 :pos]) (get-in result [:nodes 3 :pos])))))
    (is (some #{chemdraw/page-origin-notice} (cdxml/export-warnings edited)))
    (is (some #{chemdraw/page-origin-notice} (chemdraw/export-warnings edited)))
    (is (= [-40 -65] (get-in edited [:objects 30 :pos])))
    (let [both-edges (assoc-in edited [:objects 31] {:kind :text :pos [650 850] :text "New last page"})
          page (first (cdxml/children (parsed (cdxml/write-for-transfer both-edges)) "page"))]
      (is (= ["0 0 1836 2376" "3" "3"] (mapv (:attrs page) ["BoundingBox" "WidthPages" "HeightPages"]))))))

(deftest extending-before-a-poster-keeps-its-scale-and-overlap
  (let [source (str "<CDXML><page id='1' BoundingBox='0 0 540 680' DrawingSpace='Poster'"
                    " Width='540' Height='680' PageOverlap='20'>"
                    "<t id='2' p='200 150'><s>Existing text</s></t></page></CDXML>")
        document (cdxml/read source)
        edited (assoc-in document [:objects 3] {:kind :text :pos [-90 80] :text "New material"})
        left (first (drawing/bounds edited))
        delta (js/Math.ceil (- 36 left))
        source (cdxml/write-for-transfer edited)
        restored (cdxml/read source)
        page (:attrs (first (cdxml/children (parsed source) "page")))]
    (is (= ["Poster" (str (+ 540 delta)) "680" "20"] (mapv page ["DrawingSpace" "Width" "Height" "PageOverlap"])))
    (is (= [(+ 200 delta) 150] (get-in restored [:objects 2 :pos])))
    (is (= [(- delta 90) 80] (get-in restored [:objects 3 :pos])))))

(deftest typed-properties-and-invalid-input
  (doseq [[name input expected] [["p" "-1.25 2e1" "-1.25 20"]
                               ["Head3D" "1 2 3" "1 2 3"]
                               ["BoundingBox" "-2 -3 10 20" "-2 -3 10 20"]
                               ["LineStarts" "2 3" "2 3"]
                               ["AngularSize" "-80" "-80"]
                               ["Charge" "-2.0" "-2"]]]
    (let [entry (get schema/by-name name)]
      (is (= expected (schema/decode entry (schema/encode entry input) 65001)))))
  (doseq [[name value] [["p" "1"] ["p" "1 NaN"] ["Head3D" "1 2"] ["BoundingBox" "1 2 3"]
                       ["Charge" "128"] ["Element" "1.5"] ["B" "-1"] ["BondLength" "40000"]
                       ["Visible" "maybe"] ["LineHeight" "bad"] ["CurvePoints" "1 2 3"] ["MacPrintInfo" "0z"]]]
    (is (thrown? js/Error (schema/encode (get schema/by-name name) value)) (str name ": " value)))
  (is (thrown? js/Error (cdxml/read "<svg/>")))
  (is (thrown? js/Error (cdxml/read "<!DOCTYPE CDXML [<!ENTITY x 'text'>]><CDXML/>"))))

(deftest local-full-reference
  (when-let [path (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (let [original (fs/readFileSync path "utf8") document (cdxml/read original)
          id (first (sort (keys (:nodes document))))
          moved (m/transform-selection document #{[:nodes id]} #(v/translate % [5 2]))
          result (cdxml/write moved) restored (cdxml/read result)
          cleared (cdxml/write (m/delete-selection document #{[:objects 192]}))
          steps (fn [text] (into {} (keep (fn [{:keys [name attrs]}]
                                          (when (= "step" name) [(get attrs "id") attrs])))
                                 (tree-seq #(seq (:children %)) :children (parsed text))))
          counts #(frequencies (keep :name (tree-seq (comp seq :children) :children %)))
          original-tree (parsed original)
          moved-tree (parsed result)
          condition-tags (fn [name id]
                           (into #{} (comp (filter #(= "objecttag" (:name %))) (map #(get-in % [:attrs "Name"])))
                                 (:children (find-element moved-tree name id))))
          condition-tree (find-element original-tree "t" 192)]
      (is (= original (cdxml/write document)))
      (is (= 512 (count (:nodes document))))
      (is (= 519 (count (:bonds document))))
      (is (= 17 (count (:objects document))))
      (is (= (update (counts original-tree) "objecttag" (fnil + 0) 2) (counts moved-tree)))
      (is (= #{"/molsketch/reaction-condition/5874/d/0/42050/15600"} (condition-tags "t" 192)))
      (is (= #{"/molsketch/reaction-condition/5874/a/43950/14700/40300/14700"} (condition-tags "arrow" 5861)))
      (is (= (merge-with - (counts original-tree) (counts condition-tree)) (counts (parsed cleared))))
      (is (= (update (steps original) "5874" dissoc "ReactionStepObjectsBelowArrow")
             (update (steps cleared) "5874" dissoc "ReactionStepObjectsBelowArrow")))
      (is (empty? (get-in (cdxml/read cleared) [:schemes 5873 0 :below])))
      (is (= (get-in moved [:nodes id :pos]) (get-in restored [:nodes id :pos])))
      (is (= (get-in document [:objects 192 :text]) (get-in restored [:objects 192 :text]))))))
