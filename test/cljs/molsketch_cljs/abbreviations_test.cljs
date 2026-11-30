(ns molsketch-cljs.abbreviations-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.formula-text :as formula-text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn collapsed [label]
  (-> m/blank
      (assoc :nodes {1 {:pos [10 24] :elem :C}
                     2 {:pos [10 10] :elem :N}
                     3 {:pos [10 -4] :elem :C}})
      (m/connect 1 2)
      (m/connect 2 3)
      (update-in [:nodes 3] atoms/update-node (atoms/parse-label label))))

(deftest expand-a-selected-label-with-one-undo-step
  (let [original (collapsed "Boc")
        edited (-> (editor/create original) (assoc :selection #{[:nodes 3]}) editor/expand-abbreviations)
        result (editor/document edited)]
    (is (= 9 (count (:nodes result))))
    (is (= 8 (count (:bonds result))))
    (is (= [10 -4] (get-in result [:nodes 3 :pos])))
    (is (= #{2 6 7} (m/neighbours result 3)))
    (is (> 1e-8 (abs (- (get-in original [:style :bond-length])
                         (v/distance [10 -4] (get-in result [:nodes 6 :pos]))))))
    (is (every? (fn [[_ node]] (not (:abbreviation node))) (:nodes result)))
    (is (= original (editor/document (editor/undo edited))))
    (is (= result (editor/document (editor/redo (editor/undo edited)))))))

(deftest invalid-attachment-does-not-silently-export-or-edit
  (let [valid (collapsed "Ph")
        original (assoc-in valid [:bonds 5 :order] 2)
        edited (-> (editor/create original) (assoc :selection #{[:nodes 3]}) editor/expand-abbreviations)]
    (is (= original (editor/document edited)))
    (is (empty? (get-in edited [:history :past])))
    (is (thrown-with-msg? js/Error #"single attachment" (chemistry/write-mol original)))
    (is (thrown-with-msg? js/Error #"single attachment" (cdxml/write original)))
    (is (thrown-with-msg? js/Error #"Expand these labels" (chemistry/write-mol (collapsed "R1"))))
    (let [[document id] (m/add-atom valid [0 -10])]
      (is (thrown-with-msg? js/Error #"another attachment bond" (m/connect document 3 id))))
    (is (thrown-with-msg? js/Error #"change this attachment bond type" (m/edit-bond valid 5 {:order 2})))))

(deftest terminal-formulas-have-real-chemistry-through-editable-formats
  (async done
    (let [scaffold (-> m/blank
                       (assoc :nodes {1 {:pos [54 75]} 2 {:pos [68.4 75]}})
                       (m/connect 1 2))
          formulas [["CN" "CC#N"] ["NC" "C[N+]#[C-]"] ["NO₂" "C[N+](=O)[O-]"] ["N₃" "CN=[N+]=[N-]"]
                    ["NCO" "CN=C=O"] ["NCS" "CN=C=S"] ["OCN" "COC#N"] ["SCN" "CSC#N"]
                    ["CF₃" "CC(F)(F)F"] ["CCl3" "CC(Cl)(Cl)Cl"] ["CHO" "CC=O"]
                    ["COMe" "CC(C)=O"] ["COCH3" "CC(C)=O"] ["CONH₂" "CC(N)=O"]
                    ["CON(CH₃)₂" "CC(=O)N(C)C"] ["CO₂(CH₂)₃CH₃" "CC(=O)OCCCC"]
                    ["SO₂N(Me)₂" "CS(=O)(=O)N(C)C"] ["CO(CH₂)₃CH₃" "CC(=O)CCCC"]
                    ["O(CH₂)₂CON(Me)₂" "COCCC(=O)N(C)C"] ["COOH" "CC(=O)O"]
                    ["Cbz" "CC(=O)OCc1ccccc1"] ["CO₂Et" "CC(=O)OCC"] ["SO₂Me" "CS(C)(=O)=O"]
                    ["SO2CH3" "CS(C)(=O)=O"] ["SO₂NH₂" "CS(N)(=O)=O"] ["SO3H" "CS(=O)(=O)O"]
                    ["NHBoc" "CNC(=O)OC(C)(C)C"] ["NHCbz" "CNC(=O)OCc1ccccc1"]
                    ["NHFmoc" "CNC(=O)OCC1c2ccccc2-c2ccccc21"] ["NHAlloc" "CNC(=O)OCC=C"]
                    ["OTBS" "CO[Si](C)(C)C(C)(C)C"] ["OTBDMS" "CO[Si](C)(C)C(C)(C)C"]
                    ["OTIPS" "CO[Si](C(C)C)(C(C)C)C(C)C"] ["OTMS" "CO[Si](C)(C)C"]
                    ["OAc" "COC(C)=O"] ["OBz" "COC(=O)c1ccccc1"] ["OBn" "COCc1ccccc1"]
                    ["OMs" "COS(C)(=O)=O"] ["OTs" "COS(=O)(=O)c1ccc(C)cc1"]
                    ["OTf" "COS(=O)(=O)C(F)(F)F"] ["Bpin" "CB1OC(C)(C)C(C)(C)O1"]]]
      (-> (js/Promise.all
           (into-array
            (for [[label smiles] formulas
                  :let [document (-> scaffold (update-in [:nodes 2] atoms/update-node (atoms/parse-label label)))
                        editable [(svg/read (svg/write document))
                                  (cdxml/read (cdxml/write document))
                                  (chemdraw/read (cdx/read (chemdraw/write-binary document)))]
                        expanded (abbreviations/expand document 2)]]
              (do
                (is (> (count (:nodes expanded)) (count (:nodes document))) label)
                (doseq [reopened editable]
                  (is (= (count (:nodes expanded)) (count (:nodes (abbreviations/expand reopened 2)))) label))
                (when (= label "N₃")
                  (doseq [bond (filter #(= 2 (:order %)) (vals (:bonds expanded)))]
                    (let [[a b] (m/ends bond)]
                      (is (> (apply v/distance (drawing/visible-bond-axis expanded a b)) 5.4)))))
                (-> (js/Promise.all
                     (into-array (concat [(chemistry/with-molecule smiles chemistry/smiles-of)]
                                         (map chemistry/write-smiles (concat [document expanded] editable)))))
                    (.then (fn [results] (is (apply = results) (str label ": " (str/join ", " results))))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest oxo-prefixes-require-a-complete-valence-valid-ligand
  (doseq [label ["CO2" "SO2" "CO2(CH2)3" "CON(CH3)3" "SO2C(Me)4" "CO2(CH2)63CH3"]]
    (is (not (abbreviations/known-label? label)) label)
    (is (nil? (abbreviations/group label)) label)))

(deftest prefixed-abbreviations-face-their-attachment
  (doseq [[input forward backwards root] [["BocHN" "NHBoc" "BocHN" :N]
                                         ["OTBS" "OTBS" "TBSO" :O]
                                         ["TsO" "OTs" "TsO" :O]
                                         ["TBDMS" "TBDMS" "TBDMS" :Si]]]
    (let [node (atoms/update-node {:pos [50 50]} (atoms/parse-label input))
          {:keys [nodes attachment]} (:abbreviation node)
          drawing (fn [x] (m/connect (assoc m/blank :nodes {1 {:pos [x 50]} 2 node}) 1 2))
          text #(apply str (map :text (:runs (drawing/label-layout % 2))))]
      (is (= forward (:label node) (text (drawing 35))))
      (is (= backwards (text (drawing 65))))
      (is (= root (get-in nodes [attachment :elem]))))))

(deftest large-abbreviations-have-clear-expanded-geometry
  (doseq [label ["NHFmoc" "NHAlloc" "OTBS" "OTIPS" "OTs" "OTf" "Bpin"]
          :let [{:keys [nodes bonds]} (abbreviations/standard label)
                nodes (vec (map second (sort-by key nodes)))]]
    (doseq [[_ {:keys [ends]}] bonds]
      (is (< (abs (- 1 (apply v/distance (map #(-> nodes (nth (dec %)) :pos) ends)))) 1e-8) label))
    (doseq [i (range (count nodes)), j (range i)]
      (is (> (v/distance (:pos (nodes i)) (:pos (nodes j))) 0.6) label))))

(deftest counted-linkers-bind-two-ordered-plain-bonds
  (let [base (-> (assoc m/blank :nodes {1 {:pos [25 70]} 2 {:pos [68 78]} 3 {:pos [112 70]}})
                 (m/connect 2 3)
                 (m/connect 1 2))
        properties (atoms/parse-label "O(CH₂)₂NH")
        edit (fn [document] (editor/edit-atom-label document 2 (atoms/update-node (get-in document [:nodes 2]) properties) properties))
        result (edit base)
        {:keys [nodes bonds ports]} (get-in result [:nodes 2 :abbreviation])
        expanded (abbreviations/expand result 2)
        reflected (arrange/reflect result (m/all-items result) :x)
        expanded-reflection (abbreviations/expand reflected 2)
        origin-x (+ (first (get-in result [:nodes 2 :pos])) (first (get-in reflected [:nodes 2 :pos])))
        text #(str/join (map :text (drawing/atom-runs % 2)))]
    (is (= [:O :C :C :N] (mapv (comp :elem val) (sort-by key nodes))))
    (is (= 3 (count bonds)))
    (is (= [1 4] (mapv :atom ports)))
    (is (= [1 0] (mapv #(m/bond-port (get-in result [:bonds %]) 2) [4 5])))
    (is (= #{1} (set (filter #{1 3} (m/neighbours expanded 2)))))
    (is (= (select-keys (:nodes base) [1 3]) (select-keys (:nodes expanded) [1 3])))
    (is (= "O(CH2)2NH" (text result)))
    (is (= "HN(CH2)2O" (text reflected)))
    (is (every? (fn [[id {[x y] :pos}]]
                  (< (v/distance [(- origin-x x) y] (get-in expanded-reflection [:nodes id :pos])) 1e-6))
                (:nodes expanded)))
    (is (= "HN(CH2)2O" (text (cdxml/read (cdxml/write reflected)))))
    (is (thrown-with-msg? js/Error #"two plain single attachment bonds"
          (edit (assoc-in base [:bonds 4 :order] 2))))
    (is (thrown-with-msg? js/Error #"Keep atoms with maps"
          (edit (assoc-in base [:nodes 2 :stereo-group] [:absolute]))))))

(deftest typed-oxo-linkers-preserve-their-port-order-and-composition
  (async done
    (let [base (-> (assoc m/blank :nodes {1 {:pos [25 65]} 2 {:pos [65 73]} 3 {:pos [105 65]}
                                         4 {:pos [118 72]}})
                   (m/connect 2 3)
                   (m/connect 1 2)
                   (m/connect 3 4))
          cases [["CONH" "HNOC" "CCNC(C)=O" [1 0]]
                 ["CO₂" "O2C" "CCOC(C)=O" [1 0]]
                 ["COO" "OOC" "CCOC(C)=O" [1 0]]
                 ["OCONH" "HNOCO" "CCNC(=O)OC" [0 1 0]]
                 ["NHCONH" "NHCONH" "CCNC(=O)NC" [0 1 0]]
                 ["SO₂NH" "HNO2S" "CCNS(C)(=O)=O" [2 0]]]
          type-label (fn [text]
                       (let [properties (atoms/parse-label text)
                             node (atoms/update-node (get-in base [:nodes 2]) properties)]
                         (editor/edit-atom-label base 2 node properties)))
          shown #(str/join (map :text (drawing/atom-runs % 2)))]
      (-> (js/Promise.all
           (into-array
            (for [[text reversed expected oxos] cases
                  :let [document (type-label text)
                        result (abbreviations/formula-linker document 2)
                        reflected (arrange/reflect document (m/all-items document) :x)
                        expanded (abbreviations/expand document 2)
                        xml (cdxml/read (cdxml/write document))]]
              (do
                (is (= oxos (:oxos result)) text)
                (is (= reversed (shown reflected)) text)
                (is (= (:label result) (:label (abbreviations/formula-linker xml 2))) text)
                (is (= (select-keys (:nodes base) [1 3 4]) (select-keys (:nodes expanded) [1 3 4])) text)
                (-> (js/Promise.all (into-array (map chemistry/write-smiles [document expanded reflected xml])))
                    (.then (fn [values] (is (= (repeat 4 expected) (array-seq values)) text))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest replace-counted-linker-from-a-native-resave
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/native/typed-counted-linker.cdxml" "utf8"))
        edit #(editor/replace-group source 2 {:label %})
        original "O[CH2]2NH"
        group (get-in source [:nodes 2 :abbreviation])
        reformatted (edit "O(CH₂)₂NH")
        longer (edit "O[CH₂]₃NH")
        expanded (abbreviations/expand longer 2)
        hidden-atom (get-in group [:ports 0 :atom])]
    (is (= original (:label (abbreviations/formula-linker source 2))))
    (is (= group (get-in reformatted [:nodes 2 :abbreviation])))
    (is (= :below (get-in longer [:nodes 2 :label-alignment])))
    (is (= [:O :C :C :C :N] (:elements (abbreviations/formula-linker longer 2))))
    (is (= 7 (count (:bonds expanded))))
    (is (= (dissoc (:nodes source) 2) (select-keys (:nodes expanded) [1 4 6])))
    (is (= (:bonds source) (:bonds longer)))
    (is (thrown-with-msg? js/Error #"Enter a linker formula" (edit "O[CH2]NH")))
    (doseq [decorated [(assoc-in source [:nodes 2 :abbreviation :nodes hidden-atom :isotope] 18)
                       (assoc-in source [:nodes 2 :abbreviation :nodes hidden-atom :hydrogen-count] 1)
                       (assoc-in source [:nodes 2 :label] "O[CH2]3NH")]]
      (is (nil? (abbreviations/formula-linker decorated 2))))))

(deftest native-counted-linker-preserves-chemistry-when-chemdraw-reflows-its-text
  (async done
    (let [open #(cdxml/read (fs/readFileSync % "utf8"))
          authored (open "test/fixtures/transfer/typed-counted-linker.cdxml")
          resaved (open "test/fixtures/native/typed-counted-linker.cdxml")
          label (get-in resaved [:nodes 2])
          hidden (:nodes (:abbreviation label))
          ports (get-in label [:abbreviation :ports])]
      (is (= "O[CH2]2NH" (:label label)))
      (is (= :below (:label-alignment label)))
      (is (= [:O :N] (mapv #(get-in hidden [(:atom %) :elem]) ports)))
      (is (every? #(< (v/distance (get-in authored [:nodes % :pos]) (get-in resaved [:nodes % :pos])) 0.006)
                  (keys (:nodes authored))))
      (is (some #(str/includes? % "stack their text") (cdxml/export-warnings authored)))
      (-> (js/Promise.all #js [(chemistry/write-smiles authored) (chemistry/write-smiles resaved)])
          (.then #(is (= ["CCNCCOC" "CCNCCOC"] (vec (array-seq %)))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest native-resaves-restore-centred-labels-with-matching-ordered-attachments
  (let [fixture #(str "test/fixtures/native/centred-" %)
        xml (fs/readFileSync (fixture "counted-linker.cdxml") "utf8")
        tree (cdx/read (fs/readFileSync (fixture "counted-linker.cdx")))
        binary (chemdraw/read tree)
        document (cdxml/read xml)
        custom (cdxml/read (fs/readFileSync (fixture "custom-linker.cdxml") "utf8"))
        with-size (cdxml/read (str/replace xml #"size=\"10\"( color=\"0\" face=\"96\">HN\[CH2\]3O)" "size=\"12\"$1"))
        renamed (cdxml/read (str/replace xml "HN[CH2]3O" "Spacer"))
        moved (assoc-in tree (conj (get-in binary [:nodes 1 :cdx-path]) :properties 0x200)
                        (cdx/point (v/translate (get-in binary [:nodes 1 :pos]) [1 -1])))
        swapped (update-in tree (conj (get-in binary [:nodes 2 :cdx-path]) :properties 0x431)
                           #(vec (mapcat identity (reverse (partition 4 %)))))
        translated (reduce (fn [tree [_ {:keys [pos cdx-path]}]]
                             (assoc-in tree (conj cdx-path :properties 0x200) (cdx/point (v/translate pos [36 -12]))))
                           tree (:nodes binary))
        centred? (fn [document id]
                   (let [{:keys [box alignment]} (drawing/label-layout document id)
                         [[left _] [right _]] box]
                     (and (= :center alignment)
                          (< (abs (- (* 0.5 (+ left right)) (get-in document [:nodes id :pos 0]))) 0.001))))]
    (is (str/includes? xml "LabelAlignment=\"Below\""))
    (doseq [doc [binary document with-size (chemdraw/read translated)]]
      (is (centred? doc 2)))
    (is (centred? custom 4))
    (is (every? #(= 12 (:size %)) (drawing/atom-runs with-size 2)))
    (doseq [doc [renamed (chemdraw/read moved) (chemdraw/read swapped)]]
      (is (= :below (:alignment (drawing/label-layout doc 2)))))
    (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/typed-counted-linker-reflected.cdxml" "utf8"))
          edited (editor/replace-group source 2 {:label "HN[CH2]3O"})
          output (cdxml/write edited)]
      (is (str/includes? output "/molsketch/centred-abbreviation/"))
      (is (centred? (cdxml/read output) 2))
      (is (some #(str/includes? % "restores saved centring") (cdxml/export-warnings edited))))))

(deftest condensed-chains-specify-their-bond-path-and-repeat-direction
  (doseq [[input forward backwards elements]
          [["O(CH₂)₃OH" "O(CH2)3OH" "HO(H2C)3O" [:O :C :C :C :O]]
           ["O[CH2CH2O]2Me" "O[CH2CH2O]2Me" "Me[OH2CH2C]2O" [:O :C :C :O :C :C :O :C]]
           ["CH2N3" "CH2N3" "N3H2C" [:C :N :N :N]]
           ["NH(CH2)2CO2Me" "NH(CH2)2CO2Me" "MeO2C(H2C)2HN" [:N :C :C :C :O :O :C]]]]
    (let [node (atoms/update-node {:pos [50 50]} (atoms/parse-label input))
          {:keys [nodes bonds]} (:abbreviation node)
          graph (fn [x] (m/connect (assoc m/blank :nodes {1 {:pos [x 50]} 2 node}) 1 2))
          text (fn [doc] (str/join (map :text (:runs (drawing/label-layout doc 2)))))
          native (cdxml/read (cdxml/write (graph 65)))]
      (is (= forward (:label node) (text (graph 35))) input)
      (is (= backwards (text (graph 65)) (text native)) input)
      (is (= elements (mapv (comp :elem val) (sort-by key nodes))) input)
      (is (= (dec (count elements)) (count bonds)) input)
      (is (= (:abbreviation node) (:abbreviation (formula-text/interpreted-label input))) input)))
  (doseq [input ["C6H12O" "O(CH2)0OH" "O(CH2)200OH" "O(CH2)64OH" "O(CH2]3OH" "O(CH2)nOH" "O(CH2)3"]]
    (is (= input (:label (atoms/parse-label input))))
    (is (nil? (:abbreviation (atoms/update-node {} (atoms/parse-label input)))) input)
    (is (nil? (formula-text/interpreted-label input)) input)))

(deftest branched-formulas-expand-and-face-the-attachment
  (doseq [[input forward backwards elements orders]
          [["CH(CH₃)₂" "CH(CH3)2" "(H3C)2HC" [:C :C :C] [1 1]]
           ["C(CH3)3" "C(CH3)3" "(H3C)3C" [:C :C :C :C] [1 1 1]]
           ["N(Me)2" "N(Me)2" "(Me)2N" [:N :C :C] [1 1]]
           ["CH(OMe)2" "CH(OMe)2" "(MeO)2HC" [:C :O :C :O :C] [1 1 1 1]]
           ["CH(CH3)CH2OH" "CH(CH3)CH2OH" "HOH2C(H3C)HC" [:C :C :C :O] [1 1 1]]
           ["CH2C(=O)OEt" "CH2C(=O)OEt" "EtO(O=)CH2C" [:C :C :O :O :C :C] [1 2 1 1 1]]
           ["P(=O)(OEt)2" "P(=O)(OEt)2" "(EtO)2(O=)P" [:P :O :O :C :C :O :C :C] [2 1 1 1 1 1 1]]
           ["CH(CH(CH3)2)OH" "CH(CH(CH3)2)OH" "HO((H3C)2HC)HC" [:C :C :C :C :O] [1 1 1 1]]]]
    (let [node (atoms/update-node {:pos [50 50]} (atoms/parse-label input))
          {:keys [nodes bonds]} (:abbreviation node)
          graph (fn [x] (m/connect (assoc m/blank :nodes {1 {:pos [x 50]} 2 node}) 1 2))
          visible (fn [doc] (str/join (map :text (:runs (drawing/label-layout doc 2)))))
          native (cdxml/read (cdxml/write (graph 65)))
          expanded (abbreviations/expand native 2)]
      (is (= forward (:label node) (visible (graph 35))) input)
      (is (= backwards (visible (graph 65)) (visible native)) input)
      (is (= elements (mapv (comp :elem val) (sort-by key nodes))) input)
      (is (= orders (mapv (comp :order val) (sort-by key bonds))) input)
      (is (= (inc (count elements)) (count (:nodes expanded))) input)
      (is (= (:abbreviation node) (:abbreviation (formula-text/interpreted-label input))) input)))
  (doseq [input ["CH(CH3)3" "C(CH3)2" "CH(CH3)0" "CH(CH3)20" "CH(CH3)" "CH(CH3)("
                 "CH(CH3]2" "P(=O)(OEt)3" "C(=OH)Me" "CH(BF4-)2"]]
    (is (nil? (abbreviations/group input)) input)
    (is (nil? (formula-text/interpreted-label input)) input)))

(defn- check-native-formula-runs [document name]
  (let [tags (fn [node tag]
               (let [matches (.getElementsByTagName node tag)]
                 (map #(.item matches %) (range (.-length matches)))))
        run (fn [glyph]
              [(.-textContent glyph) (js/Number (.getAttribute glyph "font-size"))
               (js/Number (.getAttribute glyph "x"))
               (js/Number (.getAttribute glyph "y"))])
        native-run (fn [glyph]
                     (let [[a _ _ _ x y] (re-seq #"-?\d+(?:\.\d+)?" (.getAttribute glyph "transform"))
                           [_ size] (re-find #"([\d.]+)px" (.getAttribute glyph "style"))]
                       [(str/trim (.-textContent glyph)) (* (js/Number a) (js/Number size)) (js/Number x) (js/Number y)]))
        art (tags (xml/parse (svg/write document)) "text")
        reference (xml/parse (fs/readFileSync (str "test/fixtures/native/" name ".svg") "utf8"))
        native (->> (tags reference "text") (map native-run)
                    ;; These fixture rows are over 75 pt apart, with a 2.3 pt script offset.
                    (partition-by #(js/Math.floor (/ (peek %) 40))))]
    (is (= (count art) (count native)) name)
    (doseq [[label expected] (map vector art native)
            :let [actual (mapv run (tags label "tspan"))
                  offsets (fn [runs] (map #(v/displacement (subvec (first runs) 2) (subvec % 2)) runs))]]
      (is (= (mapv #(subvec % 0 2) expected) (mapv #(subvec % 0 2) actual)) name)
      (is (every? #(< % 0.001) (map v/distance (offsets expected) (offsets actual))) name))))

(deftest native-condensed-formula-renders-match-both-directions
  (let [read-formulas #(cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" % ".cdxml") "utf8"))
        branched (read-formulas "branched-formulas")]
    (doseq [name ["branched-formulas" "condensed-chains" "condensed-acyl-labels"]]
      (check-native-formula-runs (read-formulas name) name))
    (check-native-formula-runs (arrange/reflect branched (m/all-items branched) :x) "branched-formulas-reflected")))

(deftest conventional-acyl-labels-expand-after-native-resave
  (async done
    (let [path "test/fixtures/native/condensed-acyl-labels"
          native [(-> (fs/readFileSync (str path ".cdx")) cdx/read chemdraw/read)
                  (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))]
          expanded (abbreviations/expand-all (second native))
          native-expansion (cdxml/read (fs/readFileSync "test/fixtures/native/condensed-acyl-expanded.cdxml" "utf8"))
          native-nodes (vals (:nodes native-expansion))
          expanded-nodes (vals (:nodes expanded))
          centre #(abbreviations/center (mapv :pos %))
          offset (v/displacement (centre expanded-nodes) (centre native-nodes))
          sites (group-by #(get % :elem :C) native-nodes)
          expected "CCCCOC(=O)c1ccccc1.CN(C)C(=O)c1ccccc1.CN(C)S(=O)(=O)c1ccccc1"]
      (doseq [document native]
        (is (= #{"CON(CH3)2" "CO2(CH2)3CH3" "SO2N(Me)2"}
               (into #{} (keep #(when (:abbreviation %) (:label %))) (vals (:nodes document)))))
        (is (= 21 (count (:bonds document))))
        (is (= 36 (count (:bonds (abbreviations/expand-all document))))))
      (is (= 36 (count native-nodes) (count (:bonds native-expansion))))
      (is (not-any? :abbreviation native-nodes))
      (doseq [{:keys [elem pos] :or {elem :C}} expanded-nodes]
        (is (some #(< (v/distance (:pos %) (v/translate pos offset)) 0.001) (sites elem))))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles (conj native native-expansion))))
          (.then (fn [identities] (is (= (repeat 3 expected) (vec identities))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-expansion-keeps-the-authored-protecting-groups-in-place
  (let [read-fixture #(cdxml/read (fs/readFileSync (str "test/fixtures/" %) "utf8"))
        authored (abbreviations/expand-all (read-fixture "transfer/protecting-group-labels.cdxml"))
        native (read-fixture "native/protecting-groups-expanded.cdxml")
        nodes #(vals (:nodes %))
        centre #(abbreviations/center (mapv :pos (nodes %)))
        translation (v/displacement (centre authored) (centre native))
        by-element (group-by :elem (nodes native))]
    (is (= 60 (count (nodes authored)) (count (nodes native))))
    (is (= 62 (count (:bonds authored)) (count (:bonds native))))
    (is (= (frequencies (map :elem (nodes authored))) (frequencies (map :elem (nodes native)))))
    (doseq [{:keys [elem pos]} (nodes authored)]
      (is (some #(< (v/distance (:pos %) (v/translate pos translation)) 0.012) (by-element elem))))))

(deftest replace-a-native-abbreviation-with-the-same-name
  (let [original (-> (collapsed "Et")
                     (assoc-in [:nodes 3 :label] "CN")
                     (assoc-in [:nodes 3 :label-runs] [{:text "CN" :face 1 :font "Arial" :size 14}])
                     cdxml/write cdxml/read)
        editing (-> (editor/create original)
                    (editor/begin-group-replacement 3)
                    (editor/change-atom-field :label "CN"))
        applied (editor/apply-atom-edit editing)
        document (editor/document applied)
        expanded (abbreviations/expand document 3)
        reopened (cdxml/read (cdxml/write document))]
    (is (= "CN" (get-in original [:nodes 3 :label]) (get-in reopened [:nodes 3 :label])))
    (is (= {:C 2} (frequencies (map :elem (vals (get-in original [:nodes 3 :abbreviation :nodes]))))))
    (is (= {:C 1 :N 1} (frequencies (map :elem (vals (get-in reopened [:nodes 3 :abbreviation :nodes]))))))
    (is (= 3 (m/bond-order expanded (first (remove #{2} (m/neighbours expanded 3))))))
    (is (= {:font "Arial" :size 14} (select-keys (first (get-in reopened [:nodes 3 :label-runs])) [:font :size])))
    (is (= original (editor/document (editor/undo applied))))))

(deftest editing-boc-leaves-a-visible-shaft-between-labels
  (let [original (-> (collapsed "C")
                     (assoc-in [:nodes 1 :pos] [25 70])
                     (assoc-in [:nodes 2 :pos] [37.469 62.801])
                     (assoc-in [:nodes 3 :pos] [49.939 70]))
        edit (-> (editor/create original) (assoc :selection #{[:nodes 3]})
                 (editor/begin-atom-edit [0 0]) (editor/change-atom-field :label "Boc"))
        result (editor/document (editor/apply-atom-edit edit))
        pos (get-in result [:nodes 3 :pos])
        amine (get-in result [:nodes 2 :pos])
        methyl (get-in result [:nodes 1 :pos])
        direction #(v/angle (v/displacement amine %))
        original-axis (direction (get-in original [:nodes 3 :pos]))
        from (drawing/clip-label result 2 pos)
        to (drawing/clip-label result 3 amine)
        reimported (cdxml/read (cdxml/write result))]
    (is (= (get-in original [:nodes 2 :pos]) amine))
    (is (<= 5.4 (v/distance from to) 5.5))
    (is (< (abs (- (direction pos) original-axis)) 1e-9))
    (is (< (abs (+ 180 (direction methyl) (direction pos))) 0.01))
    (is (= result (drawing/space-abbreviation result 3)))
    (is (= reimported (drawing/space-abbreviation reimported 3)))
    (is (= original (editor/document (editor/undo (editor/apply-atom-edit edit)))))))

(deftest cleanup-keeps-boc-condensed-and-maintains-label-clearance
  (async done
    (let [before (assoc-in (collapsed "Boc") [:nodes 1 :pos] [0 22])
          native (cdxml/read (cdxml/write before))
          verify (fn [before after]
                   (let [boc (get-in after [:nodes 3 :pos])
                         nitrogen (get-in after [:nodes 2 :pos])
                         a (drawing/clip-label after 2 boc)
                         b (drawing/clip-label after 3 nitrogen)]
                     (is (not= (:nodes before) (:nodes after)))
                     (is (= (get-in before [:nodes 3 :abbreviation]) (get-in after [:nodes 3 :abbreviation])))
                     (is (= "Boc" (get-in after [:nodes 3 :label])))
                     (is (>= (v/distance a b) 5.4))
                     (chemistry/write-smiles after)))]
      (-> (js/Promise.all (into-array
                           (for [input [before native]]
                             (-> (chemistry/clean-up input #{[:nodes 2]})
                                 (.then #(verify input %))))))
          (.then (fn [[before after]] (is (= "CNC(=O)OC(C)(C)C" before after)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest abbreviated-and-explicit-chemistry-agree-through-real-codecs
  (async done
    (let [document (assoc (collapsed "Boc") :records [{:nodes #{1 2 3} :name "Protected amine" :properties {"id" "boc"}}])
          binary (-> document chemdraw/write cdx/write cdx/read chemdraw/read)
          xml (-> document cdxml/write cdxml/read)
          [copied items] (m/append-document m/blank xml [50 10])
          expanded (reduce abbreviations/expand copied (abbreviations/expandable-ids copied items))
          reopened (-> expanded cdxml/write cdxml/read)
          sdf (first (molfile/sdf-records (chemistry/write-sdf document)))
          tree (chemdraw/write xml)
          ids (filter pos? (map :id (source/objects tree)))]
      (is (= (count ids) (count (distinct ids))))
      (is (= 3 (count (:nodes xml)) (count (:nodes binary))))
      (is (= 9 (count (:nodes sdf)) (count (:nodes reopened))))
      (is (= "Protected amine" (:name sdf)))
      (is (= {"id" "boc"} (:properties sdf)))
      (is (every? #(= 7 (count (get-in % [:nodes 3 :abbreviation :nodes]))) [binary xml]))
      (is (not-any? #(= 12 (chemdraw/number-prop % 0x400 0)) (source/objects (chemdraw/write reopened))))
      (-> (js/Promise.all (clj->js (map chemistry/write-smiles [document binary xml reopened sdf])))
          (.then (fn [smiles]
                   (is (= ["CNC(=O)OC(C)(C)C"] (distinct (vec smiles)))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest valid-native-graph-takes-precedence-over-its-visible-name
  (let [named (-> (cdxml/write (collapsed "Et")) (.replace ">Et</s>" ">Ph</s>") cdxml/read)]
    (is (= "Ph" (get-in named [:nodes 3 :label])))
    (is (= 2 (count (get-in named [:nodes 3 :abbreviation :nodes]))))
    (is (= 4 (count (:nodes (abbreviations/expand named 3)))))))

(defn attachment-control []
  (fs/readFileSync "test/fixtures/transfer/stereo-and-generic-attachments.cdxml" "utf8"))

(deftest stereochemical-attachment-agrees-with-the-native-port-direction
  (async done
    (let [input (attachment-control)
          document (cdxml/read input)
          molecule (m/selected-document document (m/molecular-items document #{101 102 103 104}))
          expanded (abbreviations/expand molecule 104)
          reversed (-> molecule (assoc-in [:bonds 112 :display] :wedge) cdxml/write cdxml/read)
          alias (update-in molecule [:nodes 104] atoms/update-node {:label "NHMe"})
          fresh (cdxml/read (cdxml/write (dissoc alias :cdx-source)))
          binary (-> molecule chemdraw/write cdx/write cdx/read chemdraw/read)
          conflict (cdxml/read (str/replace input "WedgedHashEnd" "WedgeEnd"))]
      (is (= input (cdxml/write document)))
      (is (= :hash (get-in molecule [:bonds 112 :display])))
      (is (= :hash (get-in expanded [:bonds 112 :display])))
      (is (= 1 (get-in expanded [:nodes 104 :hydrogen-count])))
      (is (= :N (get-in expanded [:nodes 104 :elem])))
      (is (some? (get-in reversed [:nodes 104 :abbreviation])))
      (is (nil? (get-in conflict [:nodes 104 :abbreviation])))
      (is (some #(and (= :atom-type (:feature %)) (= 104 (:object %))) (:warnings conflict)))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [molecule expanded alias fresh binary reversed])))
          (.then (fn [results]
                   (is (= ["CN[C@@H](C)F" "CN[C@@H](C)F" "CN[C@@H](C)F" "CN[C@@H](C)F"
                           "CN[C@@H](C)F" "CN[C@H](C)F"] (vec results)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest declared-r-groups-survive-cleanup-and-native-expansion
  (async done
    (let [document (cdxml/read (attachment-control))
          moved (assoc-in document [:nodes 202 :pos] [135 73])
          authored (collapsed "OR")
          direct (atoms/update-node {:pos [0 0]} (atoms/parse-label "R"))
          edited (atoms/update-node direct {:elem :Cl :label nil})]
      (is (= "R" (:generic-nickname direct)))
      (is (nil? (:generic-nickname edited)))
      (is (thrown-with-msg? js/Error #"Resolve generic substituents" (chemistry/write-mol authored)))
      (is (thrown-with-msg? js/Error #"Resolve generic substituents" (chemistry/write-smiles moved)))
      (-> (chemistry/clean-up moved #{[:nodes 202]})
          (.then (fn [after]
                   (let [xml (cdxml/write after)
                         authored-xml (cdxml/write authored)
                         expanded (abbreviations/expand (cdxml/read xml) 203)
                         binary (-> after chemdraw/write cdx/write cdx/read chemdraw/read)
                         attached (first (remove #{201} (m/neighbours expanded 203)))
                         reread (cdxml/read (cdxml/write expanded))]
                     (is (not= (get-in moved [:nodes 202 :pos]) (get-in after [:nodes 202 :pos])))
                     (is (= (get-in moved [:nodes 203 :abbreviation]) (get-in after [:nodes 203 :abbreviation])))
                     (is (str/includes? authored-xml "GenericNickname=\"R\""))
                     (is (= :O (get-in expanded [:nodes 203 :elem])))
                     (is (= "R" (get-in reread [:nodes attached :generic-nickname])))
                     (is (= "R" (get-in (abbreviations/expand binary 203) [:nodes attached :generic-nickname])))
                     (is (thrown-with-msg? js/Error #"Resolve generic substituents" (chemistry/write-mol reread)))
                     (is (= after (svg/read (svg/write after))))
                     (done))))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest custom-condensation-preserves-attachment-style-and-absolute-stereochemistry
  (async done
    (-> (chemistry/read-smiles "C[C@H](O)C(=O)NC")
        (.then (fn [structure]
                 (let [stereo (first (for [[id bond] (:bonds structure) :when (= :hash (:display bond))] id))
                       original (assoc-in structure [:bonds stereo :style :color] "#21773F")
                       members (into #{} (map #(vector :nodes %)) (range 1 6))
                       state (assoc (editor/create original) :selection members)
                       preview (-> state editor/begin-condensation (editor/preview-condensation "Lac"))
                       applied (editor/apply-condensation preview)
                       result (editor/document applied)
                       copy-xml (-> result cdxml/write cdxml/read)
                       copy-cdx (-> result chemdraw/write cdx/write cdx/read chemdraw/read)
                       reflected (arrange/reflect copy-xml (m/all-items copy-xml) :x)
                       reflected-xml (-> reflected cdxml/write cdxml/read)
                       expanded (abbreviations/expand result 4)
                       [renamed id] (abbreviations/condense result #{[:nodes 4]} "Lactoyl" nil)
                       distance-list (fn [doc atoms]
                                       (sort (map #(v/distance (get-in doc [:nodes 4 :pos]) (get-in doc [:nodes % :pos])) atoms)))
                       before (distance-list original (range 1 6))
                       after (distance-list expanded (remove #{6 7} (keys (:nodes expanded))))]
                   (is (= original (editor/document preview)))
                   (is (= (get-in preview [:condense-edit :preview]) result))
                   (is (= original (editor/document (editor/undo applied))))
                   (is (= #{4 6 7} (set (keys (:nodes result)))))
                   (is (= 4 id))
                   (is (= "Lactoyl" (get-in renamed [:nodes 4 :label])))
                   (is (= (get-in result [:nodes 4 :abbreviation]) (get-in renamed [:nodes 4 :abbreviation])))
                   (is (= (get-in original [:bonds 12]) (get-in expanded [:bonds 12])))
                   (is (= (count before) (count after)))
                   (is (every? #(< (abs %) 1e-8) (map - before after)))
                   (is (= 5 (count (get-in reflected-xml [:nodes 4 :abbreviation :nodes]))))
                   (is (some #(and (= :hash (:display %)) (= "#21773f" (get-in % [:style :color])))
                             (vals (get-in copy-cdx [:nodes 4 :abbreviation :bonds]))))
                   (is (some #(= :wedge (:display %)) (vals (get-in reflected-xml [:nodes 4 :abbreviation :bonds]))))
                   (js/Promise.all
                    (into-array (map chemistry/write-smiles
                                     [original result expanded renamed copy-xml copy-cdx reflected reflected-xml
                                      (svg/read (svg/write result))]))))))
        (.then (fn [identities]
                 (is (= ["CNC(=O)[C@H](C)O"] (distinct (array-seq identities))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest standalone-condensation-follows-transforms-and-rejects-a-double-attachment
  (let [doc (-> m/blank (assoc :nodes {1 {:pos [20 20] :elem :C}
                                      2 {:pos [30 31] :elem :C}
                                      3 {:pos [44 29] :elem :O}}) (m/connect 1 2) (m/connect 2 3))
        [condensed root] (abbreviations/condense doc (m/all-items doc) "EtOH" 1)
        rotation #(arrange/rotate % #{} 60 [20 20])
        rotated (abbreviations/expand (rotation condensed) root)
        expected (rotation doc)
        positions #(sort (map :pos (vals (:nodes %))))
        double-attachment (assoc-in doc [:bonds 4 :order] 2)
        rejected (editor/begin-condensation (assoc (editor/create double-attachment) :selection #{[:nodes 2]}))
        with-placeholder (update-in doc [:nodes 3] assoc :elem :C :label "R1")
        unknown (editor/begin-condensation (assoc (editor/create with-placeholder) :selection (m/all-items doc)))]
    (is (= 1 root))
    (is (every? #(< % 1e-8) (map v/distance (positions rotated) (positions expected))))
    (is (nil? (:condense-edit rejected)))
    (is (re-find #"plain single attachment" (:message rejected)))
    (is (= double-attachment (editor/document rejected)))
    (is (nil? (:condense-edit unknown)))
    (is (re-find #"display-only labels" (:message unknown)))))

(deftest ordered-attachments-survive-expansion-and-native-copy
  (async done
    (-> (chemistry/read-smiles "COC(=O)[C@H](O)NCC")
        (.then (fn [original]
                 (let [members (into #{} (map #(vector :nodes %)) (range 2 8))
                       initial (assoc (editor/create original) :selection members)
                       preview (-> initial editor/begin-condensation (editor/preview-condensation "Link"))
                       applied (editor/apply-condensation preview)
                       result (editor/document applied)
                       id (second (first (:selection applied)))
                       incident (abbreviations/external-bonds result id)
                       [methoxy-bond ethyl-bond] (mapv key incident)
                       expanded (editor/document (editor/expand-abbreviations applied))
                       explicit #(sort (map :pos (vals (:nodes %))))
                       xml (cdxml/write result)
                       reopened (cdxml/read xml)
                       binary (-> result chemdraw/write cdx/write cdx/read chemdraw/read)
                       malformed (cdxml/read (str/replace-first xml #" BondOrdering=\"[^\"]+\"" ""))
                       reflected (arrange/reflect reopened (m/all-items reopened) :x)
                       [copy] (m/append-document m/blank reopened [55 17])
                       copy-reopened (cdxml/read (cdxml/write copy))
                       partial (m/selected-document reopened (into #{[:nodes id]} (map #(vector :nodes %) [8 9])))
                       partial-xml (cdxml/write partial)
                       detached (m/delete-selection result #{[:bonds ethyl-bond]})
                       reattached (m/connect detached 8 id)
                       overfilled (editor/sprout-bond applied id)
                       redraw (editor/set-bond (assoc applied :selection #{[:bonds ethyl-bond]}) {:display :wedge})
                       relabel (editor/set-element applied :O)]
                   (is (= [0 1] (mapv #(m/bond-port (val %) id) incident)))
                   (is (= "middle" (:anchor (drawing/label-layout result id))))
                   (let [[[left _] [right _]] (:box (drawing/label-layout result id))]
                     (is (< (abs (- (get-in result [:nodes id :pos 0]) (* 0.5 (+ left right)))) 1e-8)))
                   (is (= original (editor/document (editor/undo applied))))
                   (is (every? #(< % 1e-8) (map v/distance (explicit original) (explicit expanded))))
                   (is (= :O (get-in expanded [:nodes (first (disj (get-in expanded [:bonds methoxy-bond :nodes]) 1)) :elem])))
                   (is (= :N (get-in expanded [:nodes (first (disj (get-in expanded [:bonds ethyl-bond :nodes]) 8)) :elem])))
                   (is (= 1 (m/bond-port (get-in reattached [:bonds (m/next-id detached)]) id)))
                   (is (every? #(= result (editor/document %)) [overfilled redraw relabel]))
                   (is (every? #(str/includes? (:message %) "Expand the abbreviation") [overfilled redraw relabel]))
                   (is (some? (re-find #"BondOrdering=\"[0-9]+ [0-9]+\"" xml)))
                   (is (some? (re-find #"ConnectionOrder=\"[0-9]+ [0-9]+\"" xml)))
                   (is (str/includes? xml "LabelAlignment=\"Center\""))
                   (is (nil? (get-in malformed [:nodes id :abbreviation])))
                   (is (some #(= :atom-type (:feature %)) (:warnings malformed)))
                   (is (= 2 (count (get-in (svg/read (svg/write partial)) [:nodes id :abbreviation :ports]))))
                   (is (some #(str/includes? % "unused attachment") (chemdraw/bond-warnings partial)))
                   (is (not (str/includes? partial-xml "BondOrdering=")))
                   (let [full [original expanded result reopened binary reflected
                               (cdxml/read (cdxml/write reflected)) copy-reopened
                               (svg/read (svg/write result)) reattached]]
                     (js/Promise.all
                      #js [(js/Promise.all (into-array (map chemistry/write-smiles full)))
                           (chemistry/write-smiles partial)
                           (chemistry/write-smiles (cdxml/read partial-xml))])))))
        (.then (fn [identities]
                 (is (= ["CCN[C@@H](O)C(=O)OC"] (distinct (array-seq (aget identities 0)))))
                 (is (= "CCN[C@@H](O)C(=O)O" (aget identities 1) (aget identities 2)))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest custom-labels-and-attachments-survive-chemdraw-resaves
  (async done
    (let [fixture #(fs/readFileSync (str "test/fixtures/" %) "utf8")
          browser (cdxml/read (fixture "transfer/custom-linkers.cdxml"))
          native-xml (cdxml/read (fixture "native/custom-linkers.cdxml"))
          native-binary (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/custom-linkers.cdx")))
          native-expanded (cdxml/read (fixture "native/custom-linkers-expanded.cdxml"))
          expanded (abbreviations/expand-all browser)
          centre-offset (fn [document]
                          (let [[[left _] [right _]] (:box (drawing/label-layout document 4))]
                            (- (* 0.5 (+ left right)) (get-in document [:nodes 4 :pos 0]))))]
      (is (< (abs (centre-offset browser)) 0.001))
      (is (< (abs (- (centre-offset native-xml) 6.75)) 0.005))
      (doseq [document [browser native-xml native-binary]]
        (let [{:keys [nodes ports]} (get-in document [:nodes 4 :abbreviation])
              reopened (abbreviations/expand-all document)]
          (is (= "Link" (get-in document [:nodes 4 :label])))
          (is (= "Tail" (get-in document [:nodes 17 :label])))
          (is (= 2 (count (get-in document [:nodes 17 :abbreviation :nodes]))))
          (is (= [:O :N] (mapv #(get-in nodes [(:atom %) :elem]) ports)))
          (is (= [0 1] (mapv #(m/bond-port (get-in document [:bonds %]) 4) [5 11])))
          (is (= 11 (count (:nodes reopened))))
          (is (= 9 (count (:bonds reopened))))
          (doseq [[_ {:keys [elem pos]}] (:nodes expanded)]
            (is (some (fn [[_ candidate]]
                        (and (= elem (:elem candidate)) (< (v/distance pos (:pos candidate)) 0.01)))
                      (:nodes reopened))))))
      (is (nil? (some :abbreviation (vals (:nodes native-expanded)))))
      (is (some #(str/includes? % "can shift centred abbreviations") (cdxml/export-warnings browser)))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [browser native-xml native-binary native-expanded])))
          (.then (fn [results] (is (= ["COC.FCO[C@H](Br)NCCl"] (distinct (array-seq results)))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest inline-abbreviation-edit-treats-a-formula-looking-name-as-a-name
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/custom-linkers.cdxml" "utf8"))]
    (doseq [id [4 17]]
      (let [original (get-in document [:nodes id])
            initial (assoc (editor/create document) :selection #{[:nodes id]})
            editing (editor/begin-atom-edit initial (:pos original))
            missing (editor/change-atom-field editing :label "")
            renamed (editor/change-atom-field missing :label "F")
            applied (editor/apply-atom-edit renamed)
            result (editor/document applied)
            {:keys [style]} (drawing/label-layout result id)]
        (is (= (:label original) (get-in editing [:atom-edit :fields :label])))
        (is (= document (editor/document (editor/apply-atom-edit missing))))
        (is (= "F" (get-in result [:nodes id :label])))
        (is (= (:abbreviation original) (get-in result [:nodes id :abbreviation])))
        (is (= (get-in original [:label-runs 0 :font]) (:font style)))
        (is (= (bit-and (get-in original [:label-runs 0 :face] 0) 31) (get-in result [:nodes id :label-face] 0)))
        (is (= (:bonds document) (:bonds result)))
        (is (= document (editor/document (editor/undo applied))))))))

(deftest cleanup-preserves-ordered-linker-attachments
  (async done
    (-> (chemistry/read-smiles "COC(=O)[C@H](O)NCC")
        (.then (fn [original]
                 (let [items (set (map #(vector :nodes %) (range 2 8)))
                       [linker id] (editor/condense-selection original items "Link" nil)
                       link (get-in linker [:nodes id :abbreviation])
                       before (update-in linker [:nodes 9 :pos] v/translate [7 -14])]
                   (-> (chemistry/clean-up before #{[:nodes 9]})
                       (.then (fn [after]
                                (is (not= (:nodes before) (:nodes after)))
                                (is (= link (get-in after [:nodes id :abbreviation])))
                                (is (= (:bonds before) (:bonds after)))
                                (js/Promise.all #js [(chemistry/write-smiles original)
                                                     (chemistry/write-smiles (cdxml/read (cdxml/write after)))])))))))
        (.then (fn [[before after]] (is (= before after)) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest three-attachments-can-share-an-internal-atom
  (async done
    (let [original (-> m/blank
                       (assoc :nodes {1 {:pos [45 45] :elem :C}
                                      2 {:pos [28 55] :elem :F}
                                      3 {:pos [62 55] :elem :Cl}
                                      4 {:pos [45 25] :elem :Br}})
                       (m/connect 2 1) (m/connect 1 3) (m/connect 1 4))
          [result id] (editor/condense-selection original #{[:nodes 1]} "C′" 1)
          incident (abbreviations/external-bonds result id)
          roundtrip (cdxml/read (cdxml/write result))
          overlap (-> original (m/connect 2 3) (m/connect 2 4))]
      (is (= [0 1 2] (mapv #(m/bond-port (val %) id) incident)))
      (is (= [1 1 1] (mapv :atom (get-in result [:nodes id :abbreviation :ports]))))
      (is (thrown-with-msg? js/Error #"Leave more of the ring visible"
                           (editor/condense-selection overlap #{[:nodes 1] [:nodes 3] [:nodes 4]} "C′" nil)))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [original result roundtrip])))
          (.then (fn [identities] (is (= ["FC(Cl)Br"] (distinct (array-seq identities)))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
