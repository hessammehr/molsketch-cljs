(ns molsketch-cljs.cdx-source-test
  (:require [clojure.string :as str]
            [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.emf-test :refer [records record-text]]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.visual-fixtures :as visual]
            ["fs" :as fs]))

(deftest native-abbreviation-saves-restore-the-original-mechanism-sites
  (async done
    (let [fixture "test/fixtures/native/abbreviated-mechanism"
          binary (-> (fs/readFileSync (str fixture ".cdx")) cdx/read chemdraw/read)
          xml (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))
          arrow (fn [document] (first (filter (comp :anchors val) (:objects document))))
          expanded (mapv (fn [document]
                           (let [[id curve] (arrow document)
                                 from (get-in curve [:anchors :from :fragment-site])
                                 to (get-in curve [:anchors :to :fragment-site])
                                 draft (abbreviations/expand-all document)
                                 result (mechanism-arrows/reflow-edited-ink document draft)
                                 {{new-from :from new-to :to} :anchors} (get-in result [:objects id])]
                             (is (some? (:pair-id from)))
                             (is (= (:pair-id from) (:pair-id new-from)))
                             (is (= (:fraction to) (:fraction new-to)))
                             (is (= 2 (get-in result (conj (:item new-to) :order))))
                             (is (empty? (:schemes result)))
                             result))
                         [binary xml])]
      (doseq [end [:from :to]]
        (is (< (apply v/distance (map #(get (second (arrow %)) end) expanded)) 0.005)))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles expanded)))
          (.then (fn [values]
                   (is (= ["CC=O.CO" "CC=O.CO"] (vec values)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(def ^:private native-mechanism "test/fixtures/native/mechanism-expanded-in-chemdraw")

(deftest restore-mechanism-attachments-after-native-label-expansion
  (let [read-binary #(-> % cdx/read chemdraw/read)
        fixture (mapv (fn [[extension encoding read write]]
                        (let [bytes (fs/readFileSync (str native-mechanism extension) encoding)]
                          [(read bytes) read write]))
                      [[".cdx" nil read-binary chemdraw/write-binary]
                       [".cdxml" "utf8" cdxml/read cdxml/write]])
        check-sites (fn [document]
                      (let [{:keys [anchors] :as arrow} (get-in document [:objects 40])]
                        (is (= 1 (count (:objects document))))
                        (is (empty? (:schemes document)))
                        (is (= {:from [:nodes 15] :to [:bonds 22]} (update-vals anchors :item)))
                        (is (some? (get-in anchors [:from :pair-id])))
                        (is (< (abs (- 0.5000542593597398 (get-in anchors [:to :fraction]))) 1e-5))
                        (is (= 2 (get-in document [:bonds 22 :order])))
                        (is (< (abs (+ 87.2 (get-in arrow [:arc :angle]))) 1e-5))
                        (doseq [[end anchor] anchors]
                          (let [endpoint (arrow end)
                                site (mechanism-arrows/attached-contact document endpoint anchor)]
                            (is (< 0.5 (v/distance endpoint (:point site)) 4.5))))
                        (is (empty? (mechanism-arrows/obstructions document arrow {:arrow-id 40})))))]
    (doseq [[document read write] fixture]
      (check-sites document)
      (let [baseline (get-in document [:cdx-source :baseline])
            reopened (read (write document))]
        (check-sites reopened)
        (is (= (select-keys baseline [:nodes :bonds]) (select-keys document [:nodes :bonds])))
        (is (= (update-vals (:nodes document) :pos) (update-vals (:nodes reopened) :pos)))
        (doseq [end [:from :to]]
          (let [point #(get-in % [:objects 40 end])]
            (is (< 12 (v/distance (point baseline) (point document))))
            (is (< (v/distance (point document) (point reopened)) 0.005))))))
    (let [[binary xml] (map first fixture)]
      (doseq [end [:from :to]]
        (is (< (v/distance (get-in binary [:objects 40 end]) (get-in xml [:objects 40 end])) 0.005))))))

(deftest ambiguous-expanded-mechanism-sites-are-not-guessed
  (let [xml (fs/readFileSync (str native-mechanism ".cdxml") "utf8")
        ambiguous (str/replace-first xml #"BS=\"N\"\s*/>"
                                    "BS=\"N\"><objecttag TagType=\"String\" Name=\"/molsketch/arrow-anchor/fragment/to/9/0.5\"/></b>")
        document (cdxml/read ambiguous)
        anchors (get-in document [:objects 40 :anchors])]
    (is (= #{:from} (set (keys anchors))))
    (is (= [:nodes 15] (get-in anchors [:from :item])))))

(deftest recover-arrow-clearance-after-a-native-partial-expansion-and-restyle
  (let [fixture "test/fixtures/native/mechanism-expanded-acceptor-restyled-donor"
        read-binary #(-> % cdx/read chemdraw/read)]
    (doseq [[extension encoding read write]
            [[".cdx" nil read-binary chemdraw/write-binary]
             [".cdxml" "utf8" cdxml/read cdxml/write]]]
      (let [document (read (fs/readFileSync (str fixture extension) encoding))
            baseline (get-in document [:cdx-source :baseline])
            id 43
            original (get-in baseline [:objects id])
            arrow (get-in document [:objects id])
            from (get-in arrow [:anchors :from])
            reopened (read (write document))
            saved (get-in reopened [:objects id])]
        (is (= [:nodes 2] (:item from)))
        (is (some? (get-in from [:fragment-site :pair-id])))
        (is (= 24 (:size (first (drawing/atom-runs document 2)))))
        (is (drawing/arrow-overlaps-label? document original 2))
        (is (not (drawing/arrow-overlaps-label? document arrow 2)))
        (is (< 3 (- (second (:from original)) (second (:from arrow)))))
        (is (= (get-in original [:arc :angle]) (get-in arrow [:arc :angle])))
        (is (= [:bonds 22] (get-in arrow [:anchors :to :item])))
        (is (< (abs (- 0.5000542593597398 (get-in arrow [:anchors :to :fraction]))) 1e-6))
        (is (empty? (:schemes reopened)))
        (is (= (select-keys baseline [:nodes :bonds]) (select-keys document [:nodes :bonds])))
        (is (= (update-vals (:nodes document) :pos) (update-vals (:nodes reopened) :pos)))
        (is (= (:item from) (get-in saved [:anchors :from :item])))
        (is (some? (get-in saved [:anchors :from :fragment-site :pair-id])))
        (doseq [end [:from :to]]
          (is (< (v/distance (arrow end) (saved end)) 0.005)))))
    (let [document (read-binary (fs/readFileSync "test/fixtures/native/mechanism-expanded-acceptor.cdx"))
          [id arrow] (first (:objects document))]
      (is (= 1 (count (:objects document))))
      (is (= [:bonds 22] (get-in arrow [:anchors :to :item])))
      (is (= (:from arrow) (get-in document [:cdx-source :baseline :objects id :from]))))))

(deftest a-mechanism-cannot-collapse-both-ends-to-the-same-label
  (let [document (-> (assoc m/blank :nodes {1 {:pos [40 90]} 2 {:pos [60 90]}})
                     (m/connect 1 2)
                     (assoc-in [:objects 8] {:kind :arrow :from [40 86] :to [60 86] :head :full
                                           :anchors {:from {:item [:nodes 1]} :to {:item [:nodes 2]}}}))
        [hidden] (abbreviations/condense document (m/molecular-items document #{1 2}) "Et" nil)]
    (is (thrown-with-msg? js/Error #"Leave room between the mechanism arrow"
                          (mechanism-arrows/reflow-edited-ink document hidden)))))

(def complex-source
  (str "<CDXML BondLength='20' LineWidth='0.8' LabelFont='8' LabelSize='11'>"
       "<fonttable><font id='8' name='Arial' charset='utf-8'/></fonttable>"
       "<colortable><color r='0.8' g='0.2' b='0.1'/></colortable><page id='100'>"
       "<fragment id='10' Relative='yes' custom='retained'>"
       "<n id='1' p='50 50' NodeType='Nickname' EnhancedStereoType='Or' EnhancedStereoGroupNum='1' BondOrdering='3'>"
       "<t id='11' p='47 53'><s font='8' face='96' size='11' color='2'>Ph</s></t>"
       "<fragment id='50' ConnectionOrder='51'><n id='51' p='50 50' NodeType='ExternalConnectionPoint'/>"
       "<n id='52' p='70 50'/><b id='53' B='51' E='52' Order='1'/></fragment></n>"
       "<n id='2' p='70 50' Element='8'/><b id='3' B='1' E='2' Order='1' DoublePosition='257'/></fragment>"
       "<fragment id='20'><n id='4' p='120 50' Element='7'/><n id='5' p='140 50'/>"
       "<b id='6' B='4' E='5' Order='1'/></fragment>"
       "<arrow id='30' Tail3D='80 50 0' Head3D='110 50 0' ArrowheadHead='Full'/>"
       "<scheme id='40'><step id='41' ReactionStepReactants='10' ReactionStepProducts='20' ReactionStepArrows='30' ReactionStepAtomMap='1 4'/></scheme>"
       "<t id='99' p='50 90'><s font='8' size='11'>caption</s></t>"
       "<private-note>unselected-payload</private-note></page></CDXML>"))

(defn tagged [tree tag] (filter #(= tag (:tag %)) (source/objects tree)))
(defn no-dangling-references? [tree]
  (let [ids (set (map :id (source/objects tree)))]
    (every? #(or (zero? %) (ids %)) (mapcat source/references (source/objects tree)))))

(deftest revising-binary-text-clears-the-older-styled-string
  (let [document (assoc m/blank :nodes {4 {:pos [49 55]} 5 {:elem :O :pos [35 55]}}
                        :bonds {6 {:nodes #{4 5} :ends [4 5]}}
                        :objects {7 {:kind :text :pos [70 55] :text "Before"}})
        tree (chemdraw/write document)
        original (chemdraw/read tree)
        caption-path (get-in original [:objects 7 :cdx-path])
        label-path (into (get-in original [:nodes 5 :cdx-path]) [:children 0])
        paths [caption-path label-path]
        cached (mapv #(get-in tree (conj % :properties 0x700)) paths)
        imported (chemdraw/read (reduce (fn [result [path value]]
                                         (assoc-in result (conj path :properties 0x709) value))
                                       tree (map vector paths cached)))
        moved (m/transform-selection imported (m/all-items imported) #(v/translate % [3 2]))
        revised (-> imported
                    (update-in [:objects 7] assoc :text "After" :runs [{:text "After"}])
                    (assoc-in [:nodes 5] {:elem :Cl :pos [35 55]}))
        serialize #(cdx/read (chemdraw/write-binary %))]
    (is (every? seq cached))
    (doseq [unchanged [imported moved]]
      (let [source (serialize unchanged)]
        (is (= cached (mapv #(get-in source (conj % :properties 0x709)) paths)))))
    (let [output (serialize revised)
          reopened (chemdraw/read output)]
      (is (every? #(nil? (get-in output (conj % :properties 0x709))) paths))
      (is (= "After" (get-in reopened [:objects 7 :text])))
      (is (= :Cl (get-in reopened [:nodes 5 :elem])))
      (is (= "Cl" (get-in reopened [:nodes 5 :label]))))))

(deftest copying-binary-text-keeps-both-styled-strings
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/styled-reaction-captions.cdx"))
        incoming (chemdraw/read tree)
        path (get-in incoming [:objects 59 :cdx-path])
        legacy (conj path :properties 0x700)
        companion (conj path :properties 0x709)
        ;; Give the middle run a source-only colour in both versions.
        tree (-> (source/append-colors tree ["#a3432a"])
                 (assoc-in (conj legacy 20) (count (chemdraw/color-table tree)))
                 (assoc-in (conj companion 20) (count (chemdraw/color-table tree))))
        incoming (chemdraw/read tree)
        host (cdxml/read "<CDXML><fonttable><font id='21' name='Arial'/></fonttable>
                            <colortable><color r='1' g='1' b='1'/><color r='0' g='0' b='0'/>
                            <color r='0.2' g='0.6' b='0.4'/></colortable><page id='8'>
                            <t id='59' p='80 80'><s font='21'>Destination</s></t></page></CDXML>")
        [copied selected ids] (m/append-document host incoming [140 80])
        id (ids [:objects 59])
        output (cdx/read (chemdraw/write-binary copied))
        selected-output (cdx/read (chemdraw/write-binary (m/copy-document copied selected)))
        runs (fn [tree data]
               (text/read-runs data (chemdraw/font-table tree) (chemdraw/color-table tree) 21))
        utf8-runs (fn [tree data]
                    (let [fonts (update-vals (chemdraw/font-table tree) #(assoc % :charset 65001))]
                      (text/read-runs data fonts (chemdraw/color-table tree) 21)))
        fields (juxt :text :font :face :size :color)
        expected (mapv fields (utf8-runs tree (get-in tree companion)))]
    (is (= [["–H" "Helvetica" 0 9 "#000000"] ["2" "Helvetica" 32 9 "#a3432a"]
            ["O" "Helvetica" 0 9 "#000000"]] expected))
    (doseq [export [output selected-output]]
      (let [caption (first (filter #(= id (:id %)) (tagged export 0x8006)))
            legacy-runs (runs export (chemdraw/prop caption 0x700))
            alternate-runs (utf8-runs export (chemdraw/prop caption 0x709))
            style-ids (juxt :font-id :color-id)]
        (is (= expected (mapv fields legacy-runs) (mapv fields alternate-runs)))
        (is (= [0 2 3] (mapv :start legacy-runs)))
        (is (= [0 4 5] (mapv :start alternate-runs)))
        (is (= (mapv style-ids legacy-runs) (mapv style-ids alternate-runs)))
        (let [original (second (utf8-runs tree (get-in tree companion)))
              relocated (second alternate-runs)]
          (is (not= (:font-id original) (:font-id relocated)))
          (is (not= (:color-id original) (:color-id relocated))))))
    (let [opaque [3 0 0]
          incoming (chemdraw/read (assoc-in tree companion opaque))
          [copied _ ids] (m/append-document host incoming [140 80])
          caption (first (filter #(= (ids [:objects 59]) (:id %)) (tagged (chemdraw/write copied) 0x8006)))]
      (is (= opaque (chemdraw/prop caption 0x709))))))

(deftest named-alternative-definitions-stay-with-their-query
  (letfn [(older-tree [object]
            (let [tags [0xb00 0xb01 0xb02 0x44b]]
              (cond-> (update object :properties #(apply dissoc % tags))
                (:xml object) (update-in [:xml :properties] #(apply dissoc % tags))
                (seq (:children object)) (update :children #(mapv older-tree %)))))]
    (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/named-r-group.cdxml" "utf8"))
          selection #{[:nodes 1] [:nodes 2] [:nodes 3]}
          scope #(m/copy-document % selection)
          selected (scope document)
          older (-> document (dissoc :alternative-definitions)
                    (update-in [:cdx-source :tree] older-tree)
                    (update-in [:cdx-source :baseline] dissoc :alternative-definitions))
          restored (scope (native/read (pr-str older)))
          [edited new-atom] (m/add-atom document [210 80])
          edited (m/connect edited 29 new-atom)
          delta [11 -7]
          moved (m/transform-selection selected (m/all-items selected) #(v/translate % delta))
          definition (first (:alternative-definitions selected))
          frame-selection (m/expand-selection selected #{(:title definition)})
          scaled (m/transform-selection selected frame-selection #(v/scale % 1.25))
          native-tree (cdx/read (fs/readFileSync "test/fixtures/native/named-r-group-selection.cdx"))
          frame-tags [0xb00 0xb01]
          group #(first (tagged % 0x800a))
          frames #(mapv (fn [tag] (chemdraw/prop (group %) tag)) frame-tags)
          expected (frames native-tree)]
      (is (= (:alternative-definitions selected) (:alternative-definitions restored)))
      (is (= [[125 47 215 65] [125 65 215 102]] (m/alternative-frames selected definition)))
      (is (= #{"1" "F" "O" "R" "R1"}
             (set (map (comp record-text second) (filter #(= 84 (first %)) (records (emf/write selected)))))))
      (is (= #{105} (set (keys (:objects selected))))
          "The selected artwork contains the definition title and excludes the neighbouring caption")
      (is (= 2 (count (:bonds (m/selected-document document selection)))))
      (is (= 3 (count (:bonds (m/copy-document document #{[:bonds 25]}))))
          "Selecting part of a definition retains the full definition")
      (is (= 2 (count (:bonds (scope (assoc-in document [:nodes 3 :replace-source-atom?] true)))))
          "Replacing a query node removes its dependency")
      (let [tree (chemdraw/write (scope edited))]
        (is (some #(= new-atom (:id %)) (tagged (group tree) 0x8004))
            "New atoms attached to an alternative survive the query copy"))
      (doseq [tree [(chemdraw/write selected) native-tree (chemdraw/write restored)
                    (chemdraw/write (svg/read (svg/write selected)))]]
        (let [{group-id :id} (group tree)
              nodes (tagged tree 0x8004)
              endpoints (filter #(= 12 (chemdraw/number-prop % 0x400 0)) nodes)
              query (first (filter #(= 9 (chemdraw/number-prop % 0x400 0)) nodes))]
          (is (no-dangling-references? tree))
          (is (= expected (frames tree)))
          (is (= group-id (chemdraw/number-prop query 0x434 0)))
          (is (= 1 (chemdraw/number-prop (group tree) 0xb02 0)))
          (is (= [1 1] (mapv #(chemdraw/number-prop % 0x44b 0) endpoints)))))
      (is (= (mapv #(source/translate %1 %2 delta) frame-tags expected)
             (frames (chemdraw/write moved))))
      (let [reopened (-> scaled cdxml/write cdxml/read)]
        (is (= [50 66] (get-in reopened [:nodes 1 :pos])))
        (is (= [[156.25 58.75 268.75 81.25] [156.25 81.25 268.75 127.5]]
               (m/alternative-frames reopened (first (:alternative-definitions reopened)))))))))

(deftest authored-r-group-survives-both-chemdraw-resaves
  (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/authored-r-group.cdxml" "utf8"))
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/authored-r-group-resaved.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/authored-r-group-resaved.cdx") cdx/read chemdraw/read)
        definition #(first (:alternative-definitions %))
        members (fn [document]
                  (let [{:keys [items title]} (definition document)] (disj items title)))
        graph #(update-vals (:bonds %) (fn [bond] (select-keys bond [:ends :order])))
        frames #(m/alternative-frames % (definition %))]
    (is (= (frames authored) (frames binary)))
    (doseq [document [xml binary]
            :let [{:keys [title queries]} (definition document)]]
      (is (= 1 (count (:alternative-definitions document))))
      (is (= "R1" (get-in document (conj title :text))))
      (is (= (:queries (definition authored)) queries))
      (is (= (members authored) (members document)))
      (is (= [1 1] (sort (keep :attachment-point (vals (:nodes document))))))
      (is (= (graph authored) (graph document)))
      (is (= 2 (count (frames document))))
      (is (every? #(< (abs %) 0.005) (map - (mapcat identity (frames authored)) (mapcat identity (frames document))))))))

(deftest ranked-r-group-preserves-correspondence-through-both-native-resaves
  (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/ranked-r-group.cdxml" "utf8"))
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/ranked-r-group-resaved.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/ranked-r-group-resaved.cdx") cdx/read chemdraw/read)
        connections (fn [tree]
                      (into {} (keep (fn [fragment]
                                       (when-let [order (get-in fragment [:properties 0x505])]
                                         [(:id fragment) (mapv #(cdx/integer (vec %) false) (partition 4 order))])))
                            (tagged tree 0x8003)))
        graph #(update-vals (:bonds %) (fn [bond] [(:nodes bond) (:order bond 1)]))]
    (doseq [document [authored xml binary]]
      (is (= {2 [5 3]} (get-in document [:alternative-definitions 0 :query-bonds])))
      (is (= #{2} (get-in document [:alternative-definitions 0 :queries])))
      (is (= {21 [6 9] 22 [16 11]} (connections (get-in document [:cdx-source :tree]))))
      (is (= [1 2 2 1] (mapv #(get-in document [:nodes % :attachment-point]) [6 9 11 16])))
      (is (= (graph authored) (graph document))))
    (doseq [document [xml binary]
            :let [shift (v/displacement (get-in authored [:nodes 1 :pos]) (get-in document [:nodes 1 :pos]))]]
      (is (> (v/len shift) 3))
      (is (every? (fn [[id {:keys [pos]}]]
                    (< (v/distance (v/translate pos shift) (get-in document [:nodes id :pos])) 0.012))
                  (:nodes authored))))))

(deftest native-r-group-expansion-has-the-intended-connectivity
  (async done
    (let [expanded (-> (fs/readFileSync "test/fixtures/native/ranked-r-group-expanded.cdx")
                       cdx/read chemdraw/read)]
      (-> (chemistry/write-smiles expanded)
          (.then (fn [smiles] (is (= "CCN.COCN" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest fusion-of-a-saved-native-fragment-creates-one-connection-table
  (let [host (cdxml/read (str "<CDXML><page id='50'><fragment id='20' custom='host'>"
                              "<n id='1' p='50 50'/><n id='2' p='50 70'/>"
                              "<b id='3' B='1' E='2' Order='1' Z='7'/></fragment></page></CDXML>"))
        built (:fragment (templates/find-template :decalin m/default-style))
        coloured (m/style-items built (m/all-items built) {:color "#21773F"})
        template (cdxml/read (cdxml/write coloured))
        bare (dissoc host :cdx-source)]
    (doseq [base [host bare]]
      (let [joined (:document (templates/fuse base template 3 {:edge 20 :side :left}))
            tree (chemdraw/write joined)
            fragment (first (tagged tree 0x8003))
            xml (cdxml/write joined)
            restored (cdxml/read xml)]
        (is (= 1 (count (tagged tree 0x8003))))
        (is (= 10 (count (filter #(= 0x8004 (:tag %)) (:children fragment)))))
        (is (= 11 (count (filter #(= 0x8005 (:tag %)) (:children fragment)))))
        (is (= (count (map :id (source/objects tree))) (count (set (map :id (source/objects tree))))))
        (is (= [1 2] (m/ends (get-in restored [:bonds 3]))))
        (is (= 7 (get-in restored [:bonds 3 :z-order])))
        (is (= (m/components joined) (m/components restored)))
        (is (= 10 (count (filter #(= "#21773f" (get-in % [:style :color])) (vals (:bonds restored))))))
        (is (no-dangling-references? tree))
        (when (= base host) (is (.includes xml "custom=\"host\"")))))))

(deftest attaching-two-native-molecules-keeps-all-bonds-in-one-connection-table
  (let [host (cdxml/read (str "<CDXML><page id='50'><fragment id='20' custom='host'>"
                              "<n id='1' p='50 50'/><n id='2' p='64.3984375 50'/>"
                              "<b id='3' B='1' E='2' Order='1'/></fragment></page></CDXML>"))
        imported (cdxml/read (str "<CDXML BondLength='20' LineWidth='1.5'>"
                                  "<colortable><color r='0' g='0.5' b='0'/></colortable>"
                                  "<page id='51'><fragment id='21' Absolute='yes'>"
                                  "<n id='1' p='40 40'/><n id='2' p='60 40'/>"
                                  "<b id='3' B='1' E='2' Order='1' color='2'/></fragment></page></CDXML>"))
        changed (templates/match-import-style host imported)
        {:keys [document attachment]} (templates/attach host changed 2 {:anchor 1 :angle 60})
        tree (chemdraw/write document)
        table (first (tagged tree 0x8003))
        atoms (set (map :id (tagged table 0x8004)))
        bonds (tagged table 0x8005)
        xml (cdxml/write document)
        detached (update document :bonds dissoc attachment)]
    (is (= 1 (count (tagged tree 0x8003))))
    (is (= 4 (count atoms)))
    (is (= 3 (count bonds)))
    (is (every? (fn [bond] (every? atoms (chemdraw/bond-end-ids bond))) bonds))
    (is (= 1 (chemdraw/number-prop table 0x501 0)))
    (is (no-dangling-references? tree))
    (is (.includes xml "custom=\"host\""))
    (is (= 2 (count (tagged (chemdraw/write detached) 0x8003))))
    (doseq [restored [(cdxml/read xml) (chemdraw/read (cdx/read (cdx/write tree)))]]
      (is (= (m/components document) (m/components restored)))
      (is (= (get-in document [:bonds attachment :ends]) (get-in restored [:bonds attachment :ends])))
      (is (= 1 (count (filter #(= "#008000" (get-in % [:style :color])) (vals (:bonds restored))))))
      (is (every? #(< (abs (- (get-in host [:style :bond-length]) %)) 1e-3)
                  (map (fn [bond] (apply v/distance (map #(get-in restored [:nodes % :pos]) (m/ends bond))))
                       (vals (:bonds restored))))))))

(deftest reflecting-an-asymmetric-fusion-edge-preserves-stereochemistry
  (async done
    (-> (chemistry/read-smiles "N1C[C@H](F)CCC1")
        (.then (fn [template]
                 (let [host (-> m/blank (assoc :nodes {1 {:pos [70 50] :elem :N} 2 {:pos [70 64] :elem :C}})
                                (m/connect 1 2))
                       edge (construction/edge-id template 1 2)
                       natural (templates/fuse host template 3 {:edge edge})
                       other-side (if (= :left (:side natural)) :right :left)
                       mirrored (templates/fuse host template 3 {:edge edge :side other-side})
                       reopened (-> (:document mirrored) cdxml/write cdxml/read)]
                   (is (= other-side (:side mirrored)))
                   (is (= [1 2] (m/ends (get-in reopened [:bonds 3]))))
                   (js/Promise.all #js [(chemistry/write-smiles template)
                                        (chemistry/write-smiles (:document natural))
                                        (chemistry/write-smiles reopened)]))))
        (.then (fn [identities] (is (apply = (array-seq identities))) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest ring-additions-stay-in-their-source-fragment
  (let [document (cdxml/read (str "<CDXML BondLength='30'><page id='10'><fragment id='20' custom='keep'>"
                                 "<n id='1' p='0 0'/><n id='2' p='30 0'/>"
                                 "<b id='3' B='1' E='2' Order='2' LineWidth='1.7' custom='bond'/>"
                                 "</fragment></page></CDXML>"))
        original (get-in document [:bonds 3])
        added (:document (construction/ring document {:bond 3 :size 6 :alternating? true}))
        tree (chemdraw/write added)
        fragment (first (tagged tree 0x8003))
        bond (first (filter #(= 3 (:id %)) (tagged tree 0x8005)))
        restored (-> added cdxml/write cdxml/read)]
    (is (= original (get-in added [:bonds 3])))
    (is (= original (get-in restored [:bonds 3])))
    (is (= 1 (count (tagged tree 0x8003))))
    (is (= 6 (count (filter #(= 0x8004 (:tag %)) (:children fragment)))))
    (is (= 6 (count (filter #(= 0x8005 (:tag %)) (:children fragment)))))
    (is (= "keep" (get-in fragment [:xml :attrs "custom"])))
    (is (= "bond" (get-in bond [:xml :attrs "custom"])))
    (is (no-dangling-references? (-> tree cdx/write cdx/read)))))

(deftest counted-and-property-references
  (let [attachments [2 0 1 0 0 0 2 0 0 0]
        represented [1 0 0 0 33 4 2 0 0 0 32 4]]
    (is (= [2 0 11 0 0 0 12 0 0 0] (source/map-references 0x432 attachments #(+ 10 %))))
    (is (= [1 0 12 0 0 0] (source/map-references 0x432 attachments #(when (= 2 %) 12))))
    (is (= [11 0 0 0 33 4 12 0 0 0 32 4] (source/map-references 0xe represented #(+ 10 %))))
    (is (= [1 2] (vec (source/references {:properties {0x432 attachments}}))))))

(deftest copying-complete-repeat-units-keeps-their-native-brackets
  (let [input (fs/readFileSync "test/fixtures/transfer/bracketed-repeat-unit.cdxml" "utf8")
        document (cdxml/read input)
        selected (m/selected-document document #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]})
        [duplicated copied ids] (m/append-document document selected [0 55])
        repeated-members [[2 3 6] (mapv ids [[:nodes 2] [:nodes 3] [:bonds 6]])]
        repeated-connections [[[5 2] [7 3]]
                              (mapv #(mapv ids %) [[[:bonds 5] [:nodes 2]] [[:bonds 7] [:nodes 3]]])]
        check-graphics (fn [tree]
                         (mapv #(mapv (comp cdx/read-point vec) (partition 8 (chemdraw/prop % 0x204)))
                               (tagged tree 0x8007)))]
    (is (= input (cdxml/write document)))
    (is (= #{1 2 3 4} (set (keys (:nodes (-> selected cdxml/write cdxml/read))))))
    (is (empty? (tagged (chemdraw/write selected) 0x8006)) "Leave unrelated text behind")
    (is (= 2 (count (source/bracket-graphics (chemdraw/write selected)))))
    (doseq [reopened [(-> duplicated cdxml/write cdxml/read)
                      (-> duplicated chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (let [tree (chemdraw/write reopened)
            units (tagged tree 0x8017)
            links (mapv #(mapv (comp vec source/references first :children) (:children %)) units)
            [left right moved-left moved-right] (check-graphics tree)
            remap (mapv #(mapv (fn [p] (v/translate p [0 55])) %) [left right])]
        (is (= 2 (count units)))
        (is (= repeated-members (mapv source/bracket-members units)))
        (is (= repeated-connections links))
        (is (= remap [moved-left moved-right]))
        (is (= 4 (count (source/bracket-graphics tree))))
        (is (every? #(= 3 (chemdraw/number-prop % 0xa06 0)) (tagged tree 0x8007)))
        (is (every? #(= [0 0 110] (chemdraw/prop % 0xa2a)) units))
        (is (no-dangling-references? tree))
        (is (empty? (chemdraw/bracket-warnings duplicated tree)))))
    (let [tree (chemdraw/write duplicated)
          moved (m/transform-selection duplicated copied #(v/translate % [5 12]))
          original (check-graphics tree)
          after (check-graphics (chemdraw/write moved))]
      (is (= (take 2 original) (take 2 after)))
      (is (= (map (fn [points] (mapv #(v/translate % [5 12]) points)) (drop 2 original)) (drop 2 after))))
    (let [finite (-> input
                     (str/replace "BracketUsage=\"SRU\" BracketedObjectIDs" "BracketUsage=\"MultipleGroup\" RepeatCount=\"2.75\" BracketedObjectIDs")
                     cdxml/read chemdraw/write cdx/write cdx/read chemdraw/read cdxml/write)]
      (is (str/includes? finite "RepeatCount=\"2.75\"")))))

(deftest repeat-unit-selection-and-chemical-export-respect-the-bracket-scope
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/bracketed-repeat-unit.cdxml" "utf8"))
        cut (m/selected-document document #{[:nodes 2] [:nodes 3]})
        unrelated (m/selected-document document #{[:nodes 8] [:nodes 9]})
        deleted (m/delete-selection document #{[:nodes 1]})]
    (doseq [incomplete [cut deleted]]
      (let [tree (chemdraw/write incomplete)]
        (is (empty? (tagged tree 0x8017)))
        (is (empty? (tagged tree 0x8007)))
        (is (no-dangling-references? tree))
        (is (some #(str/includes? % "crossing bonds") (cdxml/export-warnings incomplete)))))
    (is (empty? (tagged (chemdraw/write unrelated) 0x8017)))
    (is (empty? (chemdraw/bracket-warnings unrelated (chemdraw/write unrelated))))
    (is (seq (drawing/artwork-warnings cut)))
    (is (empty? (drawing/artwork-warnings unrelated)))
    (is (empty? (drawing/artwork-warnings document)))
    (is (= 2 (count (:nodes (chemistry/require-chemical-graph unrelated)))))
    (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/export-smiles cut)))
    (is (str/includes? (chemistry/write-sdf document) " SRU"))
    (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/export-ctfile cut :sdf)))))

(deftest repeat-brackets-render-and-transform-with-their-molecule
  (let [panel (cdxml/read (fs/readFileSync "test/fixtures/transfer/repeat-bracket-artwork.cdxml" "utf8"))
        marks (fn [document] (filter #(= :bracket (:kind (val %))) (:objects document)))
        chain #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]}
        selected (m/selected-document panel chain)
        mirrored (m/transform-selection selected chain (fn [[x y]] [(- 150 x) y]))
        rotated (m/transform-selection selected chain (fn [[x y]] [(- 150 y) x]))
        reopened (-> mirrored cdxml/write cdxml/read)
        shape (fn [document id] (drawing/object document id))
        same-artwork? (fn [a b]
                        (every? (fn [[id _]] (= (shape a id) (shape b id))) (marks a)))
        outputs (records (emf/write panel))]
    (is (= {:square 2 :round 2 :curly 2} (frequencies (map (comp :bracket-type val) (marks panel)))))
    (is (= #{"n" "m" "2.75"}
           (set (keep (fn [[id object]]
                        (:text (first (drawing/bracket-runs panel id object (drawing/style panel object)))))
                      (marks panel)))))
    (is (= 10 (count (filter #(= 5 (first %)) outputs))) "Round and curly brackets contribute cubic curves to EMF")
    (is (every? (set (map (comp record-text second) (filter #(= 84 (first %)) outputs))) ["m" "n"]))
    (is (= [21 22] (sort (map first (marks selected)))))
    (is (= [-2 0] (get-in mirrored [:objects 21 :lip])))
    (is (= "n" (:text (first (drawing/bracket-runs mirrored 21 (get-in mirrored [:objects 21]) (:style mirrored))))))
    (is (same-artwork? mirrored reopened))
    (is (same-artwork? rotated (-> rotated cdxml/write cdxml/read)))
    (is (same-artwork? panel (svg/read (svg/write panel))))
    (is (same-artwork? panel (-> panel chemdraw/write cdx/write cdx/read chemdraw/read)))
    (let [ids (map first (marks panel))
          old (-> panel (update :objects #(apply dissoc % ids))
                  (update-in [:cdx-source :baseline :objects] #(apply dissoc % ids)))
          legacy (native/read (pr-str old))]
      (is (= (set ids) (set (map first (marks legacy)))))
      (is (same-artwork? panel legacy)))))

(deftest a-rotated-copy-of-an-imported-repeat-retains-native-membership
  (let [panel (cdxml/read (fs/readFileSync "test/fixtures/transfer/repeat-bracket-artwork.cdxml" "utf8"))
        [drawing _ ids] (m/append-document m/blank panel [44 20])
        round-unit (set (map #(vector :nodes (ids [:nodes %])) [101 102 103 104]))
        [duplicate selected] (m/append-document drawing (m/selected-document drawing round-unit) [0 55])
        rotated (m/transform-selection duplicate selected (fn [[x y]] [(- 250 y) x]))
        copied (svg/read (svg/write (m/selected-document rotated selected)))
        raw (chemdraw/write copied)
        unit (first (tagged raw 0x8017))]
    (is (= [4 3 2] (mapv #(count (% copied)) [:nodes :bonds :objects])))
    (is (= 1 (count (tagged raw 0x8017))))
    (is (= 2 (count (tagged raw 0x8018)) (count (source/bracket-graphics raw))))
    (is (= 2 (count (tagged raw 0x8019))))
    (is (no-dangling-references? raw))
    (is (= 2.75 (some-> (chemdraw/prop unit 0xa28) cdx/read-double)))
    (is (empty? (cdxml/export-warnings copied)))))

(deftest selection-retains-owned-chemistry
  (let [document (cdxml/read complex-source)
        selected (m/selected-document document #{[:nodes 1] [:nodes 2]})
        tree (chemdraw/write selected)
        restored (-> selected cdxml/write cdxml/read)]
    (is (= #{1 2} (set (keys (:nodes restored)))))
    (is (= #{1 2 51 52} (set (map :id (tagged tree 0x8004)))))
    (is (= 2 (count (tagged tree 0x8005))) "Retain the hidden attachment bond")
    (is (empty? (tagged tree 0x800d)))
    (is (= "retained" (get-in (first (tagged tree 0x8003)) [:xml :attrs "custom"])))
    (is (no-dangling-references? tree))))

(deftest insertion-preserves-subtrees-resources-and-identities
  (let [fragment (cdxml/read complex-source)
        [once first-selection] (m/append-document m/blank fragment [100 80])
        [twice second-selection] (m/append-document once fragment [300 80])
        tree (chemdraw/write twice)
        restored (-> tree cdx/write cdx/read chemdraw/read)
        xml-restored (-> twice cdxml/write cdxml/read)
        ids (remove zero? (map :id (source/objects tree)))
        labels (filter #(= "Ph" (:label %)) (vals (:nodes restored)))
        groups (map #(chemdraw/number-prop % 0x447 0) (filter #(chemdraw/prop % 0x447) (tagged tree 0x8004)))]
    (is (= 8 (count (:nodes restored)) (count (:nodes xml-restored))))
    (is (= (count ids) (count (set ids))))
    (is (= 12 (count (tagged tree 0x8004))))
    (is (= 2 (count (tagged tree 0x800d))))
    (is (= [257 257] (mapv #(chemdraw/number-prop % 0x603 0) (filter #(chemdraw/prop % 0x603) (tagged tree 0x8005)))))
    (is (= 2 (count (filter #(= 0x800d (:tag %)) (:children (first (:children tree)))))))
    (is (= 2 (count (set groups))))
    (is (= #{[150 130] [350 130]} (set (map :pos labels))))
    (is (= #{"Arial"} (set (mapcat #(map :font (:label-runs %)) labels))))
    (is (no-dangling-references? tree))
    (is (every? #(< (abs (- 0.8 (get-in % [:style :line-width]))) (/ 1 65536)) labels))
    (is (= tree (chemdraw/write (native/read (native/write twice)))))
    (let [selected (m/selected-document twice second-selection)
          moved (m/transform-selection selected #{} #(v/translate % [5 7]))
          moved-tree (chemdraw/write moved)
          moved-back (-> moved cdxml/write cdxml/read)]
      (is (= 4 (count (:nodes moved-back))))
      (is (= 6 (count (tagged moved-tree 0x8004))))
      (is (= 1 (count (tagged moved-tree 0x800d))))
      (is (no-dangling-references? moved-tree))
      (is (= [355 137] (:pos (first (filter #(= "Ph" (:label %)) (vals (:nodes moved-back))))))))))

(deftest composition-preserves-typed-object-tags-and-their-placement
  (let [source-text (fs/readFileSync "test/fixtures/transfer/typed-object-tags.cdxml" "utf8")
        document (cdxml/read source-text)
        raw-tree #(cdx/read (chemdraw/write-binary %))
        reopen #(chemdraw/read (raw-tree %))
        offset [71 96]
        tag-records (fn [tree parent]
                      (->> (tagged tree 0x8004)
                           (filter #(= parent (:id %)))
                           first :children
                           (filter #(= 0x8011 (:tag %)))
                           (map (juxt #(text/decode (chemdraw/prop % 0x8) 65001) identity))
                           (into {})))
        check-tags (fn [tree parent expected relative]
                     (let [{:strs [sample runs response]} (tag-records tree parent)]
                       (is (= "Survey μ3 & Å\nvalidated" (text/decode (chemdraw/prop sample 0xd05) 65001)))
                       (is (= [1] (chemdraw/prop sample 0xd03)))
                       (is (= -17 (cdx/integer (chemdraw/prop runs 0xd05) true)))
                       (is (= [0] (chemdraw/prop runs 0xd03)))
                       (is (= 0.71875 (cdx/read-double (chemdraw/prop response 0xd05))))
                       (is (= expected (cdx/read-point (chemdraw/prop sample 0xd08))
                              (cdx/read-point (chemdraw/prop (first (:children sample)) 0x200))))
                       (is (= [3 8] (cdx/read-point (chemdraw/prop runs 0xd08))))
                       (is (< (v/distance relative (cdx/read-point (chemdraw/prop (first (:children runs)) 0x200))) 0.00002))))]
    (is (empty? (chemdraw/export-warnings document)))
    (check-tags (raw-tree document) 3 [85 90] [79.5 78.1])
    (let [binary (reopen document)
          xml (cdxml/write binary)
          roundtrip (cdxml/read xml)]
      (is (str/includes? xml "Value=\"Survey μ3 &amp; Å&#10;validated\""))
      (is (empty? (cdxml/export-warnings binary)))
      (check-tags (raw-tree roundtrip) 3 [85 90] [79.5 78.1])
      (doseq [incoming [document binary]]
        (let [[combined copied ids] (m/append-document document incoming offset)
              copied-atom (ids [:nodes 3])
              translated [7 -4]
              adjusted (m/transform-selection combined copied #(v/translate % translated))
              tree (raw-tree combined)]
          (check-tags tree 3 [85 90] [79.5 78.1])
          (check-tags tree copied-atom [156 186] [150.5 174.1])
          (check-tags (raw-tree adjusted) copied-atom [156 186] [157.5 170.1])
          (check-tags (raw-tree (cdxml/read (cdxml/write combined))) copied-atom [156 186] [150.5 174.1]))))
    (let [unknown-xml (str/replace-first source-text "TagType=\"String\"" "TagType=\"Unknown\"")
          unknown (cdxml/read unknown-xml)
          sample-path (into (get-in document [:nodes 3 :cdx-path]) [:children 1 :properties 0xd05])
          name-path (conj (pop sample-path) 0x8)
          invalid (-> (raw-tree document) (assoc-in sample-path [1 2]) cdx/write cdx/read chemdraw/read)
          legacy (-> (raw-tree document)
                     (update-in name-path #(into [0 0] %))
                     (update-in sample-path #(into [0 0] %))
                     cdx/write cdx/read chemdraw/read)]
      (is (= unknown-xml (cdxml/write unknown)))
      (is (some #{"CDX omits fields on CDXML objecttag records (Value)."} (chemdraw/export-warnings unknown)))
      (is (str/includes? (cdxml/write legacy) "Name=\"sample\""))
      (is (str/includes? (cdxml/write legacy) "Value=\"Survey μ3 &amp; Å&#10;validated\""))
      (is (= (text/utf8 "sample") (get-in (raw-tree legacy) name-path)))
      (is (= [1 2] (get-in (raw-tree invalid) sample-path)))
      (is (some #(str/includes? % "1 unmapped binary properties") (cdxml/export-warnings invalid))))))

(deftest binary-retains-specimen-settings-and-native-atom-flags
  (let [xml (fs/readFileSync "test/fixtures/native/specimen-resaved.cdxml" "utf8")
        document (cdxml/read xml)
        tree (cdx/read (chemdraw/write-binary document))
        props (:properties tree)
        copied (cdxml/write (chemdraw/read tree))
        tags [0x44a 0x828 0x829 0x82a 0x82b 0x82c 0x82d 0x82e 0x832 0x901 0x902 0xc09 0xc0a 0xc0b 0xc0c]
        without-settings #(apply dissoc % (conj tags 0x448))]
    (is (= 39 (count (filter #(and (= 0x8004 (:tag %)) (contains? (:properties %) 0x448)) (source/objects tree)))))
    (is (= 39 (count (re-seq #"NeedsClean=\"yes\"" copied))))
    (is (= [[0] [1] [1] [1] [40] [10] [1] [0] [0] (cdx/point [0 0]) (cdx/point [0 0])
            [0] [0] [1 0] [0 0 40 35 41]]
           (mapv props tags)))
    (is (not-any? #(str/starts-with? % "CDX omits") (chemdraw/export-warnings document)))
    (letfn [(xml-only [node]
              (cond-> (update node :properties without-settings)
                (:xml node) (update-in [:xml :properties] without-settings)
                (seq (:children node)) (update :children #(mapv xml-only %))))]
      (let [legacy (-> document (update-in [:cdx-source :tree] xml-only) native/write native/read)]
        (is (= tree (cdx/read (chemdraw/write-binary legacy))))
        (is (not-any? #(str/starts-with? % "CDX omits") (chemdraw/export-warnings legacy)))))
    (doseq [[field value] [["AminoAcidTermini" "HOH NH2COOH"] ["RxnAutonumberStyle" "Arabic Alpha"]
                           ["ResidueWrapCount" "47"] ["ResidueZigZag" "no"] ["WindowSize" "560 420"]]]
      (let [original (cdxml/read (str/replace-first xml (re-pattern (str field "=\"[^\"]*\"")) (str field "=\"" value "\"")))
            restored (-> original chemdraw/write-binary cdx/read chemdraw/read cdxml/write)]
        (is (str/includes? restored (str field "=\"" value "\"")))))))

(deftest binary-xml-losses-follow-the-retained-artwork
  (let [xml "<CDXML><page><fragment id='10'><n id='2' p='50 75' ReviewFlag='A'><fixtureOverlay/></n><n id='3' p='65 75' ReviewFlag='B'/><b id='4' B='2' E='3'/></fragment><fragment id='20'><n id='5' p='90 75'/><n id='6' p='105 75'/><b id='7' B='5' E='6'/></fragment></page></CDXML>"
        document (cdxml/read xml)
        fields "CDX omits atom fields (ReviewFlag ×2)."
        object "CDX omits unsupported CDXML elements (fixtureOverlay)."
        notices #(filterv (fn [warning] (str/starts-with? warning "CDX omits")) (chemdraw/export-warnings %))
        affected (m/molecular-items document (m/component document 2))
        unaffected (m/molecular-items document (m/component document 5))
        [combined _ ids] (m/append-document m/blank document [0 50])
        copied-clean (m/molecular-items combined (m/component combined (ids [:nodes 5])))
        edited (m/delete-selection document affected)
        binary (-> document chemdraw/write-binary cdx/read chemdraw/read)]
    (is (= [fields object] (notices document) (notices combined)))
    (is (= [fields object] (notices (m/copy-document document affected))))
    (is (every? empty? (map notices [edited (m/copy-document document unaffected)
                                    (m/copy-document combined copied-clean) binary])))
    (is (str/includes? (cdxml/write (m/copy-document document affected)) "fixtureOverlay"))
    (is (str/includes? (cdxml/write combined) "ReviewFlag=\"A\""))
    (is (not (str/includes? (cdxml/write binary) "ReviewFlag")))))

(deftest composition-preserves-native-palette-indices-and-channel-precision
  (let [host-color [12345 23456 34567]
        incoming-color [12349 23460 34568]
        authored-color [(* 17 257) (* 34 257) (* 51 257)]
        sample-drawing (fn [sample label]
                         (cdxml/read
                          (str "<CDXML><fonttable><font id='3' name='Helvetica'/></fonttable><colortable>"
                               "<color r='1' g='1' b='1'/><color r='0' g='0' b='0'/>"
                               (let [[r g b] (map #(/ % 65535) sample)]
                                 (str "<color r='" r "' g='" g "' b='" b "'/>"))
                               "</colortable><page id='10'><fragment id='11'><n id='1' p='40 40'/>"
                               "<n id='2' p='60 40'/><n id='3' p='80 40'/>"
                               "<b id='4' B='1' E='2' color='3'/><b id='5' B='2' E='3' color='4'/></fragment>"
                               "<t id='6' p='40 62'><s font='3' face='0' size='10' color='4'>" label "</s>"
                               "<s font='3' face='1' size='10' color='3'>black</s>"
                               "<s font='3' face='0' size='10' color='2'>white</s></t></page></CDXML>")))
        host (sample-drawing host-color "Host")
        incoming (sample-drawing incoming-color "Inserted")
        binary-drawing (fn [document] (cdx/read (chemdraw/write-binary document)))
        xml-drawing (fn [document] (get-in (cdxml/read (cdxml/write document)) [:cdx-source :tree]))
        exact-colors (fn [tree]
                       (mapv (fn [rgb] (mapv #(cdx/integer % false) (partition 2 rgb)))
                             (partition 6 (drop 2 (chemdraw/prop tree 0x300)))))]
    (doseq [fragment [incoming (chemdraw/read (binary-drawing incoming))]
            :let [[combined _ ids] (m/append-document host fragment [10 90])
                  combined (assoc-in combined [:bonds 4 :style :color] "#112233")]
            tree [(binary-drawing combined) (xml-drawing combined)]]
      (let [bonds (into {} (map (juxt :id identity)) (tagged tree 0x8005))
            caption (first (filter #(= (ids [:objects 6]) (:id %)) (tagged tree 0x8006)))
            runs (chemdraw/prop caption 0x700)]
        (is (= [[65535 65535 65535] [0 0 0] host-color incoming-color authored-color] (exact-colors tree)))
        (is (= [6 4 3 5] (mapv #(chemdraw/number-prop (bonds %) 0x301 -1)
                                 [4 5 (ids [:bonds 4]) (ids [:bonds 5])])))
        (is (= [5 3 2] (mapv #(cdx/integer (subvec runs % (+ % 2)) false) [10 20 30])))))))

(deftest inserted-colour-rows-keep-the-original-cdxml-fractions
  (let [rgb {"r" "0.123456789" "g" "0.4500" "b" "0.87654321"}
        fragment (cdxml/read
                  (str "<CDXML><colortable><color r='1' g='1' b='1'/><color r='0' g='0' b='0'/>"
                       "<color r='0.123456789' g='0.4500' b='0.87654321'><!-- original swatch --></color>"
                       "</colortable><page id='20'><fragment id='15'><n id='1' p='30 40'/>"
                       "<n id='2' p='50 40'/><b id='3' B='1' E='2' color='4'/></fragment></page></CDXML>"))
        [first-copy] (m/append-document m/blank fragment [20 0])
        [two-copies] (m/append-document first-copy fragment [70 0])
        [nested] (m/append-document m/blank two-copies [0 65])
        get-table (fn [tree] (first (cdxml/children (:xml tree) "colortable")))]
    (doseq [document [first-copy two-copies nested]]
      (let [xml (cdxml/write document)
            reopened (get-in (cdxml/read xml) [:cdx-source :tree])
            table (vec (cdxml/children (get-table reopened) "color"))
            binary (cdx/read (chemdraw/write-binary document))]
        (is (= 3 (count table)))
        (is (= rgb (:attrs (last table))))
        (is (str/includes? xml "<!-- original swatch -->"))
        (is (= (chemdraw/prop reopened 0x300) (chemdraw/prop binary 0x300)))
        (is (every? #(= 4 (chemdraw/number-prop % 0x301 -1)) (tagged reopened 0x8005)))))))

(deftest implicit-foreground-and-background-survive-colour-edits-and-insertion
  (let [artwork "<page id='20'><fragment id='15'><n id='1' p='30 40'/><n id='2' p='52 40'/>
                 <n id='3' p='74 40'/><b id='4' B='1' E='2' color='2'/><b id='5' B='2' E='3' color='3'/>
                 </fragment><t id='6' p='30 60'><s color='2'>White</s><s color='3'> Black</s></t></page>"
        xml (str "<CDXML>" artwork "</CDXML>")
        implicit (cdxml/read xml)
        no-table-cdx (-> (chemdraw/write implicit) (update :properties dissoc 0x300) cdx/write cdx/read chemdraw/read)
        explicit (cdxml/read (str "<CDXML><colortable><color r='1' g='0' b='0'/><color r='0' g='0' b='1'/>"
                                  "</colortable>" artwork "</CDXML>"))
        round-trips (fn [doc] [(-> doc cdxml/write cdxml/read) (-> doc chemdraw/write-binary cdx/read chemdraw/read)])
        bond-colours (fn [doc ids] (mapv #(get-in doc [:bonds % :style :color]) ids))
        caption-colours (fn [doc id] (mapv :color (get-in doc [:objects id :runs])))]
    (is (= xml (cdxml/write implicit)))
    (doseq [incoming [implicit no-table-cdx]]
      (is (= ["#ffffff" "#000000"] (bond-colours incoming [4 5])))
      (is (= ["#ffffff" "#000000"] (caption-colours incoming 6)))
      (let [recoloured (assoc-in incoming [:bonds 5 :style :color] "#21773f")]
        (doseq [restored (round-trips recoloured)]
          (is (= ["#ffffff" "#21773f"] (bond-colours restored [4 5])))
          (is (= ["#ffffff" "#000000"] (caption-colours restored 6)))))
      (doseq [[host fragment host-colours imported-colours]
              [[explicit incoming ["#ff0000" "#0000ff"] ["#ffffff" "#000000"]]
               [incoming explicit ["#ffffff" "#000000"] ["#ff0000" "#0000ff"]]]
              :let [[combined _ ids] (m/append-document host fragment [140 0])]
              restored (round-trips combined)]
        (is (= host-colours (bond-colours restored [4 5])))
        (is (= host-colours (caption-colours restored 6)))
        (is (= imported-colours (bond-colours restored (map ids [[:bonds 4] [:bonds 5]]))))
        (is (= imported-colours (caption-colours restored (ids [:objects 6]))))))))

(deftest inserting-a-differently-styled-source-preserves-its-artwork
  (let [fixture (first (filter #(= "combined-document-styles" (:id %)) (visual/cases)))
        [host incoming] (mapv #(cdxml/read (:text %)) (take 2 (:commands fixture)))
        caption-path (get-in incoming [:objects 7 :cdx-path])
        no-runs (into [0 0] (.encode (js/TextEncoder.) "Imported style"))
        binary-incoming (-> (chemdraw/write incoming) (assoc-in (conj caption-path :properties 0x700) no-runs)
                            cdx/write cdx/read chemdraw/read)]
    (is (= (get-in host [:cdx-source :tree :xml-original]) (cdxml/write host)))
    (doseq [fragment [incoming binary-incoming]
            :let [[document _ ids] (m/append-document host fragment [152 49])
                  xml (cdxml/write document)
                  tree (chemdraw/write document)
                  oxygen (ids [:nodes 3])
                  imported-arrow (ids [:objects 6])
                  imported-caption (ids [:objects 7])
                  label-pos (:pos (drawing/label-layout document oxygen))]]
      (is (no-dangling-references? tree))
      (doseq [restored [(cdxml/read xml) (-> tree cdx/write cdx/read chemdraw/read)]]
        (is (= (:style host) (:style restored)))
        (is (= (m/components document) (m/components restored)))
        (doseq [id (keys (:bonds document))]
          (is (= (drawing/bond document id) (drawing/bond restored id)) (str "Bond " id)))
        (is (= (drawing/object document imported-arrow) (drawing/object restored imported-arrow)))
        (doseq [id [4 imported-caption]]
          (is (= (nth (drawing/object document id) 2) (nth (drawing/object restored id) 2)) (str "Caption " id)))
        (let [{:keys [runs pos]} (drawing/label-layout restored oxygen)]
          (is (= "OH" (apply str (map :text runs))))
          (is (every? #(= ["Arial" 12 "#21773f"] ((juxt :font :size :color) %)) runs))
          (is (< (v/distance label-pos pos) 0.00002)))))))

(deftest text-runs-keep-local-inherited-style-when-composed
  (let [xml (fs/readFileSync "test/fixtures/transfer/inherited-caption-styles.cdxml" "utf8")
        incoming (cdxml/read xml)
        receiving (cdxml/read "<CDXML CaptionFont='9' CaptionSize='20'>
                                  <fonttable><font id='9' name='Helvetica'/></fonttable>
                                  <colortable><color r='1' g='1' b='1'/><color r='0' g='0' b='0'/>
                                              <color r='0' g='0' b='1'/></colortable>
                                  <page id='80'><t id='4' p='20 30'><s>Receiving caption</s></t></page>
                                </CDXML>")
        [combined _ ids] (m/append-document receiving incoming [100 55])
        binary #(-> % chemdraw/write-binary cdx/read chemdraw/read)
        appearance #(mapv (juxt :text :font :size :face :color) %)
        check (fn [document atom labels]
                (is (= [["OH" "Courier New" 13 0 "#21773f"]]
                       (appearance (get-in document [:nodes atom :label-runs]))))
                (is (= [[["Local caption" "Courier New" 16 1 "#21773f"]]
                        [["Explicit" "Courier New" 12 2 "#e54438"] [" local" "Courier New" 16 1 "#21773f"]]
                        [["Root caption" "Arial" 10 0 "#000000"]]]
                       (mapv #(appearance (get-in document [:objects % :runs])) labels))))]
    (is (= xml (cdxml/write incoming)))
    (check incoming 2 [4 5 6])
    (check (binary incoming) 2 [4 5 6])
    (doseq [reopened [(-> combined cdxml/write cdxml/read) (binary combined) (-> combined native/write native/read)]]
      (check reopened (ids [:nodes 2]) (mapv #(ids [:objects %]) [4 5 6]))
      (is (= [["Receiving caption" "Helvetica" 20 0 "#000000"]] (appearance (get-in reopened [:objects 4 :runs])))))))

(deftest deletion-and-new-atoms-do-not-leave-references
  (let [document (cdxml/read complex-source)
        selected (m/selected-document document #{[:nodes 1] [:nodes 2]})
        [extended atom-id] (m/add-atom selected [90 50])
        extended (m/connect extended 2 atom-id)
        roundtrip (-> extended cdxml/write cdxml/read)
        deleted (m/delete-selection document #{[:nodes 1]})
        tree (chemdraw/write deleted)]
    (is (= 3 (count (:nodes roundtrip))))
    (is (= 2 (count (:bonds roundtrip))))
    (is (empty? (filter #(#{1 51 52} (:id %)) (tagged tree 0x8004))))
    (is (no-dangling-references? tree))))

(deftest splits-edited-source-tables-with-their-local-style
  (let [read-chain (fn [attrs tail]
                     (cdxml/read
                      (str "<CDXML><page id='100'><group id='90'>"
                           "<fragment id='20' LineWidth='1.35' color='1' Z='7' BoundingBox='20 29 94 31'" attrs ">"
                           "<n id='1' p='20 30'/><n id='2' p='35 30'/><n id='3' p='50 30'/>"
                           "<n id='4' p='65 30'/><n id='5' p='80 30'/><n id='6' p='95 30'/>"
                           "<b id='11' B='1' E='2'/><b id='12' B='2' E='3'/><b id='13' B='3' E='4'/>"
                           "<b id='14' B='4' E='5'/>" tail "</fragment></group></page></CDXML>")))
        tail "<b id='15' B='5' E='6'/>"
        cut #(m/delete-selection % #{[:nodes 3]})
        edited (cut (read-chain "" tail))
        tree (chemdraw/write edited)
        [group] (tagged tree 0x8002)
        tables (tagged tree 0x8003)
        atom-ids #(set (map :id (tagged % 0x8004)))
        opaque (chemdraw/write (cut (read-chain " custom='retained'" tail)))
        disconnected (chemdraw/write (cut (read-chain "" "<n id='7' p='110 30' Element='8'/>")))]
    (is (= [#{1 2} #{4 5 6}] (mapv atom-ids tables)))
    (is (= 20 (:id (first tables))))
    (is (= (set (map :id tables)) (set (map :id (:children group)))))
    (doseq [table tables]
      (is (= (cdx/coordinate 1.35) (get-in table [:properties 0x807])))
      (is (= (cdx/bytes 1 2) (get-in table [:properties 0x301])))
      (is (nil? (get-in table [:properties 0x204]))))
    (is (no-dangling-references? tree))
    (is (= #{#{1 2} #{4 5 6}} (set (m/components (cdxml/read (cdxml/write edited))))))
    (is (= #{20} (:unsplit-fragments opaque)))
    (is (= "retained" (get-in (first (tagged opaque 0x8003)) [:xml :attrs "custom"])))
    (is (= 1 (count (tagged disconnected 0x8003))))))

(deftest diagnoses-fragment-metadata-that-blocks-a-split-reaction-export
  (let [source (fs/readFileSync "test/fixtures/transfer/intermediate-edit.cdxml" "utf8")
        edited (-> (str/replace source "<fragment id=\"47\">" "<fragment id=\"47\" custom=\"retained\">")
                   cdxml/read (m/delete-selection #{[:bonds 44]}))]
    (is (thrown-with-msg? js/Error #"Independent ChemDraw metadata prevents splitting"
                          (cdxml/write edited)))
    (is (= (set (m/components edited)) (set (m/components (native/read (native/write edited))))))))

(deftest splits-and-rejoins-a-source-table-with-scalar-object-tags
  (let [source (fs/readFileSync "test/fixtures/native/tagged-intermediate.cdxml" "utf8")
        imported (cdxml/read source)
        binary #(-> % chemdraw/write-binary cdx/read chemdraw/read)
        tagged-table (fn [tree id] (some #(when (= id (:id %)) %) (tagged tree 0x8003)))
        batch-tag (fn [tree] (some #(when (chemdraw/named-tag? (text/utf8 "sample-batch") %) %)
                                   (tagged tree 0x8011)))
        atom-ids (fn [fragment] (set (map :id (tagged fragment 0x8004))))
        preserved (fn [tree]
                    (let [tag (batch-tag tree)]
                      (is (some #{(:id tag)} (map :id (:children (tagged-table tree 47)))))
                      (is (= "Batch E-17" (text/decode (chemdraw/prop tag 0xd05) 65001)))
                      (is (= 1 (count (filter #(chemdraw/named-tag? (text/utf8 "sample-batch") %) (tagged tree 0x8011)))))))]
    (doseq [input [imported (binary imported)]]
      (let [cut (m/delete-selection input #{[:bonds 44]})
            tree (chemdraw/write cut)]
        (is (nil? (:unsplit-fragments tree)))
        (is (no-dangling-references? tree))
        (doseq [reopened [(cdxml/read (cdxml/write cut)) (binary cut)]]
          (let [tree (chemdraw/write reopened)
                [first-step second-step] (first (vals (:schemes reopened)))
                pieces (set (map set (:products first-step)))]
            (is (= #{#{13 14 15 16 17 18} #{43}} pieces))
            (is (= pieces (set (map set (:reactants second-step)))))
            (is (= #{13 14 15 16 17 18} (atom-ids (tagged-table tree 47))))
            (preserved tree)
            (let [joined (-> reopened (m/connect 13 43) (m/reconcile-schemes reopened) chemdraw/write)]
              (is (no-dangling-references? joined))
              (is (= #{13 14 15 16 17 18 43} (atom-ids (tagged-table joined 47))))
              (preserved joined))))))
    (let [special (-> (str/replace source "sample-batch" "/CS/CD/assign")
                      cdxml/read (m/delete-selection #{[:bonds 44]}))]
      (is (thrown-with-msg? js/Error #"Independent ChemDraw metadata prevents splitting"
                            (cdxml/write special))))))

(deftest portable-selection-does-not-embed-unselected-source
  (let [selected (m/selected-document (cdxml/read complex-source) #{[:nodes 4] [:nodes 5]})
        portable (native/write selected)
        restored (native/read portable)
        tree (chemdraw/write restored)]
    (is (= #{4 5} (set (keys (:nodes restored)))))
    (is (not (.includes portable "Ph")))
    (is (not (.includes portable "caption")))
    (is (not (.includes portable "xml-original")))
    (is (not (.includes portable "unselected-payload")))
    (is (= #{4 5} (set (map :id (tagged tree 0x8004)))))
    (is (no-dangling-references? tree))))

(deftest native-selection-keeps-object-metadata-without-source-document-provenance
  (let [original (str "<!--before-source--><?source-meta after-prolog?>"
                      (-> complex-source
                          (str/replace "<CDXML" "<CDXML CreationUserName='source-author' Comment='source-comment'")
                          (str/replace "<page id='100'" "<page id='100' Name='source-page' Comment='page-comment'")
                          (str/replace "<fragment id='20'" "<fragment id='20' Comment='selected-fragment'"))
                      "<!--after-source-->")
        document (cdxml/read original)
        selection #{[:nodes 4] [:nodes 5]}
        full-save (-> document (m/style-items #{[:bonds 6]} {:line-width 1.2}) cdxml/write)
        source-markers ["before-source" "after-prolog" "source-author" "source-comment"
                        "source-page" "page-comment" "after-source" "unselected-payload"]]
    (is (= original (cdxml/write document)))
    (is (every? #(str/includes? full-save %) source-markers))
    (doseq [items [selection (m/all-items document)]]
      (let [selected (m/copy-document document items)
            outputs [(cdxml/write-for-transfer selected) (native/write selected) (svg/write selected)]]
        (doseq [output outputs]
          (is (str/includes? output "selected-fragment"))
          (is (not-any? #(str/includes? output %) source-markers)))))
    (let [original-tree (get-in document [:cdx-source :tree])
          author (into [0 0] (text/utf8 "binary-author"))
          binary (-> (assoc-in original-tree [:properties 0x1] author)
                     cdx/write cdx/read chemdraw/read)
          kept (-> binary (m/copy-document selection) chemdraw/write-binary cdx/read)
          restored (chemdraw/read kept)]
      (is (= author (get-in (chemdraw/write binary) [:properties 0x1])))
      (is (not-any? (:properties kept) [0x1 0x9]))
      (is (not-any? (:properties (first (tagged kept 0x8001))) [0x8 0x9]))
      (is (= (into [0 0] (text/utf8 "selected-fragment")) (get-in (first (tagged kept 0x8003)) [:properties 0x9])))
      (is (= #{4 5} (set (keys (:nodes restored)))))
      (is (= #{6} (set (keys (:bonds restored)))))
      (is (= (:style document) (:style restored))))))

(deftest local-reference-composition
  (when-let [path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [document (-> (fs/readFileSync path) cdx/read chemdraw/read)
          [copied selection] (m/append-document m/blank document [40 40])
          tree (chemdraw/write copied)
          original (get-in document [:cdx-source :tree])
          restored (-> tree cdx/write cdx/read chemdraw/read)]
      (is (= (count (:nodes document)) (count (:nodes restored))))
      (is (= (count (:bonds document)) (count (:bonds restored))))
      (doseq [tag [0x8003 0x8004 0x8005 0x800d 0x800e]]
        (is (= (count (tagged original tag)) (count (tagged tree tag))) (str "Retain raw objects " tag)))
      (is (no-dangling-references? tree))
      (is (= selection (m/all-items copied))))))
