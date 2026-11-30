(ns molsketch-cljs.cdx-stereo-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-stereo :as stereo]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.stereo-labels :as labels]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.emf-test :refer [records record-text]]
            ["fs" :as fs]))

(defn binary-reopen [document]
  (-> document chemdraw/write cdx/write cdx/read chemdraw/read))

(deftest decorative-bold-strokes-transfer-without-native-stereochemical-display
  (let [document (-> m/blank
                     (assoc :nodes {1 {:pos [45 57]} 2 {:pos [59 57]} 3 {:pos [73 60]}} :last-id 3)
                     (m/connect 1 2 {:display :bold :style {:line-width 1.25}})
                     (m/connect 2 3 {:order 2 :display :bold}))
        [single double] (sort (keys (:bonds document)))
        bond-record (fn [tree id] (some #(when (and (= 0x8005 (:tag %)) (= id (:id %))) %)
                                        (source/objects tree)))
        transfer-tree #(chemdraw/write-for-transfer %)
        raw (-> document chemdraw/write-binary cdx/read)
        original (bond-record raw single)
        restored (chemdraw/read raw)
        xml (cdxml/write-for-transfer document)
        read-xml (cdxml/read xml)
        edited (assoc-in restored [:style :bold-width] 2.65)
        changed (bond-record (transfer-tree edited) single)
        plain (bond-record (transfer-tree (m/edit-bond restored single {:display :solid})) single)
        manual (cdxml/read (str/replace-first xml #"LineWidth=\"2\"" "LineWidth=\"2.003\""))
        fine-width (cdx/read-coordinate (cdx/coordinate 2.617))
        fine-tree (transfer-tree (assoc-in document [:style :bold-width] fine-width))
        round-width (fn [object tag] (assoc-in object [:properties tag] (cdx/coordinate 2.62)))
        round-tree (fn round-tree [object]
                     (cond-> object
                       (= 0x8000 (:tag object)) (round-width 0x806)
                       (= single (:id object)) (round-width 0x807)
                       (seq (:children object)) (update :children #(mapv round-tree %))))
        rounded (chemdraw/read (round-tree fine-tree))
        native (cdxml/read (cdxml/write document))]
    (is (= [0 0] (get-in original [:properties 0x601])))
    (is (= (cdx/coordinate 2) (get-in original [:properties 0x807])))
    (is (= [5 0] (get-in (bond-record raw double) [:properties 0x601])))
    (doseq [copy [restored read-xml rounded]]
      (is (= :bold (get-in copy [:bonds single :display])))
      (is (= 1.25 (get-in copy [:bonds single :style :line-width])))
      (is (= :bold (get-in copy [:bonds double :display]))))
    (is (= :solid (get-in manual [:bonds single :display])))
    (is (= (cdx/read-coordinate (cdx/coordinate 2.003)) (get-in manual [:bonds single :style :line-width])))
    (is (= (cdx/coordinate 2.65) (get-in changed [:properties 0x807])))
    (is (= (cdx/coordinate 1.25) (get-in plain [:properties 0x807])))
    (is (= [0 0] (get-in plain [:properties 0x601])))
    (is (empty? (:children plain)))
    (is (= [5 0] (get-in (bond-record (transfer-tree native) single) [:properties 0x601])))
    (let [picked (m/copy-document restored #{[:bonds single]})
          [copied _ ids] (m/append-document (assoc-in m/blank [:style :bold-width] 4) picked [100 0])
          reopened (cdxml/read (cdxml/write-for-transfer copied))
          bond (get-in reopened [:bonds (ids [:bonds single])])]
      (is (= :bold (:display bond)))
      (is (= 1.25 (get-in bond [:style :line-width])))
      (is (= 2 (:bold-width (drawing/style reopened bond)))))))

(deftest native-bold-fused-route-retains-its-unspecified-stereochemistry
  (async done
    (let [fixture "test/fixtures/native/bold-fused-route"
          binary (-> (fs/readFileSync (str fixture ".cdx")) cdx/read chemdraw/read)
          markup (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))]
      (doseq [document [binary markup]]
        (is (= 21 (count (:nodes document))))
        (is (= 22 (count (:bonds document))))
        (is (= 2 (count (mapcat val (:schemes document)))))
        (is (not-any? :tetrahedral-order (vals (:nodes document))))
        (let [bold (filter #(= :bold (:display %)) (vals (:bonds document)))]
          (is (= 10 (count bold)))
          (is (every? #(= 2 (:bold-width (drawing/style document %))) bold))))
      (-> (js/Promise.all (into-array (map reaction-smiles/write [binary markup])))
          (.then (fn [identities]
                   (is (= (repeat 2 "C1CCC2CCCC2C1>>C1CCCCC1\nC1CCCCC1>>C1CCCCC1") (seq identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-tetrahedral-orders-survive-copy-and-chemical-export
  (async done
    (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/ordered-stereocentres.cdxml" "utf8"))
          identity "F[C@@](Cl)(Br)I.F[C@H](Cl)Br"
          [copied items ids] (m/append-document m/blank document [0 100])
          mirrored (arrange/reflect copied items :x)
          orders (fn [drawing] (into {} (keep (fn [id] (when-let [order (m/tetrahedral-order drawing id)]
                                                              [id order]))) (keys (:nodes drawing))))
          partial (m/selected-document document #{[:nodes 1] [:nodes 2] [:nodes 3]})
          edited (m/edit-bond document 5 {:order 2})
          copy-xml (cdxml/read (cdxml/write mirrored))
          resaved (cdxml/read (fs/readFileSync "test/fixtures/native/ordered-stereocentres-resaved.cdxml" "utf8"))]
      (is (= {2 [5 6 0 7] 9 [13 14 15 16]} (orders document)))
      (is (empty? (orders resaved)))
      (is (every? #(some (fn [line] (str/includes? line "ChemDraw 18 can clear stereochemistry")) (% document))
                  [chemdraw/export-warnings cdxml/export-warnings]))
      (is (not-any? m/wedged-atom (vals (:bonds copy-xml))))
      (is (= (mapv (fn [id] (if (zero? id) 0 (ids [:bonds id]))) [5 6 0 7])
             (m/tetrahedral-order copy-xml (ids [:nodes 2]))))
      (is (empty? (orders (cdxml/read (cdxml/write partial)))))
      (is (nil? (get-in edited [:nodes 2 :tetrahedral-order])))
      (is (nil? (m/tetrahedral-order (binary-reopen edited) 2)))
      (is (thrown-with-msg? js/Error #"clearer bond directions"
                            (molfile/write (assoc-in document [:nodes 1 :pos] (get-in document [:nodes 2 :pos])))))
      (-> (chemistry/export-ctfile mirrored :mol)
          (.then (fn [{:keys [text]}]
                   (is (= 2 (count (keep m/wedged-atom (vals (:bonds (molfile/read text)))))))
                   (js/Promise.all
                    (into-array (map chemistry/write-smiles
                                     [document (binary-reopen document) copy-xml
                                      (svg/read (svg/write mirrored)) (molfile/read text)])))))
          (.then (fn [identities] (is (= (repeat 5 identity) (seq identities))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-picked-bond-does-not-copy-a-truncated-native-stereo-order
  (let [source (fs/readFileSync "test/fixtures/transfer/ordered-stereocentres.cdxml" "utf8")
        marked (cdxml/read (str/replace-first source "id=\"5\"\n" "id=\"5\"\n Display=\"WedgeBegin\"\n"))
        picked (m/copy-document marked #{[:bonds 6]})]
    (is (= 2 (m/wedged-atom (get-in marked [:bonds 5]))))
    (is (nil? (get-in marked [:nodes 2 :tetrahedral-order])))
    (doseq [reopened [(binary-reopen picked) (cdxml/read (cdxml/write picked))]]
      (let [node (some #(when (= 2 (:id %)) %) (source/objects (get-in reopened [:cdx-source :tree])))]
        (is (= #{2 3} (set (keys (:nodes reopened)))))
        (is (= #{6} (set (keys (:bonds reopened)))))
        (is (nil? (get-in node [:properties 0x431])))
        (is (not-any? #(= :unsupported-chemistry (:kind %)) (:warnings reopened)))))))

(deftest chem-draw-cage-saves-retain-crossings-and-coupled-stereo
  (async done
    (let [load-xml #(cdxml/read (fs/readFileSync % "utf8"))
          source (load-xml "test/fixtures/transfer/cage-templates.cdxml")
          native [(-> (fs/readFileSync "test/fixtures/native/cage-templates-resaved.cdx") cdx/read chemdraw/read)
                  (load-xml "test/fixtures/native/cage-templates-resaved.cdxml")]
          crossings #(mapv (juxt :under :over) (drawing/bond-crossings %))
          topology #(into {} (map (fn [[id bond]] [id [(:nodes bond) (:order bond)]])) (:bonds %))
          identity "C12[C@@H]3[C@H]4C5[C@H]([C@@H]14)[C@H]2[C@@H]53.C1C2CC3CC1CC(C2)C3.C1CC2CCC1O2.c1ccc(N2C3CCCC2CC3)cc1"]
      (doseq [drawing native]
        (is (= 39 (count (:nodes drawing))))
        (is (= 48 (count (:bonds drawing))))
        (is (= [[60 67] [61 66]] (crossings source) (crossings drawing)))
        (is (= (topology source) (topology drawing)))
        (is (= 6 (count (filter (partial m/tetrahedral-order drawing) (keys (:nodes drawing))))))
        (is (not-any? m/wedged-atom (vals (:bonds drawing))))
        (is (every? (fn [[id {:keys [pos]}]]
                      (< (v/distance pos (get-in drawing [:nodes id :pos])) 0.007))
                    (:nodes source))))
      (-> (js/Promise.all
           (into-array (concat (map chemistry/write-smiles native)
                               [(-> (chemistry/export-ctfile (first native) :mol)
                                    (.then (comp chemistry/write-smiles molfile/read :text)))])))
          (.then (fn [results] (is (= (repeat 3 identity) (seq results))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest batch-inversion-shows-ordered-stereocentres
  (async done
    (let [original (cdxml/read (fs/readFileSync "test/fixtures/transfer/ordered-stereocentres.cdxml" "utf8"))
          ids (m/inversion-targets original (m/all-items original))]
      (is (= #{2 9} ids))
      (-> (chemistry/invert-stereocentres original ids)
          (.then (fn [inverted]
                   (is (= (update-vals (:nodes original) :pos) (update-vals (:nodes inverted) :pos)))
                   (is (= ids (set (keep m/wedged-atom (vals (:bonds inverted))))))
                   (js/Promise.all (into-array (map chemistry/write-smiles
                                                   [inverted (binary-reopen inverted)
                                                    (cdxml/read (cdxml/write-for-transfer inverted))])))))
          (.then (fn [smiles]
                   (is (= (repeat 3 "F[C@@H](Cl)Br.F[C@](Cl)(Br)I") (seq smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest optional-chemdraw-stereobonds-survive-native-coordinate-edits
  (async done
    (let [read-xml #(cdxml/read (fs/readFileSync % "utf8"))
          original (read-xml "test/fixtures/transfer/ordered-stereocentres.cdxml")
          authored (read-xml "test/fixtures/transfer/ordered-chemdraw.cdxml")
          saved [(read-xml "test/fixtures/native/ordered-chemdraw-resaved.cdxml")
                 (-> (fs/readFileSync "test/fixtures/native/ordered-chemdraw-resaved.cdx")
                     cdx/read chemdraw/read)]
          positions (fn [document] (update-vals (:nodes document) :pos))
          marks (fn [document] (into {} (keep (fn [[id bond]]
                                               (when-let [centre (m/wedged-atom bond)]
                                                 [id [centre (:display bond)]])))
                                     (:bonds document)))]
      (-> (chemistry/prepare-chemdraw-stereo original)
          (.then (fn [prepared]
                   (is (empty? (marks original)))
                   (is (= (positions original) (positions prepared) (positions authored)))
                   (is (= {6 [2 :wedge] 15 [9 :hash] 16 [9 :wedge]} (marks prepared) (marks authored)))
                   (is (not-any? :tetrahedral-order (vals (:nodes prepared))))
                   (doseq [native saved]
                     (let [shift (v/displacement (get-in authored [:nodes 1 :pos]) (get-in native [:nodes 1 :pos]))]
                       (is (> (v/len shift) 3))
                       (is (= (marks authored) (marks native)))
                       (is (= (set (keys (:nodes authored))) (set (keys (:nodes native)))))
                       (is (= {2 2, 9 2}
                              (into {} (keep (fn [{:keys [id] :as object}]
                                               (when (#{2 9} id)
                                                 [id (chemdraw/number-prop object 0x437 0)])))
                                    (source/objects (get-in native [:cdx-source :tree])))))
                       (is (every? (fn [[id pos]]
                                     (< (v/distance (v/translate pos shift) (get-in native [:nodes id :pos])) 0.008))
                                   (positions authored)))))
                   (js/Promise.all (into-array (map chemistry/write-smiles (into [original prepared authored] saved))))))
          (.then (fn [identities]
                   (is (= (repeat 5 "F[C@@](Cl)(Br)I.F[C@H](Cl)Br") (seq identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest only-the-current-stereo-preview-can-commit
  (let [original (cdxml/read (fs/readFileSync "test/fixtures/native/lactic-acid.cdxml" "utf8"))
        opened (editor/begin-stereo-edit (assoc (editor/create original) :selection #{[:nodes 3]}))
        older (js-obj)
        current (js-obj)
        pending (assoc-in opened [:stereo-edit :pending] current)
        updated (assoc-in original [:nodes 3 :stereo-group] [:and 17])
        preview (editor/finish-stereo-preview pending current updated nil)
        requested (editor/apply-stereo-preview pending)
        applied (editor/finish-stereo-preview requested current updated nil)
        failed (editor/finish-stereo-preview requested current nil "Invalid group number")
        cancelled (editor/dismiss-item-edit requested :stereo-edit)]
    (is (= pending (editor/finish-stereo-preview pending older updated nil)))
    (is (= original (editor/document preview)))
    (is (= updated (get-in preview [:stereo-edit :preview])))
    (is (= updated (editor/document (editor/apply-stereo-preview preview)) (editor/document applied)))
    (is (= original (editor/document (editor/undo applied))))
    (is (nil? (:stereo-edit applied)))
    (is (= "Invalid group number" (get-in failed [:stereo-edit :error])))
    (is (nil? (get-in failed [:stereo-edit :preview])))
    (is (= original (editor/document failed)))
    (is (= cancelled (editor/finish-stereo-preview cancelled current updated nil)))))

(deftest an-imported-group-can-be-renumbered-hidden-and-cleared
  (async done
    (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/lactic-acid.cdxml" "utf8"))
          selection #{[:nodes 3]}
          state (assoc (editor/create document) :selection selection :hover [:nodes 2])
          opened (editor/begin-stereo-edit state)
          draft (assoc (:stereo-edit opened) :number "17" :visibility :hide)
          editing (assoc opened :stereo-edit draft)]
      (is (= #{3} (:ids draft)))
      (is (= {:group "&2"} (editor/stereo-changes (assoc (:stereo-edit opened) :number ""))))
      (is (= {:group "or1"} (-> opened (editor/change-stereo-kind :or) :stereo-edit editor/stereo-changes)))
      (-> (chemistry/edit-stereo document (:ids draft) (editor/stereo-changes draft))
          (.then (fn [hidden]
                   (let [applied (editor/apply-stereo-result editing draft hidden)
                         undone (editor/undo applied)]
                     (is (= 1 (count (get-in applied [:history :past]))))
                     (is (= selection (:selection applied)))
                     (is (= document (editor/document undone)))
                     (is (= hidden (editor/document (editor/redo undone))))
                     (is (= state (editor/apply-stereo-result state draft hidden))))
                   (doseq [result [hidden (binary-reopen hidden) (cdxml/read (cdxml/write hidden))]]
                     (is (= {[:and 17] #{3}} (m/stereo-groups result)))
                     (is (true? (get-in result [:nodes 3 :stereo-label-hidden?])))
                     (is (empty? (drawing/stereo-label-layouts result))))
                   (-> (chemistry/edit-stereo hidden #{3} {:show-label true})
                       (.then (fn [shown]
                                (is (= "&17" (get-in (drawing/stereo-label-layouts shown) [3 :runs 0 :text])))
                                (chemistry/edit-stereo shown #{3} {:group "none"}))))))
          (.then (fn [cleared]
                   (doseq [result [cleared (binary-reopen cleared) (cdxml/read (cdxml/write cleared))]]
                     (is (empty? (m/stereo-groups result)))
                     (is (empty? (drawing/stereo-label-layouts result)))
                     (is (seq (filter #(= 3 (m/wedged-atom %)) (vals (:bonds result))))))
                   (chemistry/write-smiles cleared)))
          (.then (fn [smiles] (is (= "C[C@H](O)C(=O)O" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-stereo-label-follows-its-atom-and-respects-visibility
  (let [source (fs/readFileSync "test/fixtures/native/lactic-acid.cdxml" "utf8")
        document (cdxml/read source)
        label (get (drawing/stereo-label-layouts document) 3)
        native-svg (xml/parse (fs/readFileSync "test/fixtures/native/lactic-acid.svg" "utf8"))
        native-label (first (filter #(= "&1" (str/trim (.-textContent %))) (array-seq (.getElementsByTagName native-svg "text"))))
        transform (fn [node] (mapv js/Number (re-seq #"-?\d+(?:\.\d+)?" (.getAttribute node "transform"))))
        origin (subvec (transform (.item (.getElementsByTagName native-svg "path") 0)) 4)
        native-pos (v/displacement origin (subvec (transform native-label) 4))
        offset [12 8]
        moved (m/transform-selection document #{} #(v/translate % offset))
        rotated (m/transform-selection document #{} #(v/rotate-degrees % 90))
        hidden (cdxml/read (str/replace source "ShowAtomEnhancedStereo=\"yes\"" "ShowAtomEnhancedStereo=\"no\""))
        recoloured (m/style-items document #{[:nodes 3]} {:color "#21773F" :font-size 12})]
    (is (< (v/distance [267.06 398.47] (:pos label)) 0.00001))
    (is (< (v/distance native-pos (:pos label)) 0.001))
    (is (= "&1" (get-in label [:runs 0 :text])))
    (is (= 7.5 (get-in label [:runs 0 :size])))
    (is (every? #(< % 0.015) (map v/distance (:box label) [[267.38 393.10] [274.72 398.59]])))
    (is (= (m/stereo-groups document) (m/stereo-groups hidden)))
    (is (empty? (drawing/stereo-label-layouts hidden)))
    (is (nil? (get-in rotated [:nodes 3 :stereo-label :offset])))
    (is (= "#21773F" (get-in (drawing/stereo-label-layouts recoloured) [3 :runs 0 :color])))
    (is (= 9 (get-in (drawing/stereo-label-layouts recoloured) [3 :style :font-size])))
    (doseq [restored [(binary-reopen moved) (cdxml/read (cdxml/write moved)) (svg/read (svg/write moved))]
            :let [label-out (get (drawing/stereo-label-layouts restored) 3)]]
      (is (< (v/distance (v/translate (:pos label) offset) (:pos label-out)) 0.0001))
      (is (empty? (:objects restored)))
      (is (= "&1" (get-in label-out [:runs 0 :text]))))))

(deftest generated-stereo-labels-are-clear-and-export-as-vector-text
  (let [test-records (molfile/sdf-records (fs/readFileSync "test/fixtures/transfer/enhanced-stereo.sdf" "utf8"))
        document (chemistry/combine-records (mapv chemistry/display-mol test-records))
        annotations (vals (drawing/stereo-label-layouts document))
        boxes (vec (keep (fn [id] (let [{:keys [runs box]} (drawing/label-layout document id)] (when (seq runs) box)))
                         (keys (:nodes document))))
        polygons (for [[_ shape] (drawing/bond-artwork document)
                       primitive (drawing/bond-primitives shape)
                       [_ points] (crossings/ink primitive false)]
                   {:points points :extent (labels/ink-box points)})
        contents (fn [doc] (mapv #(get-in % [:runs 0 :text]) (vals (drawing/stereo-label-layouts doc))))
        metafile (keep (fn [[tag record]] (when (= tag 84) (record-text record))) (records (emf/write document)))
        expected {"abs" 1, "or1" 2, "&1" 2, "or2" 1}]
    (is (= expected (frequencies (contents document))))
    (is (every? (fn [annotation] (labels/clear? (:box annotation) 0.6
                                               (concat boxes (map :box (remove #{annotation} annotations))) polygons))
                annotations))
    (is (= expected (select-keys (frequencies metafile) (keys expected))))
    (doseq [restored [(binary-reopen document) (cdxml/read (cdxml/write document)) (svg/read (svg/write document))]]
      (is (= expected (frequencies (contents restored))))
      (is (= (m/stereo-groups document) (m/stereo-groups restored))))))

(deftest mixed-v3000-groups-survive-both-chemdraw-codecs
  (async done
    (let [records (molfile/sdf-records (fs/readFileSync "test/fixtures/transfer/enhanced-stereo.sdf" "utf8"))
          document (chemistry/combine-records (mapv chemistry/display-mol records))
          binary (binary-reopen document)
          xml (cdxml/read (cdxml/write document))]
      (is (= (m/stereo-groups document) (m/stereo-groups binary) (m/stereo-groups xml)))
      (let [data-warning ["ChemDraw export omits SDF record titles and fields. Save SDF or editable SVG to retain them."]]
        (is (= data-warning (chemdraw/export-warnings document)))
        (is (= data-warning (cdxml/export-warnings document))))
      (-> (js/Promise.all #js [(chemistry/write-smiles document)
                              (chemistry/write-smiles binary)
                              (chemistry/write-smiles xml)])
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-lactic-acid-mixture-and-duplicate
  (async done
    (let [text (fs/readFileSync "test/fixtures/native/lactic-acid.cdxml" "utf8")
          document (cdxml/read text)
          [twice _ ids] (m/append-document document document [120 0])
          edited (m/transform-selection twice #{[:nodes (ids [:nodes 3])]} #(v/translate % [2 1]))
          restored (binary-reopen edited)]
      (is (= text (cdxml/write document)))
      (is (= {[:and 1] #{3}} (m/stereo-groups document)))
      (is (= {[:and 1] #{3} [:and 2] #{(ids [:nodes 3])}} (m/stereo-groups restored)))
      (is (= (m/stereo-groups restored) (m/stereo-groups (cdxml/read (cdxml/write edited)))))
      (-> (chemistry/write-smiles document)
          (.then (fn [smiles] (is (= "C[C@H](O)C(=O)O |&1:1|" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-relative-group-numbers-are-scoped-to-the-connection-table
  (let [text (fs/readFileSync "test/fixtures/native/lactic-acid.cdxml" "utf8")
        fragment (second (re-find #"(?s)(<fragment.*?</fragment>)" text))
        other (str/replace fragment #"(id|B|E)=\"(\d+)\"" (fn [[_ attr number]] (str attr "=\"" (+ 100 (js/Number number)) "\"")))
        merged (str/replace text "</page>" (str other "\n</page>"))
        document (cdxml/read merged)
        edit (m/transform-selection document #{} #(v/translate % [1 4]))
        restored (binary-reopen edit)]
    (is (= {[:and 1] #{3} [:and 2] #{103}} (m/stereo-groups document) (m/stereo-groups restored)))
    (is (= 2 (count (filter #(= [:and 1] (stereo/native-group %)) (source/objects (chemdraw/write edit))))))
    (is (not-any? #(= :unsupported-chemistry (:kind %)) (:warnings restored)))))

(deftest partially-understood-native-group-stays-opaque
  (let [text (fs/readFileSync "test/fixtures/native/lactic-acid.cdxml" "utf8")
        conflicting (str/replace text "id=\"6\"" "id=\"6\" EnhancedStereoType=\"And\" EnhancedStereoGroupNum=\"1\"")
        document (cdxml/read conflicting)]
    (is (empty? (m/stereo-groups document)))
    (is (= #{3 6} (set (map :object (filter #(= :enhanced-stereo (:feature %)) (:warnings document))))))
    (is (= conflicting (cdxml/write document)))))

(deftest wire-numbers-reserve-opaque-memberships-and-stay-in-range
  (let [opaque {:id 1 :tag 0x8004 :properties {0x446 [4] 0x447 [255 255] 0x42e []}}
        fragment {:tag 0x8003 :id 10 :children [opaque {:id 2 :tag 0x8004} {:id 3 :tag 0x8004}]}
        generated (stereo/write-fragment fragment {2 [:and 65535] 3 [:and 70001]})
        imported {:tag 0x8003 :id 20 :children [(assoc opaque :id 4)]}]
    (is (= opaque (first (:children generated))))
    (is (= [[:and 65535] [:and 1] [:and 2]] (mapv stereo/native-group (:children generated))))
    (is (= {[4 65535] 1} (source/stereo-group-map fragment imported)))))

(deftest enhanced-stereo-wire-encoding-agrees-with-chemdraw
  (let [load #(cdx/read (fs/readFileSync (str "test/fixtures/" %)))
        native (load "native/authored-stereo-groups.cdx")
        legacy (load "transfer/authored-stereo-groups-legacy.cdx")
        expected {[:or 7] #{2 4} [:and 4] #{15}}
        marked-atoms (fn [tree] (filter stereo/native-group (source/objects tree)))
        wire (fn [tree] (into {} (map (fn [atom] [(:id atom) (get-in atom [:properties 0x446])])) (marked-atoms tree)))]
    (is (nil? (stereo/native-group {:properties {0x446 [1]}})))
    (is (= [:absolute] (stereo/native-group {:properties {0x446 [2]}})))
    (doseq [tree [native legacy]]
      (let [document (chemdraw/read tree)
            written (cdx/read (chemdraw/write-binary document))]
        (is (= expected (m/stereo-groups document) (m/stereo-groups (chemdraw/read written))))
        (is (= {2 [3] 4 [3] 15 [4]} (wire native) (wire written)))
        (is (= {"or7" 2 "&4" 1} (frequencies (map #(get-in % [:runs 0 :text]) (vals (drawing/stereo-label-layouts document))))))
        (is (= [stereo/marker-name stereo/marker-name stereo/marker-name]
               (mapv #(get-in % [:properties 0x8]) (filter stereo/marker? (source/objects written)))))))))

(deftest cdx-warns-about-large-native-group-numbers-without-altering-them
  (let [base (cdxml/read (fs/readFileSync "test/fixtures/transfer/authored-stereo-groups.cdxml" "utf8"))
        warned? (fn [warnings] (boolean (some #(str/includes? % "stereo group numbers above 127") warnings)))]
    (doseq [number [127 128 251]]
      (let [group [:or number]
            document (update base :nodes update-vals #(m/remap-atom-stereo % {[:or 7] group}))
            reopened (-> document chemdraw/write-binary cdx/read chemdraw/read)]
        (is (= (> number 127) (warned? (chemdraw/export-warnings document))))
        (is (false? (warned? (cdxml/export-warnings document))))
        (is (= #{2 4} (get (m/stereo-groups reopened) group)))))))

(deftest labelled-stereo-groups-survive-both-native-resaves
  (async done
    (let [load-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/authored-stereo-groups.cdxml") "utf8"))
          browser (load-xml "transfer")
          xml (load-xml "native")
          binary (-> (fs/readFileSync "test/fixtures/native/authored-stereo-groups.cdx") cdx/read chemdraw/read)
          group {[:or 7] #{2 4} [:and 4] #{15}}
          markers (fn [document] (into {} (map (fn [[id label]] [id (get-in label [:runs 0 :text])]))
                                       (drawing/stereo-label-layouts document)))]
      (doseq [document [browser binary xml]]
        (is (= group (m/stereo-groups document)))
        (is (= {2 "or7" 4 "or7" 15 "&4"} (markers document)))
        (is (= #{2 4 15} (set (keep m/wedged-atom (vals (:bonds document))))))
        (is (empty? (:objects document))))
      (doseq [id (keys (:nodes browser))]
        (is (< (v/distance (get-in browser [:nodes id :pos]) (get-in xml [:nodes id :pos])) 0.005)))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [browser binary xml])))
          (.then (fn [smiles]
                   (is (every? #{"CC[C@@H](Cl)[C@H](C)Br.C[C@H](O)Cl |o1:2,4,&1:8|"} (array-seq smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest linked-disconnected-centres-share-a-native-fragment
  (async done
    (let [smiles "F[C@H](Cl)Br.C[C@H](O)Cl |o1:1,5|"]
      (-> (chemistry/read-smiles smiles)
          (.then (fn [document]
                   (let [tree (chemdraw/write document)
                         restored (binary-reopen document)
                         [left] (m/components document)
                         [separately-grouped] (m/group-items document (m/molecular-items document left))
                         selection (m/selected-document document (m/molecular-items document left))]
                     (is (= 1 (count (stereo/fragments tree))))
                     (is (empty? (chemdraw/stereo-warnings document tree)))
                     (is (= {[:or 1] #{2 6}} (m/stereo-groups restored)))
                     (is (= {[:or 1] #{2}} (m/stereo-groups (binary-reopen selection))))
                     (is (seq (chemdraw/stereo-warnings separately-grouped (chemdraw/write separately-grouped))))
                     (js/Promise.all #js [(chemistry/canonical-smiles smiles) (chemistry/write-smiles restored)]))))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest condensing-a-stereocentre-keeps-its-native-membership
  (async done
    (let [smiles "F[C@H](Cl)CCC |o1:1|"]
      (-> (chemistry/read-smiles smiles)
          (.then (fn [document]
                   (let [[condensed label] (abbreviations/condense document #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]} "Stereo" 4)
                         restored (binary-reopen condensed)]
                     (is (= #{[:or 1]} (m/stereo-group-keys restored)))
                     (is (some? (get-in restored [:nodes label :abbreviation])))
                     (js/Promise.all #js [(chemistry/canonical-smiles smiles) (chemistry/write-smiles restored)]))))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
