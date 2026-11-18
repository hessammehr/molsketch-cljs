(ns molsketch-cljs.cdx-stereo-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-stereo :as stereo]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn binary-reopen [document]
  (-> document chemdraw/write cdx/write cdx/read chemdraw/read))

(deftest mixed-v3000-groups-survive-both-chemdraw-codecs
  (async done
    (let [records (molfile/sdf-records (fs/readFileSync "test/fixtures/transfer/enhanced-stereo.sdf" "utf8"))
          document (chemistry/combine-records (mapv chemistry/display-mol records))
          binary (binary-reopen document)
          xml (cdxml/read (cdxml/write document))]
      (is (= (m/stereo-groups document) (m/stereo-groups binary) (m/stereo-groups xml)))
      (is (empty? (chemdraw/export-warnings document)))
      (is (empty? (cdxml/export-warnings document)))
      (-> (js/Promise.all #js [(chemistry/write-smiles document)
                              (chemistry/write-smiles binary)
                              (chemistry/write-smiles xml)])
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-lactic-acid-mixture-and-duplicate
  (async done
    (let [text (fs/readFileSync "test/fixtures/native/enhanced-lactic-acid.cdxml" "utf8")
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
  (let [text (fs/readFileSync "test/fixtures/native/enhanced-lactic-acid.cdxml" "utf8")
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
  (let [text (fs/readFileSync "test/fixtures/native/enhanced-lactic-acid.cdxml" "utf8")
        conflicting (str/replace text "id=\"6\"" "id=\"6\" EnhancedStereoType=\"And\" EnhancedStereoGroupNum=\"1\"")
        document (cdxml/read conflicting)]
    (is (empty? (m/stereo-groups document)))
    (is (= #{3 6} (set (map :object (filter #(= :enhanced-stereo (:feature %)) (:warnings document))))))
    (is (= conflicting (cdxml/write document)))))

(deftest wire-numbers-reserve-opaque-memberships-and-stay-in-range
  (let [opaque {:id 1 :tag 0x8004 :properties {0x446 [3] 0x447 [255 255] 0x42e []}}
        fragment {:tag 0x8003 :id 10 :children [opaque {:id 2 :tag 0x8004} {:id 3 :tag 0x8004}]}
        generated (stereo/write-fragment fragment {2 [:and 65535] 3 [:and 70001]})
        imported {:tag 0x8003 :id 20 :children [(assoc opaque :id 4)]}]
    (is (= opaque (first (:children generated))))
    (is (= [[:and 65535] [:and 1] [:and 2]] (mapv stereo/native-group (:children generated))))
    (is (= {[3 65535] 1} (source/stereo-group-map fragment imported)))))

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
                     (is (empty? (chemdraw/stereo-warnings tree)))
                     (is (= {[:or 1] #{2 6}} (m/stereo-groups restored)))
                     (is (= {[:or 1] #{2}} (m/stereo-groups (binary-reopen selection))))
                     (is (seq (chemdraw/stereo-warnings (chemdraw/write separately-grouped))))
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
