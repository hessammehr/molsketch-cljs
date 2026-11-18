(ns molsketch-cljs.mol-sgroups-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def fixture "test/fixtures/transfer/ctfile-abbreviations.sdf")

(defn labels [document]
  (set (keep (fn [node] (when (:abbreviation node) (:label node))) (vals (:nodes document)))))

(deftest grouped-sdf-preserves-labels-chemistry-and-record-data
  (async done
    (let [text (fs/readFileSync fixture "utf8")
          [boc linker] (molfile/sdf-records text)
          boc-text (str (get-in boc [:mol-source :text]) "\n")
          expected "COCCOC.C[C@H](NC(=O)OC(C)(C)C)C(=O)O"]
      (-> (js/Promise.all #js [(transfer/read-text boc-text "boc.mol") (transfer/read-text text fixture)])
          (.then (fn [[single document]]
                   (let [moved (m/transform-selection document #{} #(v/translate % [35 25]))
                         sdf (chemistry/write-sdf moved)
                         rows (molfile/sdf-records sdf)
                         reopened (chemistry/combine-records (mapv chemistry/display-mol rows))
                         expanded (abbreviations/expand-all document)
                         xml (cdxml/read (cdxml/write moved))]
                     (is (= boc-text (chemistry/write-mol single)))
                     (is (= 7 (count (get-in single [:nodes 6 :abbreviation :nodes]))))
                     (is (= #{"Boc" "OCH2CH2O"} (labels document) (labels reopened) (labels xml)))
                     (is (= 2 (count (get-in (chemistry/display-mol linker) [:nodes 2 :abbreviation :ports]))))
                     (is (= 19 (count (:nodes expanded))))
                     (is (= ["N-Boc-L-alanine" "Ethylene glycol linker"] (mapv :name rows)))
                     (is (= ["Boc amino acid" "Two attachments"] (mapv #(get-in % [:properties "sample"]) rows)))
                     (is (= [1 0] (mapv :mol-chiral rows)))
                     (is (= document (svg/read (svg/write document))))
                     (js/Promise.all (into-array (map chemistry/write-smiles [document moved reopened expanded xml]))))))
          (.then (fn [results] (is (every? #{expected} (array-seq results))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest v3000-sgroup-uses-bond-ids-and-preserves-expanded-coordinates
  (let [[_ linker] (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        text (-> (get-in linker [:mol-source :text])
                 (str/replace #"(?m)^M  V30 1 1 1 2$" "M  V30 70 1 1 2")
                 (str/replace "XBONDS=(2 1 5)" "XBONDS=(2 70 5)"))
        original (molfile/read text)
        display (chemistry/read-mol text)
        expanded (abbreviations/expand-all display)
        axis (fn [mol] (sort (map :pos (vals (:nodes mol)))))
        normalized (chemistry/normalize-display original (get-in m/blank [:style :bond-length]))
        edited (assoc-in display [:nodes (first (abbreviations/expandable-ids display (m/all-items display))) :label]
                         "Ethylene glycol linker (two attachments)")
        output (molfile/write-v3000 (chemistry/mol-graph edited))
        restored (chemistry/read-mol output)]
    (is (empty? (:warnings display)))
    (is (= #{"OCH2CH2O"} (labels display)))
    (is (= text (chemistry/write-mol display)))
    (is (= 6 (count (axis normalized)) (count (axis expanded))))
    (is (every? #(< % 1e-6) (map v/distance (axis normalized) (axis expanded))))
    (is (every? #(<= (count %) 80) (filter #(str/starts-with? % "M  V30 ") (str/split-lines output))))
    (is (= #{"Ethylene glycol linker (two attachments)"} (labels restored)))))

(deftest malformed-superatom-keeps-its-full-table
  (let [text (get-in (first (molfile/sdf-records (fs/readFileSync fixture "utf8"))) [:mol-source :text])]
    (doseq [source [(str/replace text "M  SBL   1  1   7" "M  SBL   1  1   4")
                    (str/replace text "M  STY  1   1 SUP" "M  STY  1   1 SRU")
                    (str/replace text "M  SAL   1  7" "M  SAL   1  8")]]
      (let [document (chemistry/read-mol source)]
        (is (= 13 (count (:nodes document))))
        (is (empty? (labels document)))
        (is (= [:unsupported-mol] (mapv :kind (:warnings document))))
        (is (= source (molfile/write document)))
        (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol document)))))))

(deftest abbreviation-vector-loss-is-reported-on-rewrite
  (let [[boc linker] (molfile/sdf-records (fs/readFileSync fixture "utf8"))]
    (doseq [text [(str/replace (get-in boc [:mol-source :text]) "M  END" "M  SBV   1   7    1.0000    0.0000\nM  END")
                  (str/replace (get-in linker [:mol-source :text]) " LABEL=" " CSTATE=(4 1 1 0 0) LABEL=")]]
      (let [document (chemistry/read-mol text)
            moved (m/transform-selection document #{} #(v/translate % [3 4]))]
        (is (= [:mol-sgroup-display] (mapv :kind (:warnings document))))
        (is (= text (chemistry/write-mol document)))
        (is (empty? (chemistry/mol-warnings document :mol)))
        (is (seq (chemistry/mol-warnings moved :mol)))
        (is (= (labels document) (labels (chemistry/read-mol (chemistry/write-mol moved)))))))))
