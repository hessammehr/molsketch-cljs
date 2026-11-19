(ns molsketch-cljs.ctfile-repeats-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.repeat-units :as units]
            [molsketch-cljs.repeat-units-test :as repeats]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def fixture "test/fixtures/transfer/ctfile-repeat-units.sdf")

(defn marks [document]
  (mapv val (sort-by key (:objects document))))

(defn connection-summary [document]
  (mapv #(select-keys % [:repeat-label :repeat-connectivity :bracket-type]) (marks document)))

(deftest mixed-repeat-records-preserve-connectivity-and-geometry
  (let [raw (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        [linear ladder :as displays] (mapv chemistry/display-mol raw)
        combined (chemistry/combine-records displays)
        moved (m/transform-selection combined #{} #(v/translate % [10 19]))
        rows (molfile/sdf-records (chemistry/write-sdf moved))
        result (mapv chemistry/display-mol rows)
        repeated (chemistry/read-mol (chemistry/write-mol moved))
        ladder-mark (first (marks ladder))]
    (is (= [[1 1] [2 2]] (mapv repeats/crossing-counts displays) (mapv repeats/crossing-counts result)))
    (is (= [62 61] (:repeat-head-bonds ladder-mark)))
    (is (= [[62 64] [61 63]] (:repeat-bond-pairs ladder-mark)))
    (is (= [:v2000 :v3000] (mapv :mol-version rows)))
    (is (= ["Linear, head-to-head" "Paired branches"] (mapv #(get-in % [:properties "sample"]) rows)))
    (is (= (mapv connection-summary displays) (mapv connection-summary result)))
    (is (= (connection-summary moved) (connection-summary repeated)))
    (is (= [1 1 2 2] (repeats/crossing-counts repeated)))
    (is (= moved (-> moved svg/write svg/read)))
    (doseq [[base displayed] (map vector raw displays)]
      (is (= (get-in base [:mol-source :text]) (chemistry/write-mol displayed))))
    (let [first-mark (first (marks moved))
          reopened (first (marks (first result)))]
      (is (< (v/distance (:from first-mark) (:from reopened)) 0.005))
      (is (< (v/distance (:to first-mark) (:to reopened)) 0.005)))
    (is (every? #(= :head-to-head (:repeat-connectivity %)) (marks (cdxml/read (cdxml/write linear)))))
    (is (some #(str/includes? % "bond correspondence") (chemdraw/export-warnings ladder)))
    (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/export-smiles combined)))))

(deftest repeat-export-does-not-lose-unsupported-or-detached-crossings
  (let [source (get-in (first (molfile/sdf-records (fs/readFileSync fixture "utf8"))) [:mol-source :text])
        changed (str/replace source "M  END" "M  CRS   1  6   1   3   3\nM  END")
        opaque (chemistry/read-mol changed)
        authored (units/create repeats/branched repeats/branch-unit :curly "n")
        partial (m/selected-document authored repeats/branch-unit)
        detached (m/transform-selection authored #{[:nodes 1]} #(v/translate % [80 0]))
        restored (chemistry/read-mol (chemistry/write-mol authored))]
    (is (= [:unsupported-mol] (mapv :kind (:warnings opaque))))
    (is (= changed (molfile/write opaque)))
    (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol opaque)))
    (is (every? #(= :square (:bracket-type %)) (marks restored)))
    (is (= [1 2] (repeats/crossing-counts restored)))
    (is (some #(str/includes? % "square brackets") (chemistry/mol-warnings authored :mol)))
    (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/write-mol partial)))
    (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/write-mol detached)))))

(deftest editing-ctfile-repeat-settings-retains-explicit-correspondence
  (let [[_ raw] (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        document (chemistry/display-mol raw)
        [mark-id mark] (first (sort-by key (:objects document)))
        revised (units/save document #{[:objects mark-id]} {:label "ladder" :connectivity :head-to-head})
        reopened (chemistry/read-mol (chemistry/write-mol revised))
        links (fn [doc mark]
                (let [atom-index (zipmap (sort (keys (:nodes doc))) (range))
                      bond #(set (map atom-index (get-in doc [:bonds % :nodes])))]
                  [(mapv bond (:repeat-head-bonds mark))
                   (mapv #(mapv bond %) (:repeat-bond-pairs mark))]))]
    (is (= [["ladder" :head-to-head] ["ladder" :head-to-head]]
           (mapv (juxt :repeat-label :repeat-connectivity) (marks reopened))))
    (is (= (links document mark) (links revised (get-in revised [:objects mark-id]))
           (links reopened (first (marks reopened)))))))

(deftest independent-rdkit-reader-recognizes-the-exported-repeat-records
  (async done
    (let [raw (molfile/sdf-records (fs/readFileSync fixture "utf8"))
          document (chemistry/combine-records (mapv chemistry/display-mol raw))]
      (-> (chemistry/export-ctfile document :sdf)
          (.then (fn [{:keys [text]}]
                   (let [records (molfile/sdf-records text)]
                     (js/Promise.all
                      (into-array (for [record records]
                                    (chemistry/with-molecule (get-in record [:mol-source :text])
                                      (fn [^js molecule] (.get_v3Kmolblock molecule)))))))))
          (.then (fn [[linear ladder]]
                   (is (re-find #" SRU .*CONNECT=HH" linear))
                   (is (re-find #" SRU " ladder))
                   (is (re-find #"XBHEAD=\(2 " ladder))
                   (is (re-find #"XBCORR=\(4 " ladder))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
