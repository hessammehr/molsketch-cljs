(ns molsketch-cljs.mol-aliases-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            ["fs" :as fs]))

(defn fixture []
  (fs/readFileSync "test/fixtures/transfer/legacy-atom-aliases.mol" "utf8"))

(defn aliases [document]
  (into {} (keep (fn [[_ {:keys [mol-alias elem]}]] (when mol-alias [mol-alias elem]))) (:nodes document)))

(deftest atom-aliases-retain-the-source-atom-data
  (let [source (fixture)
        doc (chemistry/read-mol source)
        changed (-> doc
                    (update-in [:nodes 6] atoms/update-node {:mol-alias "ligand B2" :isotope 18})
                    (m/transform-selection #{} #(mapv + % [10 20])))
        mol (chemistry/write-mol changed)
        sdf (molfile/sdf-records (chemistry/write-sdf changed))
        expected {"Ph" :C "Boc" :* "ligand B2" :O}]
    (is (empty? (:warnings doc)))
    (is (= source (chemistry/write-mol doc)))
    (is (= [{:text "sample A" :face 0}] (drawing/atom-runs doc 6)))
    (is (= {"Ph" :C} (aliases (m/selected-document (m/erase-selection doc #{[:bonds 7]}) #{[:nodes 2]}))))
    (is (= expected (aliases (molfile/read mol)) (aliases (svg/read (svg/write changed)))
           (apply merge (map aliases sdf))))
    (is (= 18 (get-in (molfile/read mol) [:nodes 6 :isotope])))
    (is (thrown-with-msg? js/Error #"Resolve these atom aliases" (chemistry/write-smiles changed)))
    (is (thrown-with-msg? js/Error #"before V3000 export" (molfile/write-v3000 changed)))))

(deftest alias-text-cannot-act-as-a-connection-table-property
  (let [source (str/replace (fixture) "sample A" "M  CHG  1   1  -1")
        doc (chemistry/read-mol source)
        query-looking (chemistry/read-mol (str/replace source "Ph" "M  RBC  1   1   2"))
        truncated (chemistry/read-mol (str/replace source "M  CHG  1   1  -1\n" ""))]
    (is (= "M  CHG  1   1  -1" (get-in doc [:nodes 6 :mol-alias])))
    (is (nil? (get-in doc [:nodes 1 :charge])))
    (is (empty? (:warnings query-looking)))
    (is (= :atom-alias (-> truncated :warnings first :feature)))))

(deftest aliases-resolve-through-an-explicit-chemical-edit
  (let [doc (chemistry/read-mol (fixture))
        id 2
        state (-> (editor/create doc)
                  (assoc :hover [:nodes id])
                  (editor/begin-atom-edit (get-in doc [:nodes id :pos])))
        literal (-> state (editor/change-atom-field :mol-alias "N") editor/apply-atom-edit editor/document)
        resolved (-> state editor/interpret-atom-alias editor/apply-atom-edit editor/document)]
    (is (= {:elem :C :mol-alias "N"} (select-keys (get-in literal [:nodes id]) [:elem :mol-alias])))
    (is (= "Ph" (get-in resolved [:nodes id :label])))
    (is (get-in resolved [:nodes id :abbreviation]))
    (is (nil? (get-in resolved [:nodes id :mol-alias])))))
