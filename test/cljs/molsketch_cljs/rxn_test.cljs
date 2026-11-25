(ns molsketch-cljs.rxn-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as smiles]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn fixture [name]
  (fs/readFileSync (str "test/fixtures/" name) "utf8"))

(defn longest-bond-ratio [document]
  (/ (apply max (for [bond (vals (:bonds document))]
                  (apply v/distance (map #(get-in document [:nodes % :pos]) (m/ends bond)))))
     (m/median-bond-length document)))

(deftest native-rxn-reopens-with-stereochemistry-and-relative-lengths
  (async done
    (let [identity "C/C=C/[C@H](C)F>>C1CCCC1"
          style (assoc m/default-style :bond-length 18)]
      (-> (js/Promise.all
           (into-array
            (for [version [:v2000 :v3000]
                  :let [source (fixture (str "native/chiral-reaction-" (name version) ".rxn"))
                        document (rxn/read source style)
                        [step] (smiles/steps document)
                        identity (cond-> identity (= version :v3000) (str " |a:3|"))]]
              (do
                (is (= version (:rxn-version step)))
                (is (= [6 5] (mapv #(count (first (% step))) [:reactants :products])))
                (is (< (abs (- 18 (m/median-bond-length document))) 1e-6))
                (is (< (abs (- 1.875 (longest-bond-ratio document))) 0.003))
                (-> (smiles/write document)
                    (.then (fn [result] (is (= identity result)) (rxn/write document)))
                    (.then (fn [{:keys [text]}]
                             (let [reopened (rxn/read text style)
                                   [restored] (smiles/steps reopened)]
                               (is (= version (:rxn-version restored)))
                               (is (= (:rxn-header step) (:rxn-header restored)))
                               (is (< (abs (- (longest-bond-ratio document) (longest-bond-ratio reopened))) 0.003))
                               (smiles/write reopened))))
                    (.then #(is (= identity %))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest browser-rxn-and-its-native-resave-have-the-same-mapped-step
  (async done
    (-> (transfer/read-text (str "\uFEFF" (fixture "transfer/mapped-rxn-step.rxn")))
        (.then (fn [document]
                 (let [native (cdxml/read (fixture "native/mapped-rxn-step.cdxml"))]
                   (doseq [drawing [document native]
                           :let [[step & rest] (smiles/steps drawing)
                                 [[from to]] (:atom-map step)]]
                     (is (empty? rest))
                     (is (= [7 7 1] (conj (mapv #(count (first (% step))) [:reactants :products])
                                          (count (:atoms (first (:above step)))))))
                     (is (= 1 (count (:atom-map step))))
                     (is (= [:O :O] (mapv #(get-in drawing [:nodes % :elem]) [from to]))))
                   (js/Promise.all #js [(smiles/write document) (smiles/write native)]))))
        (.then (fn [[actual native]]
                 (is (= "C1CCC(=[O:1])CC1>N>C1=C([OH:1])CCCC1" actual native))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest rxn-v3000-writes-wide-map-classes-and-reagents
  (async done
    (let [identity "[CH2:2]([OH:3])[CH3:1234]>CO>[CH:2](=[O:3])[CH3:1234]"]
      (-> (smiles/read-record identity nil)
          (.then rxn/write)
          (.then (fn [{:keys [text]}]
                   (is (str/starts-with? text "$RXN V3000\n"))
                   (-> (chemistry/ready!)
                       (.then (fn [^js toolkit]
                                (let [^js reaction (.get_rxn toolkit text)]
                                  (is (some? reaction) "RDKit independently reads the exported RXN")
                                  (when reaction (.delete reaction)))))
                       (.then (fn [_]
                                (let [alternate (str/replace text #"(?m)^(M  V30 (?:BEGIN|END)) AGENT$" "$1 REAGENT")]
                                  (is (not= text alternate))
                                  (js/Promise.all (into-array (map #(smiles/write (rxn/read % nil)) [text alternate])))))))))
          (.then (fn [[actual alternate]] (is (= identity actual alternate)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest rxn-keeps-disconnected-components-in-one-connection-table
  (async done
    (let [salt (assoc m/blank :name "Alkoxide"
                      :nodes {1 {:pos [0 0]} 2 {:pos [14 0] :elem :O :charge -1}
                              3 {:pos [24 0] :elem :Na :charge 1}}
                      :bonds {4 (molfile/bond 1 2 1 0)})
          alcohol (assoc-in (update salt :nodes dissoc 3) [:nodes 2 :charge] 0)
          source (str "$RXN\nSalt protonation\n  molsketch\nOne disconnected table\n  1  1\n$MOL\n"
                      (str/trimr (molfile/write-v2000 salt)) "\n$MOL\n" (molfile/write-v2000 alcohol))
          document (rxn/read source nil)
          [step] (smiles/steps document)]
      (is (= [3] (mapv count (:reactants step))))
      (is (= [2] (mapv count (:products step))))
      (is (empty? (:pluses step)))
      (is (= 3 (count (m/components document))))
      (-> (rxn/write document)
          (.then (fn [{:keys [text]}]
                   (let [reopened (rxn/read text nil)]
                     (is (= "  1  1" (nth (str/split-lines text) 4)))
                     (is (= (:rxn-header step) (:rxn-header (first (smiles/steps reopened)))))
                     (is (= ["Alkoxide" "Alkoxide"] (mapv :name (m/drawing-records reopened))))
                     (done))))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest rxn-rejects-incomplete-records-and-retains-reacting-centre-flags
  (async done
    (let [source (fixture "transfer/mapped-rxn-step.rxn")
          flags (str/replace-first source "  1  2  1  0  0  0  0" "  1  2  1  0  0  0  9")
          marked (fn [document] (mapv #(select-keys % [:reaction-center :reaction-center-explicit?])
                                      (filter :reaction-center (vals (:bonds document)))))
          expected [{:reaction-center :order-changed :reaction-center-explicit? true}]
          document (rxn/read flags nil)
          extended (m/map-scheme-steps document #(assoc % :rxn-version :v3000))]
      (is (thrown-with-msg? js/Error #"counts do not match"
                            (rxn/read (str/replace-first source "  1  1  1" "  1  1  2") nil)))
      (is (= expected (marked document)))
      (is (not-any? #(= :rxn-annotation (:kind %)) (:warnings document)))
      (-> (js/Promise.all (into-array (map rxn/write [document extended])))
          (.then (fn [[a b]]
                   (is (str/includes? (:text a) "  1  2  1  0  0  0  9"))
                   (is (str/includes? (:text b) "RXCTR=9"))
                   (is (every? #(= expected (marked (rxn/read (:text %) nil))) [a b]))))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))

(defn- side-queries [document]
  (let [[step] (smiles/steps document)]
    (mapv #(some (comp :element-list (:nodes document)) (first (% step))) [:reactants :products])))

(deftest chemdraw-keeps-mapped-reaction-queries-and-the-reagent
  (let [document (cdxml/read (fixture "native/mapped-query-rxn.cdxml"))
        [step & more] (smiles/steps document)
        [[from to]] (:atom-map step)
        [metal] (:atoms (first (:above step)))]
    (is (empty? more))
    (is (= [2 2] (mapv #(count (first (% step))) [:reactants :products])))
    (is (= [1 2] (sort (map :order (vals (:bonds document))))))
    (is (= [:C :C] (mapv #(get-in document [:nodes % :elem] :C) [from to])))
    (is (= "M" (atoms/ctfile-generic-atom (get-in document [:nodes metal :element-list]))))
    (is (= [(atoms/element-list [:O :F :Cl :Br :I :At] false)
            (atoms/element-list (remove #{:N :O} (rest atoms/elements)) false)]
           (side-queries document)))))

(deftest rxn-prepares-mixed-queries-and-legacy-isotopes-before-writing-v3000
  (async done
    (let [source (rxn/read (fixture "transfer/mapped-query-rxn-input.rxn") nil)
          [[from]] (:atom-map (first (smiles/steps source)))
          edited (-> source
                     (assoc-in [:nodes from :mass-difference] 1)
                     (m/map-scheme-steps #(assoc % :rxn-version :v2000)))
          expected [(atoms/element-list [:O :F :Cl :Br :I :At] false)
                    (atoms/element-list (remove #{:N :O} (rest atoms/elements)) false)]]
      (-> (rxn/write edited)
          (.then (fn [{:keys [text warnings]}]
                   (let [reopened (rxn/read text nil)
                         [[from to]] (:atom-map (first (smiles/steps reopened)))]
                     (is (str/starts-with? text "$RXN V3000\n"))
                     (is (= expected (side-queries reopened)))
                     (is (= [13 13] (mapv #(get-in reopened [:nodes % :atom-map]) [from to])))
                     (is (= 13 (get-in reopened [:nodes from :isotope])))
                     (is (= 2 (count (:bonds reopened))))
                     (is (some #(str/includes? % "Generic atom queries were saved") warnings))
                     (is (some #(str/includes? % "Atom exclusions were saved") warnings))
                     (-> (chemistry/ready!)
                         (.then (fn [^js toolkit]
                                  (let [^js reaction (.get_rxn toolkit text)]
                                    (is (some? reaction) "RDKit reads the export")
                                    (when reaction (.delete reaction)))))))))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))

(deftest rxn-legacy-alias-on-one-side-governs-the-file-version
  (async done
    (let [source (rxn/read (fixture "transfer/mapped-query-rxn-input.rxn") nil)
          [step] (smiles/steps source)
          [query-id] (filter #(get-in source [:nodes % :element-list]) (first (:reactants step)))
          [[_ product-id]] (:atom-map step)
          edited (-> source
                     (assoc-in [:nodes query-id :element-list] (atoms/element-list [:O :S] false))
                     (assoc-in [:nodes product-id :mol-alias] "site B")
                     (m/map-scheme-steps #(assoc % :rxn-version :v2000)))]
      (-> (rxn/write edited)
          (.then (fn [{:keys [text warnings]}]
                   (let [reopened (rxn/read text nil)
                         [[_ id]] (:atom-map (first (smiles/steps reopened)))]
                     (is (str/starts-with? text "$RXN\n"))
                     (is (= (side-queries edited) (side-queries reopened)))
                     (is (= "site B" (get-in reopened [:nodes id :mol-alias])))
                     (is (some #(str/includes? % "ChemDraw 18 may display") warnings)))))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))
