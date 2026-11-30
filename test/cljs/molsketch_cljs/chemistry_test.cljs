(ns molsketch-cljs.chemistry-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.chairs :as chairs]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.model-test :refer [ethanol]]
            ["fs" :as fs]))

(defn approx? [a b] (< (abs (- a b)) 0.002))

(deftest structure-checks-scope-complete-molecules-and-distinguish-skips
  (async done
    (let [drawing (-> (assoc m/blank :nodes {11 {:pos [0 0] :elem :C}
                                             30 {:pos [14.4 0] :elem :F}
                                             46 {:pos [30 28] :elem :C :label "Unknown"}
                                             62 {:pos [45 28] :elem :C :element-list {:elements [:F :Cl]}}
                                             87 {:pos [60 28] :elem :C}
                                             91 {:pos [74.4 28] :elem :O}})
                      (m/connect 11 30 {:order 2})
                      (m/connect 87 91))
          report #(mapv (juxt :kind :items :skipped?) (:findings %))]
      (-> (js/Promise.all #js [(chemistry/check-structures drawing #{})
                              (chemistry/check-structures drawing #{[:nodes 11]})
                              (chemistry/check-structures drawing #{[:nodes 91]})])
          (.then (fn [[all invalid valid]]
                   (is (= [4 1 1] (mapv :count [all invalid valid])))
                   (is (= [[:invalid-valence #{[:nodes 30]} false]
                           [:unexpanded-labels #{[:nodes 46]} true]
                           [:element-list #{[:nodes 62]} true]]
                          (report all)))
                   (is (= [[:invalid-valence #{[:nodes 30]} false]] (report invalid)))
                   (is (empty? (:findings valid)))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest structure-checks-keep-the-bond-to-an-unspecified-terminal-site
  (async done
    (let [valid (-> (assoc m/blank :nodes {12 {:pos [-14.4 0] :elem :C}
                                           27 {:pos [0 0] :elem :O}
                                           51 (assoc abbreviations/r-group :pos [14.4 0] :elem :C)})
                    (m/connect 12 27)
                    (m/connect 27 51))
          [condensed root] (abbreviations/condense valid #{[:nodes 27] [:nodes 51]} "OR" 27)
          r-query (assoc-in valid [:nodes 51] {:pos [14.4 0] :elem :*
                                               :element-list {:elements [:F :Cl]}})
          oxidized (fn [drawing]
                     (assoc-in drawing [:bonds (ffirst (sort-by key (:bonds drawing))) :order] 2))
          strict-query (assoc-in r-query [:nodes 51 :hydrogen-query] 1)
          check #(chemistry/check-structures % #{[:nodes 12]})
          finding #(first (:findings %))]
      (-> (js/Promise.all
           (into-array (map check [valid (oxidized valid) condensed r-query (oxidized r-query) strict-query])))
          (.then (fn [[ordinary overbonded hidden query overbonded-query constrained]]
                   (doseq [[result id] [[ordinary 51] [hidden root] [query 51]]]
                     (is (= {:kind :unspecified-attachment :partial? true :items #{[:nodes id]}}
                            (select-keys (finding result) [:kind :partial? :items]))))
                   (doseq [result [overbonded overbonded-query]]
                     (is (= :invalid-valence (:kind (finding result))))
                     (is (= #{[:nodes 27]} (:items (finding result))))
                     (is (re-find #"O has valence 3" (:message (finding result)))))
                   (is (:skipped? (finding constrained)))
                   (is (thrown-with-msg? js/Error #"Resolve generic substituents"
                                         (chemistry/export-smiles valid)))
                   (is (thrown-with-msg? js/Error #"export query atom lists"
                                         (chemistry/export-smiles r-query)))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest smiles-errors-reference-drawing-atoms
  (async done
    (let [invalid (-> (assoc m/blank :nodes {12 {:pos [-14.4 0] :elem :C}
                                             21 {:pos [0 0] :elem :C}
                                             47 {:pos [14.4 0] :elem :F}})
                      (m/connect 12 21)
                      (m/connect 21 47 {:order 2}))
          [labelled root] (abbreviations/condense invalid #{[:nodes 21] [:nodes 47]} "Test" 21)
          ring-ids [10 20 30 40 50]
          ring (reduce (fn [doc [a b]] (m/connect doc a b {:order 1.5}))
                       (assoc m/blank :nodes
                              (zipmap ring-ids (map #(hash-map :pos (v/rotate-degrees [12 0] %) :elem :C)
                                                   (range 0 360 72))))
                       (partition 2 1 (conj ring-ids (first ring-ids))))
          cases [[(chemistry/export-smiles invalid) :invalid-valence [47] #"F has valence 2"]
                 [(chemistry/export-smiles (assoc-in invalid [:nodes 12 :atom-map] 4096))
                  :invalid-valence [47] #"F has valence 2"]
                 [(chemistry/export-indexed-smiles labelled {12 :participant root :participant})
                  :invalid-valence [root] #"inside a condensed label has valence 2"]
                 [(chemistry/export-smiles ring) :invalid-aromaticity ring-ids #"aromatic bond orders"]]]
      (-> (js/Promise.all
           (into-array
            (for [[result kind atoms message] cases]
              (.then result
                     #(is false (str "Unexpected SMILES output " %))
                     (fn [error]
                       (is (= {:kind kind :atoms atoms} (ex-data error)))
                       (is (re-find message (.-message error))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(defn- axial-arms [document arms]
  (into #{} (filter (fn [id]
                      (let [[a b] (m/ends (get-in document [:bonds id]))]
                        (approx? (get-in document [:nodes a :pos 0]) (get-in document [:nodes b :pos 0])))))
        arms))

(defn- assert-chair-geometry [before after {:keys [bonds branches]} axial wavy]
  (let [length (fn [drawing bond]
                 (apply v/distance (map #(get-in drawing [:nodes % :pos]) (m/ends bond))))
        arms (map :bond (mapcat val branches))]
    (is (= (set (keys (:nodes before))) (set (keys (:nodes after)))))
    (is (= 3 (count (filter #(= :bold (get-in after [:bonds % :display])) bonds))))
    (doseq [[id bond] (:bonds before) :when (not (bonds id))]
      (is (approx? (length before bond) (length after bond))))
    (when (some? axial) (is (= axial (count (axial-arms after arms)))))
    (when wavy (is (= wavy (count (filter #(= :wavy (get-in after [:bonds % :display])) arms)))))))

(defn- check-chair [{:keys [smiles axial wavy flip?]}]
  (-> (chemistry/read-smiles smiles)
      (.then (fn [before]
               (let [id (first (filter #(chairs/site before %) (sort (keys (:bonds before)))))
                     {:keys [branches] :as site} (chairs/site before id)
                     arms (map :bond (mapcat val branches))]
                 (-> (js/Promise.all #js [(chemistry/write-smiles before)
                                        (chemistry/chair-conformers before id flip?)])
                     (.then (fn [[identity [preferred opposite :as layouts]]]
                              (assert-chair-geometry before preferred site axial wavy)
                              (when flip?
                                (is (some? opposite) smiles)
                                (when opposite
                                  (assert-chair-geometry before opposite site nil wavy)
                                  (is (= (set (remove (axial-arms preferred arms) arms))
                                         (axial-arms opposite arms)) smiles)))
                              (-> (js/Promise.all (into-array (map chemistry/write-smiles layouts)))
                                  (.then #(is (every? (fn [result] (= identity result)) %) smiles)))))))))))

(deftest chair-projections-preserve-configuration-and-substituent-geometry
  (async done
    (let [examples [{:smiles "CC1CCCCC1" :axial 0 :flip? true}
                    {:smiles "O[C@H]1CCC[C@@H](O)C1" :axial 0 :flip? true}
                    {:smiles "O[C@H]1CCC[C@H](O)C1" :axial 1 :flip? true}
                    {:smiles "OC1CCCC(O)C1" :wavy 2 :flip? true}
                    {:smiles "OC[C@H]1O[C@@H](O)[C@H](O)[C@@H](O)[C@@H]1O"}
                    {:smiles "C/C=C/[C@@H](Cl)[C@H]1CC[C@@H](O)CC1"}
                    {:smiles "C[C@]1(O)CCC[C@@H](O)C1" :flip? true}]]
      (-> (js/Promise.all (into-array (map check-chair examples)))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest swept-elements-and-their-coordinates-survive-a-native-resave
  (async done
    (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/element-sweep-polyether.cdxml" "utf8"))
          saved (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/element-sweep-polyether.cdx")))
          labelled (fn [document]
                     (set (map (juxt :pos #(:elem % :C)) (vals (:nodes document)))))]
      (is (= 17 (count (:nodes authored)) (count (:nodes saved))))
      (is (= 16 (count (:bonds authored)) (count (:bonds saved))))
      (is (= (labelled authored) (labelled saved)))
      (-> (chemistry/write-smiles saved)
          (.then (fn [smiles]
                   (is (= "COCOCOCOCOC.c1ccccc1" smiles))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest swept-carbonyls-keep-their-geometry-in-the-native-resave
  (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/bond-sweep-ketones.cdxml" "utf8"))
        saved (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/bond-sweep-ketones.cdx")))
        positions #(set (map :pos (vals (:nodes %))))
        doubles (filter #(= 2 (:order %)) (vals (:bonds saved)))]
    (is (= 21 (count (:nodes authored)) (count (:nodes saved))))
    (is (= 21 (count (:bonds authored)) (count (:bonds saved))))
    (is (= (positions authored) (positions saved)))
    (is (= 3 (count doubles)))
    (doseq [bond doubles
            :let [[oxygen carbon] (sort-by #(if (= :O (get-in saved [:nodes % :elem])) 0 1) (m/ends bond))
                  origin (get-in saved [:nodes carbon :pos])
                  ray #(v/normalize (v/displacement origin (get-in saved [:nodes % :pos])) 1)]]
      (is (= :O (get-in saved [:nodes oxygen :elem])))
      (is (= 2 (count (disj (m/neighbours saved carbon) oxygen))))
      (doseq [ring-atom (disj (m/neighbours saved carbon) oxygen)]
        (is (approx? -0.5 (v/inner-product (ray oxygen) (ray ring-atom))))))))

(deftest molecular-properties-use-whole-concrete-molecules
  (async done
    (let [cases [["CCO.c1ccccc1" :bond "C₂H₆O" 46.041864812 46.069 0 1]
                 ["c1cc[nH]c1" :all "C₄H₅N" 67.04219916 67.091 0 1]
                 ["[2H]O[2H]" :all "²H₂O" 20.023118176 20.027203556 0 1]
                 ["[13CH3]CO" :all "C¹³CH₆O" 47.045219652 47.06135484 0 1]
                 ["F[B-](F)(F)F" :all "BF₄⁻" 87.00346685991 86.804 -1 1]
                 ["[Na+].[Cl-]" :all "ClNa" 57.95862196 58.443 0 2]
                 ["[Ca+2]" :all "Ca²⁺" 39.96149370018 40.078 2 1]]]
      (-> (js/Promise.all
           (into-array
            (for [[smiles scope formula exact average charge components] cases]
              (-> (chemistry/read-smiles smiles)
                  (.then (fn [graph]
                           (let [selection (if (= :bond scope) #{[:bonds (apply min (keys (:bonds graph)))]} #{})]
                             (chemistry/molecular-properties graph selection))))
                  (.then (fn [measured]
                           (is (= formula (:formula measured)) smiles)
                           (is (< (abs (- exact (:exact-mass measured))) 0.00001) smiles)
                           (is (< (abs (- average (:average-mass measured))) 0.00001) smiles)
                           (is (= charge (:charge measured)) smiles)
                           (is (= components (:components measured)) smiles)))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest molecular-properties-require-a-fixed-composition
  (let [query (assoc-in ethanol [:nodes 1 :element-list] {:elements [:F :Cl] :exclude? false})
        repeat (assoc-in ethanol [:objects 6] {:kind :bracket :repeat-label "n"
                                              :bracket-members #{[:nodes 1] [:nodes 2] [:bonds 4]}})]
    (is (thrown-with-msg? js/Error #"Select or draw a molecular structure" (chemistry/molecular-properties m/blank #{})))
    (is (thrown-with-msg? js/Error #"Resolve the atom lists" (chemistry/molecular-properties query #{})))
    (is (thrown-with-msg? js/Error #"A structural repeat unit" (chemistry/molecular-properties repeat #{})))))

(deftest molecular-properties-keep-relative-masses-in-v3000-graphs
  (async done
    (let [legacy (-> ethanol
                     (assoc-in [:nodes 1 :mass-difference] 1)
                     (assoc-in [:nodes 2 :atom-map] 1001))]
      (is (molfile/v3000-required? legacy))
      (-> (chemistry/molecular-properties legacy #{})
          (.then (fn [{:keys [formula exact-mass]}]
                   (is (= "C¹³CH₆O" formula))
                   (is (< (abs (- 47.045219652 exact-mass)) 0.00001))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest native-stereochemical-descriptors-overlay-assigned-chemistry
  (async done
    (let [read-xml #(cdxml/read (fs/readFileSync % "utf8"))
          authored (read-xml "test/fixtures/transfer/stereo-descriptors.cdxml")
          native-xml (read-xml "test/fixtures/native/stereo-descriptors.cdxml")
          native-cdx (-> (fs/readFileSync "test/fixtures/native/stereo-descriptors.cdx") cdx/read chemdraw/read)
          controls (read-xml "test/fixtures/native/stereo-descriptor-controls.cdxml")
          values {[:nodes 4] "S" [:bonds 3] "Z"}
          expected {[:nodes 2] "S" [:nodes 8] "R" [:bonds 32] "E" [:bonds 35] "Z"}]
      (-> (chemistry/ready!)
          (.then
           (fn [_]
             (is (= expected (cip/descriptors controls)))
             (doseq [[item value] expected
                     :let [{:keys [pos runs]} (get (drawing/cip-label-layouts controls) item)
                           offset (:offset (get-in controls (conj item :cip-label)))]]
               (is (= [(str "(" value ")")] (mapv :text runs)))
               (is (= [7.5 2] ((juxt :size :face) (first runs))))
               (is (< (v/distance pos (v/translate (cip/origin controls item) offset)) 0.007)))
             (doseq [document [authored native-xml native-cdx
                               (-> authored native/write native/read)
                               (-> authored svg/write svg/read)]]
               (is (= values (cip/descriptors document)))
               (doseq [[id node] (:nodes document)]
                 (is (< (v/distance (:pos node) (get-in authored [:nodes id :pos])) 0.003))))
             (js/Promise.all (into-array (map chemistry/write-smiles [authored native-xml native-cdx])))))
          (.then (fn [smiles]
                   (is (= ["O[C@@H](Cl)/C=C\\F" "O[C@@H](Cl)/C=C\\F" "O[C@@H](Cl)/C=C\\F"]
                          (vec (array-seq smiles))))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest standalone-eraser-result-keeps-connectivity-in-native-resave
  (async done
    (let [exported (cdxml/read (fs/readFileSync "test/fixtures/transfer/erase-sweep-result.cdxml" "utf8"))
          resaved (-> (fs/readFileSync "test/fixtures/native/erase-sweep-result.cdx") cdx/read chemdraw/read)]
      (doseq [document [exported resaved]]
        (is (= [1 2 6] (sort (map count (m/components document)))))
        (is (= 7 (count (:bonds document))))
        (is (empty? (:objects document))))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [exported resaved])))
          (.then (fn [identities]
                   (is (= ["C1CCCCC1.CC.O" "C1CCCCC1.CC.O"] (vec identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(def enhanced-smiles
  "F[C@H](Cl)[C@H](Br)[C@H](O)[C@H](N)[C@H](S)I |a:1,o1:3,5,&1:7,9|")

(deftest v3000-enhanced-stereo-survives-edits-and-sdf-records
  (async done
    (let [source (fs/readFileSync "test/fixtures/transfer/enhanced-stereo.sdf" "utf8")
          [main other :as records] (mapv chemistry/display-mol (molfile/sdf-records source))
          combined (chemistry/combine-records records)
          moved (m/transform-selection combined #{} #(v/translate % [12 21]))
          [main-out other-out :as output] (molfile/sdf-records (chemistry/write-sdf moved))
          duplicated (first (m/append-document moved main [0 70]))]
      (is (= {[:absolute] #{2}, [:or 1] #{4 6}, [:and 1] #{8 10}} (m/stereo-groups main) (m/stereo-groups main-out)))
      (is (= {[:or 1] #{2}} (m/stereo-groups other)))
      (is (= {[:or 2] #{2}} (m/stereo-groups other-out)))
      (is (= {[:absolute] 1, [:or 1] 2, [:or 2] 1, [:and 1] 2} (update-vals (m/stereo-groups moved) count)))
      (is (= {[:absolute] 2, [:or 1] 2, [:or 2] 1, [:or 3] 2, [:and 1] 2, [:and 2] 2}
             (update-vals (m/stereo-groups duplicated) count)))
      (is (= (mapv :name records) (mapv :name output)))
      (is (= (mapv :properties records) (mapv :properties output)))
      (is (empty? (:warnings moved)))
      (is (= ["ChemDraw export omits SDF record titles and fields. Save SDF or editable SVG to retain them."]
             (cdxml/export-warnings moved)))
      (is (thrown-with-msg? cljs.core/ExceptionInfo #"Use V3000" (molfile/write-v2000 main)))
      (-> (js/Promise.all
           #js [(chemistry/canonical-smiles enhanced-smiles)
                (chemistry/write-smiles main-out)
                (-> main chemistry/clean-up (.then chemistry/write-smiles))
                (-> main svg/write svg/read chemistry/write-smiles)
                (-> enhanced-smiles chemistry/read-smiles (.then chemistry/write-smiles))])
          (.then (fn [representations]
                   (is (apply = (array-seq representations)))
                   (is (re-find #" \|a:\d+,o1:\d+,\d+,&1:\d+,\d+\|$" (aget representations 0)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest sdf-keeps-disconnected-centres-in-the-same-relative-group
  (async done
    (let [smiles "F[C@H](Cl)Br.C[C@H](O)Cl |o1:1,5|"]
      (-> (chemistry/read-smiles smiles)
          (.then (fn [document]
                   (is (= 2 (count (m/components document))))
                   (let [[record :as records] (molfile/sdf-records (chemistry/write-sdf document))]
                     (is (= 1 (count records)))
                     (is (= {[:or 1] #{2 6}} (m/stereo-groups record)))
                     (js/Promise.all #js [(chemistry/canonical-smiles smiles) (chemistry/write-smiles record)]))))
          (.then (fn [representations] (is (apply = (array-seq representations))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest unrecognized-v3000-collections-still-report-a-conversion-loss
  (let [source (fs/readFileSync "test/fixtures/transfer/enhanced-stereo.sdf" "utf8")
        text (first (str/split source #"\n>  <Record ID>"))
        edited (-> text
                   (str/replace "ATOMS=(2 4 6)" "ATOMS=(2 4 -\nM  V30 6)")
                   (str/replace "M  V30 END COLLECTION" "M  V30 MDLV30/HILITE ATOMS=(1 1)\nM  V30 END COLLECTION"))
        document (chemistry/read-mol edited)]
    (is (= #{4 6} (get (m/stereo-groups document) [:or 1])))
    (is (= [:unsupported-mol] (mapv :kind (:warnings document))))
    (is (= edited (molfile/write document)))
    (is (thrown-with-msg? cljs.core/ExceptionInfo #"unsupported MOL annotations" (chemistry/write-smiles document)))))

(deftest cxsmiles-warns-when-a-selection-loses-the-stereocentre
  (async done
    (-> (chemistry/read-smiles "C[C@H](F)Cl |o1:1|")
        (.then (fn [document]
                 (chemistry/write-smiles (m/selected-document document #{[:nodes 2]}))))
        (.then (fn [smiles] (is false (str "The lost centre was accepted: " smiles)) (done)))
        (.catch (fn [error]
                  (is (str/includes? (.-message error) "no longer have assigned stereochemistry"))
                  (done))))))

(deftest generated-bicyclics-use-a-regular-ring-and-a-balanced-bridge
  (async done
    (let [smiles ["C1CC2CCC1C2" "C1CC2CCC1O2" "C1CC2CCC1CC2" "C1CC2CCC(C1)N2"]]
      (-> (js/Promise.all (into-array (map chemistry/read-smiles smiles)))
          (.then (fn [drawings]
                   (doseq [document (array-seq drawings)]
                     (let [[bridge short-side long-side] (bridges/simple-bridge-paths document (keys (:nodes document)))
                           points (fn [path] (mapv #(get-in document [:nodes % :pos]) path))
                           [[lx ly] [rx ry]] (points [(first bridge) (peek bridge)])
                           inner (subvec (points bridge) 1 (dec (count bridge)))
                           length (:bond-length m/default-style)
                           perimeter (mapcat #(bridges/segments (points %)) [short-side long-side])]
                       (is (< lx rx))
                       (is (approx? ly ry))
                       (is (every? #(< (second %) ly) inner))
                       (is (every? #(v/inside-polygon? perimeter %) inner))
                       (is (approx? (+ lx rx) (+ (ffirst inner) (first (peek inner)))))
                       (is (every? #(approx? length (apply v/distance %)) perimeter))))
                   (js/Promise.all (into-array (map chemistry/write-smiles (array-seq drawings))))))
          (.then (fn [actual]
                   (-> (js/Promise.all (into-array (map chemistry/canonical-smiles smiles)))
                       (.then (fn [expected] (is (= (vec expected) (vec actual))) (done))))))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest decorated-cages-keep-regular-outlines-and-clear-substituents
  (async done
    (let [length (:bond-length m/default-style)
          controls [["OC1CC2CCC1O2" 6] ["CCOC1CC2CCC1O2" 6] ["CN1C2CCC1CCC2" 6]
                    ["C1CC2CCC1C2(C)C" 5] ["O[C@H]1C[C@H]2CC[C@H]1O2" 6]]
          check (fn [[smiles rim-size]]
                  (-> (chemistry/with-molecule smiles
                        (fn [^js molecule]
                          (.set_new_coords molecule true)
                          (let [raw (chemistry/normalize-display (molfile/read (.get_molblock molecule)) length)
                                data (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true)
                                rings (some :atomRings (get-in data [:molecules 0 :extensions]))]
                            {:raw raw :core (into #{} (comp cat (map inc)) rings) :identity (.get_smiles molecule)})))
                      (.then (fn [{:keys [raw core identity]}]
                               (-> (chemistry/read-smiles smiles)
                                   (.then (fn [document]
                                            (let [point (fn [id] (get-in document [:nodes id :pos]))
                                                  paths (bridges/simple-bridge-paths document core)
                                                  [head tip] ((juxt first peek) (first paths))
                                                  sides (fn [path] (bridges/segments (mapv point path)))
                                                  outside (set/difference (set (keys (:nodes document))) core)
                                                  rim (first (for [i (range 3)
                                                                   :let [inner (subvec (paths i) 1 (dec (count (paths i))))
                                                                         around (mapcat sides (concat (subvec paths 0 i)
                                                                                                      (subvec paths (inc i))))]
                                                                   :when (every? #(v/inside-polygon? around (point %)) inner)]
                                                               around))]
                                              (is (approx? (second (point head)) (second (point tip))) smiles)
                                              (is (= rim-size (count rim)) smiles)
                                              (is (every? #(approx? length (apply v/distance %)) rim) smiles)
                                              (is (not-any? #(v/inside-polygon? rim (point %)) outside) smiles)
                                              (doseq [bond (vals (:bonds document)) :when (some outside (:nodes bond))]
                                                (let [ends (m/ends bond)
                                                      expected (if (every? outside ends)
                                                                 (apply v/distance (map #(get-in raw [:nodes % :pos]) ends))
                                                                 length)]
                                                  (is (approx? (apply v/distance (map point ends))
                                                               expected) smiles)))
                                              (-> (chemistry/write-smiles document)
                                                  (.then #(is (= identity %) smiles)))))))))))]
      (-> (js/Promise.all (into-array (map check controls)))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-cleaned-bridge-keeps-geometry-and-stereochemistry
  (async done
    (let [load-bridge (fn [directory]
                        (cdxml/read (fs/readFileSync (str "test/fixtures/" directory "/cleaned-bridged-alcohol.cdxml") "utf8")))
          before (load-bridge "transfer")
          saved (load-bridge "native")
          graph #(into {} (map (fn [[id bond]] [id (select-keys bond [:nodes :ends :order :display])])) (:bonds %))]
      (is (= 8 (count (:nodes saved))))
      (is (= 9 (count (:bonds saved))))
      (is (= (graph before) (graph saved)))
      (is (every? (fn [[id {:keys [pos]}]] (< (v/distance pos (get-in saved [:nodes id :pos])) 0.006))
                  (:nodes before)))
      (-> (js/Promise.all #js [(chemistry/write-smiles before) (chemistry/write-smiles saved)])
          (.then (fn [[source result]] (is (= source result "O[C@@H]1CC2CCC1O2")) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest connection-table-roundtrips
  (doseq [writer [molfile/write-v2000 molfile/write-v3000]]
    (let [restored (molfile/read (writer (-> ethanol
                                           (assoc :name "ethanol")
                                           (assoc-in [:nodes 3 :isotope] 18)
                                           (assoc-in [:nodes 3 :charge] -1)
                                           (assoc-in [:bonds 4 :display] :wedge))))]
      (is (= 3 (count (:nodes restored))))
      (is (= 2 (count (:bonds restored))))
      (is (= 18 (get-in restored [:nodes 3 :isotope])))
      (is (= -1 (get-in restored [:nodes 3 :charge])))
      (is (= :wedge (:display (first (vals (:bonds restored))))))
      (is (every? true? (map approx? [24 0] (get-in restored [:nodes 3 :pos])))))))

(deftest display-scale-keeps-original-mol-coordinates
  (let [original (molfile/write ethanol)
        displayed (chemistry/read-mol original)]
    (is (approx? (get-in m/blank [:style :bond-length]) (m/median-bond-length displayed)))
    (is (= original (molfile/write displayed)))))

(deftest sdf-metadata-and-layout
  (let [documents [(assoc ethanol :name "" :properties {"label" "first α\nsecond line"})
                   (assoc ethanol :name "second" :properties {"score" "12.5"})]
        restored (molfile/sdf-records (molfile/write-sdf documents))
        combined (chemistry/combine-records restored)
        output (molfile/sdf-records (chemistry/write-sdf combined))]
    (is (= 2 (count restored)))
    (is (= "" (:name (first restored))))
    (is (= "first α\nsecond line" (get-in restored [0 :properties "label"])))
    (is (= 6 (count (:nodes combined))))
    (is (= 2 (count (:records combined))))
    (is (= ["" "second"] (mapv :name output)))
    (is (= ["first α\nsecond line" "12.5"] [(get-in output [0 :properties "label"]) (get-in output [1 :properties "score"])]))))

(deftest sdf-data-follows-the-record-and-keeps-its-stereo-scope
  (let [input (fs/readFileSync "test/fixtures/transfer/sdf-salt-records.sdf" "utf8")
        original (chemistry/combine-records (molfile/sdf-records input))
        amine (first (keep (fn [[id node]] (when (= :N (:elem node)) id)) (:nodes original)))
        chloride (first (keep (fn [[id node]] (when (= :Cl (:elem node)) id)) (:nodes original)))
        sodium (first (keep (fn [[id node]] (when (= :Na (:elem node)) id)) (:nodes original)))
        [extended added] (m/add-atom original [0 0])
        extended (m/connect extended amine added)
        updated (sdf-data/set-record original chloride "Amine reference" [["lot" "α\r\nline 2"]])
        legacy (assoc-in original [:records 0 :properties "legacy field"] " ")
        renamed (sdf-data/set-record legacy chloride "Amine reference" [["sample" "amine-salt"] ["legacy field" " "]])
        [salt acetate] (molfile/sdf-records (chemistry/write-sdf updated))]
    (is (identical? original (sdf-data/set-record original amine "1-Phenylethylammonium chloride" [["sample" "amine-salt"]])))
    (is (= (sdf-data/record-source updated amine) (sdf-data/record-source updated chloride)))
    (is (contains? #{amine chloride} (sdf-data/selected-record-atom original #{amine chloride})))
    (is (contains? #{chloride added} (sdf-data/selected-record-atom extended #{chloride added})))
    (is (nil? (sdf-data/selected-record-atom original #{chloride sodium})))
    (is (= ["Amine reference" {"lot" "α\nline 2"} 1 2]
           [(:name salt) (:properties salt) (:mol-chiral salt) (count (m/components salt))]))
    (is (= ["Sodium acetate" {"sample" "acetate-salt"} 0]
           ((juxt :name :properties :mol-chiral) acetate)))
    (is (= (select-keys original [:nodes :bonds]) (select-keys updated [:nodes :bonds])))
    (is (= (get-in legacy [:records 0 :properties]) (get-in renamed [:records 0 :properties])))
    (is (not (chemistry/legacy-record? ethanol (:record (sdf-data/record-source
                                                       (sdf-data/set-record ethanol 1 "New structure" []) 1)))))
    (is (thrown-with-msg? cljs.core.ExceptionInfo #"SDF delimiters"
                          (sdf-data/set-record original chloride "Amine reference" [["lot" "A\n$$$$\nB"]])))
    (is (thrown-with-msg? cljs.core.ExceptionInfo #"unique"
                          (sdf-data/set-record original chloride "Amine reference" [["lot" "A"] ["lot" "B"]])))))

(deftest sdf-keeps-a-salt-and-its-data-in-one-record
  (let [salt (assoc m/blank :name "Sodium chloride" :properties {"sample" "salt α"}
                    :nodes {1 {:elem :Na :charge 1 :pos [0 0]} 2 {:elem :Cl :charge -1 :pos [20 0]}})
        ethanol (assoc ethanol :name "Ethanol" :properties {"sample" "control"})
        [salt-record alcohol-record :as parsed] (molfile/sdf-records (molfile/write-sdf [salt ethanol]))
        combined (chemistry/combine-records parsed)
        move #(m/transform-selection % #{[:nodes 2]} (fn [p] (v/translate p [9 5])))
        [salt-out ethanol-out :as output] (-> combined move svg/write svg/read
                                               chemistry/write-sdf molfile/sdf-records)
        [single :as standalone] (molfile/sdf-records (chemistry/write-sdf (move salt-record)))
        [legacy _ :as appended] (-> (dissoc salt-record :records)
                                    (m/append-document alcohol-record [50 0]) first chemistry/write-sdf molfile/sdf-records)]
    (is (= 2 (count output) (count appended)))
    (is (= 1 (count standalone)))
    (is (= #{{:elem :Na :charge 1} {:elem :Cl :charge -1}}
           (set (map #(select-keys % [:elem :charge]) (vals (:nodes salt-out))))))
    (is (= 2 (count (m/components salt-out)) (count (m/components single)) (count (m/components legacy))))
    (is (= "Sodium chloride" (:name salt-out) (:name single) (:name legacy)))
    (is (= {"sample" "salt α"} (:properties salt-out) (:properties single) (:properties legacy)))
    (is (= "Ethanol" (:name ethanol-out)))
    (is (= {"sample" "control"} (:properties ethanol-out)))))

(deftest sdf-selection-and-deletion-follow-the-original-atoms
  (let [input (assoc m/blank :name "Labelled pair" :properties {"sample" "original"}
                    :nodes {1 {:elem :C :pos [0 0]} 2 {:elem :Cl :charge -1 :pos [20 0]}})
        document (first (molfile/sdf-records (molfile/write-sdf [input])))
        selected (m/selected-document document #{[:nodes 2]})
        [replaced id] (m/add-atom (m/delete-selection document #{[:nodes 2]}) [24 12] {:elem :N})
        [source new :as output] (molfile/sdf-records (chemistry/write-sdf replaced))]
    (is (= #{2} (get-in selected [:records 0 :nodes])))
    (is (= "Labelled pair" (:name (first (molfile/sdf-records (chemistry/write-sdf selected))))))
    (is (= 2 id (count output)))
    (is (= "Labelled pair" (:name source)))
    (is (= #{"sample"} (set (keys (:properties source)))))
    (is (= :N (:elem (first (vals (:nodes new))))))
    (is (= "molsketch" (:name new)))
    (is (empty? (:properties new)))))

(deftest bonded-sdf-records-combine-data-and-report-the-merge
  (let [atom (fn [name props chiral]
               (assoc m/blank :name name :properties props :mol-chiral chiral
                      :nodes {1 {:elem :C :pos [0 0]}}))
        first-source (atom "First" {"sample" "first" "from-first" "a"} 1)
        second-source (atom "Second" {"sample" "second" "from-second" "b"} 0)
        document (chemistry/combine-records (molfile/sdf-records (molfile/write-sdf [first-source second-source])))
        joined (m/connect document 1 2)
        [record :as output] (molfile/sdf-records (chemistry/write-sdf joined))
        warnings (chemistry/mol-warnings joined :sdf)
        cut (m/delete-selection joined #{[:bonds (first (keys (:bonds joined)))]})]
    (is (= 1 (count output) (count (:bonds record))))
    (is (= 2 (count (:nodes record))))
    (is (= "First" (:name record)))
    (is (= {"sample" "first" "from-first" "a" "from-second" "b"} (:properties record)))
    (is (= 0 (:mol-chiral record)))
    (is (some #(str/includes? % "conflicting property values") warnings))
    (is (some #(str/includes? % "different chiral flags") warnings))
    (is (= ["First" "Second"] (mapv :name (molfile/sdf-records (chemistry/write-sdf cut)))))))

(deftest chemical-loss-is-explicit
  (is (thrown-with-msg? js/Error #"Expand these labels" (chemistry/write-mol (assoc-in ethanol [:nodes 3 :label] "OEt")))))

(deftest ctfile-aromatic-encoding-preserves-chemistry-and-authored-positions
  (async done
    (let [controls (cdxml/read (fs/readFileSync "test/fixtures/transfer/aromatic-ring-controls.cdxml" "utf8"))
          controls (update controls :bonds update-vals
                           (fn [bond]
                             (cond-> bond
                               (every? #(> (count (m/neighbours controls %)) 1) (:nodes bond))
                               (assoc :order 1.5))))
          fused (cdxml/read (fs/readFileSync "test/fixtures/native/aromatic-roundtrip.cdxml" "utf8"))
          naphthalene (some #(when (= 10 (count %)) %) (m/components fused))
          fused (-> (m/selected-document fused (m/molecular-items fused naphthalene))
                    (update :bonds update-vals #(assoc % :order 1.5)))
          graph (first (m/append-document controls fused [55 100]))
          pyrrole (some (fn [[id node]] (when (= 1 (:hydrogen-count node)) (m/component graph id))) (:nodes graph))
          old-mol (molfile/write (m/selected-document graph (m/molecular-items graph pyrrole)))
          opened (chemistry/read-mol old-mol)
          moved (m/transform-selection opened (m/all-items opened) (fn [[x y]] [(+ x 15) y]))
          positions #(mapv :pos (map val (sort-by key (:nodes %))))]
      (is (= 45 (count (filter #(= 1.5 (:order %)) (vals (:bonds graph))))))
      (is (= 4 (some :valence (vals (:nodes opened)))))
      (-> (js/Promise.all #js [(chemistry/export-ctfile graph :mol)
                              (chemistry/export-ctfile graph :sdf)
                              (chemistry/export-ctfile opened :mol)
                              (chemistry/export-ctfile moved :mol)])
          (.then (fn [[mol sdf untouched rewritten]]
                   (let [whole (molfile/read (:text mol))
                         records (molfile/sdf-records (:text sdf))
                         copied (molfile/read (:text rewritten))]
                     (is (= old-mol (:text untouched)))
                     (is (= 7 (count records)))
                     (is (every? #{1 2} (map :order (mapcat (comp vals :bonds) (concat [whole copied] records)))))
                     (is (= (count (:nodes graph)) (count (:nodes whole))))
                     (is (every? true? (map approx? (mapcat identity (positions graph))
                                                  (mapcat identity (positions whole)))))
                     (is (not-any? #(str/includes? % "could not be verified") (mapcat :warnings [mol sdf rewritten])))
                     (js/Promise.all #js [(chemistry/write-smiles graph)
                                         (chemistry/write-smiles whole)
                                         (chemistry/write-smiles copied)]))))
          (.then (fn [[source saved rewritten]]
                   (is (= source saved))
                   (is (= "c1cc[nH]c1" rewritten))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest ctfile-aromatic-encoding-keeps-query-bonds-and-reports-unverified-chemistry
  (async done
    (let [fixture (cdxml/read (fs/readFileSync "test/fixtures/transfer/aromatic-ring-controls.cdxml" "utf8"))
          [concrete query] (m/components fixture)
          graph (-> (m/selected-document fixture (m/molecular-items fixture (into concrete query)))
                    (update :bonds update-vals #(assoc % :order 1.5)))
          graph (assoc-in graph [:nodes (apply min query) :element-list] {:elements [:C :N]})
          [graph a] (m/add-atom graph [300 54])
          [graph b] (m/add-atom graph [314 54])
          graph (m/connect graph a b {:order 1.5})]
      (-> (chemistry/export-ctfile graph :mol)
          (.then (fn [{:keys [text warnings]}]
                   (let [bonds (vals (:bonds (molfile/read text)))]
                     (is (= {1 3, 2 3, 1.5 7} (frequencies (map :order bonds))))
                     (is (some #(str/includes? % "alternating bonds could not be verified") warnings)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-wavy-bond-and-absolute-centres-retain-their-meaning-in-ctfiles
  (async done
    (let [document (-> (fs/readFileSync "test/fixtures/native/ecdysteroid-unknown.cdx") cdx/read chemdraw/read)]
      (-> (js/Promise.all #js [(chemistry/export-ctfile document :mol)
                              (chemistry/export-ctfile document :sdf)])
          (.then (fn [result]
                   (let [[mol sdf] (array-seq result)
                         graphs [(chemistry/read-mol (:text mol)) (first (molfile/sdf-records (:text sdf)))]]
                     (doseq [graph graphs]
                       (is (= 1 (:mol-chiral graph)))
                       (is (= 1 (count (filter #(= :wavy (:display %)) (vals (:bonds graph)))))))
                     (js/Promise.all (into-array (map chemistry/export-smiles (cons document graphs)))))))
          (.then (fn [result] (is (apply = (array-seq result))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest combining-v2000-scopes-preserves-legacy-stereo-and-isotope-mass
  (async done
    (let [source (fs/readFileSync "test/fixtures/transfer/legacy-stereo.sdf" "utf8")
          original (mapv chemistry/display-mol (molfile/sdf-records source))
          combined (chemistry/combine-records original)
          [base incoming] (map #(dissoc % :properties :records) original)
          opened-then-inserted (first (m/append-document base incoming [60 0]))
          legacy-drawing (update combined :records #(mapv (fn [record] (dissoc record :mol-version)) %))
          left (apply min (:nodes (first (:records combined))))
          right (apply min (:nodes (second (:records combined))))
          joined (m/connect combined left right)]
      (is (= [:v2000 :v2000 :v2000 :v2000] (mapv :mol-version (m/drawing-records combined))))
      (-> (js/Promise.all #js [(chemistry/export-ctfile combined :mol)
                              (chemistry/export-ctfile combined :sdf)
                              (chemistry/export-ctfile joined :sdf)
                              (chemistry/export-ctfile legacy-drawing :mol)
                              (chemistry/export-ctfile opened-then-inserted :mol)])
          (.then (fn [results]
                   (let [[mol separated connected older inserted] (array-seq results)
                         graph (molfile/read (:text mol))
                         independent (molfile/sdf-records (:text separated))
                         [linked mixture unassigned :as merged] (molfile/sdf-records (:text connected))]
                     (is (= (:text mol) (:text older)))
                     (is (= {[:absolute] #{2} [:and 1] #{8 10}}
                            (m/stereo-groups (molfile/read (:text inserted)))))
                     (is (= :v3000 (:mol-version graph)))
                     (is (= {[:absolute] #{2} [:and 1] #{8 10} [:and 2] #{15}} (m/stereo-groups graph)))
                     (is (= 13 (get-in graph [:nodes 1 :isotope])))
                     (is (= 0 (:mol-chiral graph)))
                     (is (some #(str/includes? % "V3000 stereo groups") (:warnings mol)))
                     (is (empty? (:warnings separated)))
                     (is (= [1 0 0 0] (mapv :mol-chiral independent)))
                     (is (= [:v2000 :v2000 :v2000 :v2000] (mapv :mol-version independent)))
                     (is (= (mapv :properties original) (mapv :properties independent)))
                     (is (= 3 (count merged)))
                     (is (= {[:absolute] #{2} [:and 1] #{8 10}} (m/stereo-groups linked)))
                     (is (= [0 0 0] (mapv :mol-chiral merged)))
                     (is (= [:v3000 :v2000 :v2000] (mapv :mol-version merged)))
                     (is (every? #(empty? (m/stereo-groups %)) [mixture unassigned]))
                     (is (not-any? #(str/includes? % "uses the cleared flag") (:warnings connected)))
                     (js/Promise.all
                      #js [(chemistry/write-smiles graph)
                           (chemistry/export-smiles combined)
                           (chemistry/export-smiles legacy-drawing)
                           (chemistry/canonical-smiles
                            "[13CH3][C@H](O)C(=O)O.C[C@H](Br)[C@@H](Cl)CO.C[C@H](F)Cl.CC(O)C(=O)O |a:1,&1:7,9,&2:14|")]))))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest smiles-export-retains-the-selected-legacy-mixture
  (async done
    (let [source (fs/readFileSync "test/fixtures/transfer/legacy-stereo.sdf" "utf8")
          [absolute mixture _ unassigned :as records] (mapv chemistry/display-mol (molfile/sdf-records source))
          document (chemistry/combine-records records)
          ids (:nodes (second (m/drawing-records document)))
          selected (m/selected-document document (m/molecular-items document ids))]
      (-> (js/Promise.all #js [(chemistry/export-smiles selected)
                              (chemistry/export-smiles mixture)
                              (chemistry/canonical-smiles "C[C@H](Br)[C@@H](Cl)CO |&1:1,3|")
                              (chemistry/export-smiles absolute)
                              (chemistry/export-smiles unassigned)])
          (.then (fn [result]
                   (let [[copied standalone expected absolute unassigned] (array-seq result)]
                     (is (= expected copied standalone))
                     (is (= "[13CH3][C@H](O)C(=O)O" absolute))
                     (is (= "CC(O)C(=O)O" unassigned))
                     (-> (chemistry/read-smiles copied)
                         (.then (fn [pasted]
                                  (is (= {[:and 1] 2} (update-vals (m/stereo-groups pasted) count)))
                                  (chemistry/export-smiles pasted)))
                         (.then (fn [reopened] (is (= copied reopened))))))))
          (.then done)
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest insertion-retains-absolute-stereochemistry
  (let [fragment (assoc ethanol :mol-chiral 1)
        [document selection] (m/append-document m/blank fragment [40 50])
        restored (molfile/read (chemistry/write-mol (m/selected-document document selection)))
        sdf (molfile/sdf-records (chemistry/write-sdf document))]
    (is (= 1 (:mol-chiral restored)))
    (is (= 1 (:mol-chiral (first sdf))))))

(deftest svg-retains-the-editable-drawing
  (let [document (-> ethanol (assoc :name "<draw & edit>")
                     (assoc-in [:bonds 4 :display] :hash))]
    (is (= document (svg/read (svg/write document)))))
  (is (thrown-with-msg? js/Error #"no supported vector artwork" (svg/read "<svg xmlns='http://www.w3.org/2000/svg'/>"))))

(deftest large-connection-tables
  (let [document (assoc m/blank :nodes (into {} (for [i (range 1001)] [i {:pos [(* i 14) 0]}])))
        text (molfile/write document)]
    (is (.includes text "V3000"))
    (is (= 1001 (count (:nodes (molfile/read text)))))))

(deftest unsupported-mol-annotations-are-retained-and-reported
  (let [text (str/replace (molfile/write ethanol) "M  END" "M  STY  1   1 SUP\nM  END")
        document (molfile/read text)]
    (is (seq (:warnings document)))
    (is (= text (molfile/write document)))
    (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol document)))))

(deftest stereochemical-smiles-roundtrips
  (async done
    (-> (js/Promise.all
         (clj->js
          (for [smiles ["C[C@H](O)C(=O)O" "C[C@@H](O)C(=O)O" "F/C=C/F" "F/C=C\\F"
                        "[13CH3][NH3+]" "c1ccncc1" "c1cc[nH]c1" "[Na+].[Cl-]" "[CH2]C" "[H][C@@](F)(Cl)Br"]]
            (-> (chemistry/canonical-smiles smiles)
                (.then (fn [expected]
                         (-> (chemistry/read-smiles smiles)
                             (.then (fn [document]
                                      (is (approx? (get-in document [:style :bond-length]) (or (m/median-bond-length document)
                                                                                             (get-in document [:style :bond-length]))))
                                      (-> (chemistry/write-smiles document)
                                          (.then #(is (= expected %) (str "SMILES round trip: " smiles)))))))))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest cleanup-retains-identity
  (async done
    (let [original (atom nil) expected (atom nil)]
      (-> (chemistry/read-smiles "C[C@@H](O)C(=O)O")
          (.then (fn [document]
                   (let [distorted (assoc-in document [:nodes 1 :pos] [-80 70])]
                     (reset! original distorted)
                     (chemistry/write-smiles distorted))))
          (.then (fn [smiles] (reset! expected smiles) (chemistry/clean-up @original)))
          (.then (fn [tidy]
                   (is (= (set (keys (:nodes @original))) (set (keys (:nodes tidy)))))
                   (is (= (count (:bonds @original)) (count (:bonds tidy))))
                   (chemistry/write-smiles tidy)))
          (.then (fn [smiles] (is (= @expected smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest cleanup-keeps-the-branch-attachment-and-stereochemistry
  (async done
    (-> (chemistry/read-smiles "C[C@H](O)CC/C=C/F")
        (.then (fn [reference]
                 (let [attachment (some (fn [[id bond]] (when (= #{2 4} (:nodes bond)) id)) (:bonds reference))
                       distorted (m/transform-selection reference (into #{} (map #(vector :nodes %) [5 6 7 8]))
                                                        #(v/translate % [9 10]))
                       caption (m/next-id distorted)
                       offset [4 -34]
                       before (assoc-in distorted [:objects caption]
                                        {:kind :text :text "Terminal assignment"
                                         :pos (v/translate (get-in distorted [:nodes 8 :pos]) offset)
                                         :mol-data {:field "Assignment" :atoms #{8} :anchor 8}})]
                   (-> (chemistry/branch-cleanups before attachment)
                       (.then (fn [sides]
                                (let [{:keys [preview error]} (first (filter #(= 2 (:fixed %)) sides))
                                      [x y] (get-in preview [:nodes 8 :pos])
                                      panel (assoc (shapes/from-corners :rectangle
                                                                        [(- x 1) (- y 1)] [(+ x 1) (+ y 1)])
                                                   :filled? true)
                                      obstructed (assoc-in before [:objects (m/next-id before)] panel)]
                                  (is (some? preview) error)
                                  (is (= (select-keys (:nodes before) [1 2 3 4])
                                         (select-keys (:nodes preview) [1 2 3 4])))
                                  (is (= (get-in before [:bonds attachment]) (get-in preview [:bonds attachment])))
                                  (is (not= (get-in before [:nodes 8 :pos]) (get-in preview [:nodes 8 :pos])))
                                  (is (< (v/distance (get-in preview [:objects caption :pos]) (v/translate [x y] offset)) 1e-8))
                                  (is (= (get-in before [:objects caption :mol-data]) (get-in preview [:objects caption :mol-data])))
                                  (js/Promise.all #js [(chemistry/write-smiles before)
                                                       (chemistry/write-smiles preview)
                                                       (chemistry/branch-cleanups obstructed attachment)]))))))))
        (.then (fn [result]
                 (is (= "C[C@H](O)CC/C=C/F" (aget result 0) (aget result 1)))
                 (let [{:keys [preview error]} (first (filter #(= 2 (:fixed %)) (aget result 2)))]
                   (is (nil? preview))
                   (is (= "The cleaned branch would overlap nearby artwork" error)))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest cleanup-keeps-complete-molecules-in-place
  (async done
    (-> (chemistry/read-smiles "F/C=C\\F")
        (.then (fn [alkene]
                 (let [left (-> ethanol
                                (assoc-in [:nodes 2 :pos] [14 -19])
                                (assoc-in [:nodes 3 :label-alignment] :right)
                                (assoc-in [:style :bond-length] 19)
                                (assoc-in [:bonds 4 :display] :bold)
                                (assoc-in [:bonds 5 :display] :dash))
                       right (assoc-in alkene [:nodes 1 :pos] [-22 14])
                       [document _ ids] (m/append-document m/blank left [65 70])
                       left-ids (mapv #(ids [:nodes %]) [1 2 3])
                       [document _ ids] (m/append-document document right [230 70])
                       right-ids (mapv #(ids [:nodes %]) [1 2 3 4])
                       arrow (m/next-id document)
                       caption (inc arrow)
                       document (assoc document :objects {arrow {:kind :arrow :from [125 66] :to [176 66]}
                                                         caption {:kind :text :text "Starting material" :pos [65 100]}})
                       [document _ group] (m/group-items document #{[:nodes (first left-ids)] [:objects caption]})
                       positions (fn [doc ids] (mapv #(get-in doc [:nodes % :pos]) ids))
                       center (fn [doc ids] (chemistry/centroid (positions doc ids)))]
                   (is (thrown-with-msg? js/Error #"molecular structure"
                                         (chemistry/clean-up document #{[:objects arrow]})))
                   (-> (js/Promise.all #js [(chemistry/clean-up document #{[:nodes (second left-ids)]})
                                            (chemistry/clean-up document #{[:groups group]})
                                            (chemistry/clean-up document)
                                            (chemistry/write-smiles document)])
                       (.then (fn [[part grouped all identity]]
                                (is (= part grouped))
                                (is (= (positions document right-ids) (positions part right-ids)))
                                (is (not= (positions document left-ids) (positions part left-ids)))
                                (is (not= (positions document right-ids) (positions all right-ids)))
                                (is (= (select-keys document [:objects :groups :bonds])
                                       (select-keys all [:objects :groups :bonds])))
                                (is (= :right (get-in all [:nodes (peek left-ids) :label-alignment])))
                                (doseq [ids [left-ids right-ids]]
                                  (is (< (v/distance (center document ids) (center all ids)) 1e-8)))
                                (doseq [[a b] (partition 2 1 (positions all left-ids))]
                                  (is (approx? (v/distance a b) 19)))
                                (-> (chemistry/write-smiles all)
                                    (.then #(is (= identity %))))))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest cleanup-transports-a-mechanism-arrow-through-both-attachments
  (async done
    (let [before (cdxml/read (fs/readFileSync "test/fixtures/transfer/distorted-ketone.cdxml" "utf8"))
          exported (cdxml/read (fs/readFileSync "test/fixtures/transfer/cleanup-mechanism.cdxml" "utf8"))
          resaved (-> (fs/readFileSync "test/fixtures/native/cleanup-mechanism.cdx") cdx/read chemdraw/read)
          arrow (fn [doc] (first (filter #(= :arrow (:kind %)) (vals (:objects doc)))))
          original (arrow before)
          oxygen (get-in original [:anchors :to :item])
          tip-offset (fn [doc] (v/displacement (:pos (get-in doc oxygen)) (:to (arrow doc))))]
      (-> (chemistry/clean-up before #{oxygen})
          (.then (fn [cleaned]
                   (let [fitted (arrow cleaned)
                         native (arrow resaved)]
                     (is (= (:anchors original) (:anchors fitted)))
                     (is (approx? 0 (v/distance (tip-offset before) (tip-offset cleaned))))
                     (is (< 3 (v/distance (:from original) (:from fitted))))
                     (is (= (select-keys (:nodes before) [8 9]) (select-keys (:nodes cleaned) [8 9])))
                     (is (approx? (get-in original [:arc :angle]) (get-in fitted [:arc :angle])))
                     (is (= 2 (:order (get-in resaved (get-in native [:anchors :from :item])))))
                     (is (= :O (:elem (get-in resaved (get-in native [:anchors :to :item])))))
                     (is (approx? 0.5 (get-in native [:anchors :from :fraction])))
                     (doseq [end [:from :to]]
                       (is (< (v/distance (end fitted) (end (arrow exported))) 0.01))
                       (is (< (v/distance (end native) (end (arrow exported))) 0.01)))
                     (js/Promise.all (into-array (map chemistry/write-smiles [before cleaned resaved]))))))
          (.then (fn [smiles]
                   (is (= ["CC.CC(C)=O" "CC.CC(C)=O" "CC.CC(C)=O"] (vec smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest cleanup-reports-unverified-molecules
  (async done
    (let [distorted (assoc-in ethanol [:nodes 2 :pos] [10 -24])
          placeholder (assoc-in ethanol [:nodes 3 :label] "R1")
          [document items] (m/append-document distorted placeholder [100 60])
          unchecked (m/selected-document document items)]
      (-> (chemistry/cleanup-result document #{})
          (.then (fn [{:keys [document cleaned skipped]}]
                   (is (= 1 cleaned (count skipped)))
                   (is (str/includes? (:error (first skipped)) "R1"))
                   (is (not= (get-in distorted [:nodes 2 :pos]) (get-in document [:nodes 2 :pos])))
                   (is (= (:nodes unchecked) (select-keys (:nodes document) (keys (:nodes unchecked)))))
                   (chemistry/clean-up document)))
          (.then (fn [_] (is false "Atomic cleanup must report the unsupported component") (done)))
          (.catch (fn [error] (is (str/includes? (.-message error) "R1")) (done)))))))

(deftest cleanup-skips-a-molecule-when-every-orientation-crosses-its-neighbour
  (async done
    (let [document (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [4 0]}
                                             3 {:pos [-1.5 -3.5]} 4 {:pos [5.5 -3.5]}
                                             5 {:pos [5.5 3.5]} 6 {:pos [-1.5 3.5]}
                                             7 {:pos [100 0]} 8 {:pos [106 0]}})
                       (m/connect 1 2) (m/connect 3 4) (m/connect 4 5)
                       (m/connect 5 6) (m/connect 6 3) (m/connect 7 8))
          selection #{[:nodes 1] [:nodes 7]}]
      (-> (chemistry/cleanup-result document selection)
          (.then (fn [{cleaned :document :keys [skipped] count :cleaned}]
                   (is (= 1 count))
                   (is (= [{:atoms [1 2] :error "Cleaned geometry would overlap nearby artwork"}] skipped))
                   (is (= (select-keys (:nodes document) (range 1 7)) (select-keys (:nodes cleaned) (range 1 7))))
                   (is (approx? (get-in document [:style :bond-length])
                                (v/distance (get-in cleaned [:nodes 7 :pos]) (get-in cleaned [:nodes 8 :pos]))))
                   (is (= (:bonds document) (:bonds cleaned)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest cleanup-avoids-new-stroke-contact-and-retains-an-existing-crossing
  (async done
    (-> (js/Promise.all
         (into-array
          (for [[x expected-angle] [[-5.5 30] [1 0]]
                :let [document (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [4 0]}
                                                         3 {:pos [x -12]} 4 {:pos [x 12]}})
                                   (m/connect 1 2) (m/connect 3 4))]]
            (-> (chemistry/clean-up document #{[:nodes 1]})
                (.then (fn [cleaned]
                         (let [a (get-in cleaned [:nodes 1 :pos]) b (get-in cleaned [:nodes 2 :pos])]
                           (is (approx? expected-angle (abs (v/angle (v/displacement a b)))))
                           (is (approx? (get-in document [:style :bond-length]) (v/distance a b)))
                           (is (= (select-keys (:nodes document) [3 4]) (select-keys (:nodes cleaned) [3 4]))))))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest cleanup-clears-stationary-ink-and-keeps-existing-contacts
  (async done
    (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [4 0]}}) (m/connect 1 2))
          box (fn [a b] (assoc (shapes/from-corners :rectangle a b) :filled? true))
          panel (box [5.5 -1] [10 1])
          svg-panel (fn [ink]
                      (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='4.5pt' height='2pt' "
                                        "viewBox='0 0 4.5 2'>" ink "</svg>")
                            [graphic] (svg-artwork/from-source source)]
                        (merge graphic (select-keys panel [:center :major :minor]))))
          note (assoc base :objects {8 {:kind :text :pos [0 0] :text "TLC"}})
          [l top _ bottom] (drawing/bounds note [] [8])
          note (assoc-in note [:objects 8 :pos] [(- 5.5 l) (- (/ (+ top bottom) 2))])
          labelled (assoc-in base [:nodes 2] {:pos [4 0] :elem :O :hydrogen-count 1})
          [_ top right bottom] (drawing/bounds labelled [2] [])
          middle (/ (+ top bottom) 2)
          label-blocker (box [(+ right 1) (- middle 0.6)] [(+ right 7) (+ middle 0.6)])
          cases [[(assoc base :objects {8 panel}) true]
                 [(assoc base :objects {8 (svg-panel "<rect width='4.5' height='2'/>")}) true]
                 [(assoc base :objects {8 (svg-panel "<rect width='4.5' height='0.2'/>")}) false]
                 [note true]
                 [(assoc-in base [:nodes 8] {:pos [10 0] :elem :N}) true]
                 [(assoc labelled :objects {8 label-blocker}) true]
                 [(assoc base :objects {8 (assoc panel :layer -1)}) false]
                 [(assoc base :objects {8 (box [3 -1] [10 1])}) false]
                 [(assoc base :objects {8 (shapes/from-corners :rectangle [-12 -6] [14 6])}) false]]]
      (-> (js/Promise.all
           (into-array
            (for [[document turned?] cases]
              (-> (chemistry/clean-up document #{[:nodes 1]})
                  (.then (fn [cleaned]
                           (let [a (get-in cleaned [:nodes 1 :pos])
                                 b (get-in cleaned [:nodes 2 :pos])]
                             (is (= turned? (> (abs (v/angle (v/displacement a b))) 1)))
                             (is (approx? (get-in document [:style :bond-length]) (v/distance a b)))
                             (is (approx? 0 (v/distance [2 0] (chemistry/centroid [a b]))))
                             (is (= (get-in document [:nodes 8]) (get-in cleaned [:nodes 8])))
                             (is (= (:objects document) (:objects cleaned))))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest reaction-cleanup-matches-browser-and-chemdraw-saves
  (async done
    (let [read-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" %) "utf8"))
          before (read-xml "transfer/crowded-reaction-before-cleanup.cdxml")
          browser (read-xml "transfer/cleaned-crowded-reaction.cdxml")
          native (read-xml "native/cleaned-crowded-reaction.cdxml")
          steps (vec (mapcat val (:schemes before)))
          [first-arrow second-arrow] (mapv (comp first :arrows) steps)
          caption (get-in steps [0 :above 0 :object])
          layout-points (fn [document]
                          (let [steps (mapcat val (:schemes document))]
                            (concat (for [id (sort (keys (:nodes before)))] (get-in document [:nodes id :pos]))
                                    (for [step steps id (:arrows step) end [:from :to]] (get-in document [:objects id end]))
                                    (for [step steps {:keys [object]} (:above step) :when object]
                                      (get-in document [:objects object :pos])))))
          participants (fn [document] (mapv (juxt :reactants :products :above) (mapcat val (:schemes document))))]
      (-> (chemistry/clean-up before #{[:bonds 3]})
          (.then (fn [cleaned]
                   (is (not= (get-in before [:objects first-arrow]) (get-in cleaned [:objects first-arrow])))
                   (is (not= (get-in before [:objects caption :pos]) (get-in cleaned [:objects caption :pos])))
                   (is (= (get-in before [:objects second-arrow]) (get-in cleaned [:objects second-arrow])))
                   (doseq [saved [browser native]]
                     (is (= (participants before) (participants cleaned) (participants saved)))
                     (is (= 20 (count (layout-points cleaned)) (count (layout-points saved))))
                     (is (< (apply max (map v/distance (layout-points cleaned) (layout-points saved))) 0.01))
                     (is (= 13 (count (:bonds saved)))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest cleanup-on-the-private-reference-keeps-reaction-artwork
  (when-let [path (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (async done
      (let [document (cdxml/read (fs/readFileSync path "utf8"))]
        (-> (chemistry/cleanup-result document #{})
            (.then (fn [{after :document :keys [cleaned skipped]}]
                     (println "Reference cleanup:" cleaned "molecules edited," (count skipped) "skipped")
                     (is (= 24 cleaned))
                     (is (empty? skipped))
                     (is (= (select-keys document [:objects :groups :schemes :warnings])
                            (select-keys after [:objects :groups :schemes :warnings])))
                     (is (= (set (keys (:nodes document))) (set (keys (:nodes after)))))
                     (done)))
            (.catch (fn [error] (is false (str error)) (done))))))))

(deftest generated-caffeine-has-upright-ring-sides
  (async done
    (let [smiles "Cn1c(=O)c2c(ncn2C)n(C)c1=O"
          check-sides (fn [document]
                        (doseq [[a b] [[5 6] [13 2]]]
                          (let [[[ax ay] [bx by]] (map #(get-in document [:nodes % :pos]) [a b])]
                            (is (< (abs (- ax bx)) 0.001))
                            (is (> (abs (- ay by)) 14)))))]
      (-> (chemistry/with-molecule smiles
            (fn [^js molecule]
              (.set_new_coords molecule true)
              (chemistry/read-mol (.get_molblock molecule))))
          (.then (fn [original]
                   (-> (chemistry/read-smiles smiles)
                       (.then (fn [document]
                                (check-sides document)
                                (let [distance (fn [doc [a b]]
                                                 (v/distance (get-in doc [:nodes a :pos]) (get-in doc [:nodes b :pos])))
                                      errors (for [a (keys (:nodes original)) b (keys (:nodes original)) :when (< a b)]
                                               (abs (- (distance original [a b]) (distance document [a b]))))]
                                  (is (< (apply max errors) 1e-8) "Uprighting is a rigid rotation"))
                                (chemistry/clean-up document))))))
          (.then (fn [cleaned]
                   (check-sides cleaned)
                   (js/Promise.all #js [(chemistry/write-smiles cleaned) (chemistry/canonical-smiles smiles)])))
          (.then (fn [result] (is (= (aget result 0) (aget result 1))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
