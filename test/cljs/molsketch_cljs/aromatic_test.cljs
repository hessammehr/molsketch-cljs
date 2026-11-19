(ns molsketch-cljs.aromatic-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.emf-test :refer [records]]
            ["fs" :as fs]))

(defn native-circles [tree]
  (filter #(and (= 0x8007 (:tag %)) (= 1 (chemdraw/number-prop % 0xa04 0))) (source/objects tree)))

(defn printed-mark [document]
  (drawing/delocalized-shape document (-> document m/current-aromatic first :systems first)))

(deftest benzene-switches-appearance-while-keeping-its-chemical-graph
  (async done
    (-> (chemistry/read-smiles "c1ccccc1")
        (.then (fn [benzene]
                 (-> (chemistry/aromatic-depiction benzene #{} :circle)
                     (.then (fn [{:keys [document]}]
                              (let [system (-> document m/current-aromatic first :systems first)
                                    [tag attrs] (drawing/delocalized-shape document system)
                                    broken (assoc-in document [:bonds (first (sort (:bonds system))) :order] 3)
                                    copied (first (m/append-document document document [50 0]))
                                    native (chemdraw/read (chemdraw/write document))]
                                (is (= :circle tag))
                                (is (= (get-in document [:style :line-width]) (:stroke-width attrs)))
                                (is (< (abs (- 6.608 (:r attrs))) 0.003))
                                (is (= (:bonds benzene) (:bonds document)))
                                (is (= 2 (count (m/current-aromatic copied))))
                                (is (empty? (m/current-aromatic broken)))
                                (is (= document (svg/read (svg/write document))))
                                (is (empty? (native-circles (chemdraw/write document))))
                                (is (some #(str/includes? % "SVG or EMF") (chemdraw/bond-warnings document)))
                                (is (= {1 3, 2 3} (frequencies (map :order (vals (:bonds native))))))
                                (is (= 1 (count (filter (fn [[tag]] (= 42 tag)) (records (emf/write document))))))
                              (js/Promise.all #js [(chemistry/write-smiles document)
                                                   (chemistry/aromatic-depiction document #{} :bonds)
                                                   (js/Promise.resolve benzene)
                                                   (chemistry/write-smiles (cdxml/read (cdxml/write document)))])))))))
        (.then (fn [results]
                 (is (= "c1ccccc1" (aget results 0) (aget results 3)))
                 (is (= (aget results 2) (:document (aget results 1)))) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest ring-perception-distinguishes-fused-aromatic-and-localized-edges
  (async done
    (let [inputs ["c1ccc2ccccc2c1" "c1ccc2[nH]ccc2c1" "C1=CC=CC=CC=C1" "c1ccc2c(c1)CCC2"
                  "Cn1c(=O)c2c(ncn2C)n(C)c1=O" "c1ccc2cccc-2cc1" "c1cc2ccc3cccc4ccc(c1)c2c34"
                  "c1cc[nH]c1" "c1cc[cH-]c1"]]
      (-> (js/Promise.all (into-array (map chemistry/read-smiles inputs)))
          (.then (fn [molecules]
                   (js/Promise.all (into-array (map #(chemistry/aromatic-depiction % #{} :circle) (array-seq molecules))))))
          (.then (fn [results]
                   (let [documents (mapv :document (array-seq results))
                         systems (mapv #(mapcat :systems (m/current-aromatic %)) documents)
                         [naphthalene indole nonaromatic indane caffeine azulene pyrene] (mapv first systems)
                         fused (map vector [naphthalene indole caffeine azulene pyrene] (map documents [0 1 4 5 6]))
                         crowded (assoc-in (documents 4) [:nodes (first (:boundary caffeine)) :style :font-size] 108)
                         pyrrole (documents 7)
                         [pyrrole-tag {:keys [cx cy r stroke-width]}] (printed-mark pyrrole)
                         nitrogen (some (fn [[id atom]] (when (= :N (:elem atom)) id)) (:nodes pyrrole))
                         label-box (:box (drawing/label-layout pyrrole nitrogen))
                         label-gap (- (aromatic/box-distance [cx cy] label-box) r (/ stroke-width 2))
                         [cyclopentadienide-tag cyclopentadienide-circle] (printed-mark (documents 8))
                         larger-pyrrole (-> pyrrole
                                            (assoc-in [:style :bond-spacing-abs] 2.59)
                                            (m/transform-selection #{} (fn [pos] (mapv #(* 2 %) pos))))
                         [_ larger-pyrrole-circle] (printed-mark larger-pyrrole)
                         azulene-doc (documents 5)
                         [_ _ & azulene-circles] (drawing/delocalized-shape azulene-doc azulene)
                         azulene-radii (zipmap (map count (drawing/aromatic-faces azulene-doc azulene))
                                              (map #(get-in % [1 :r]) azulene-circles))]
                     (is (= [10 9 nil 6] (mapv #(when % (count (:boundary %))) [naphthalene indole nonaromatic indane])))
                     (is (= [2 2] (mapv #(count (:seams %)) [naphthalene indole])))
                     (is (= [[6 6] [5 6] [5 6] [5 7] [6 6 6 6]]
                            (mapv (fn [[system doc]] (sort (map count (drawing/aromatic-faces doc system)))) fused)))
                     (doseq [[expected [system doc]] (map vector [2 2 2 2 4] fused)]
                       (let [[tag _ & circles] (drawing/delocalized-shape doc system)]
                         (is (= :g tag))
                         (is (= (repeat expected :circle) (map first circles)))
                         (is (= expected (count (filter #(= 42 (first %)) (records (emf/write doc))))))))
                     (is (some #(str/includes? % "SVG or EMF") (chemdraw/bond-warnings (first documents))))
                     (is (not (:fused? indane)))
                     (is (:fused? caffeine))
                     (is (= :circle pyrrole-tag))
                     (is (= :circle cyclopentadienide-tag))
                     (is (< 6.99 r 7.02))
                     (is (< 0.22 label-gap))
                     (is (< 7.61 (:r cyclopentadienide-circle) 7.64))
                     (is (< 16.23 (:r larger-pyrrole-circle) 16.27))
                     (is (< 7.51 (azulene-radii 5) 7.55))
                     (is (< 5.37 (azulene-radii 7) 5.39))
                     (is (nil? (drawing/delocalized-shape crowded caffeine))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))


(deftest native-circle-encoding-follows-the-editable-ring
  (async done
    (-> (chemistry/read-smiles "c1cc[nH]c1")
        (.then #(chemistry/aromatic-depiction % #{} :circle))
        (.then (fn [{:keys [document]}]
                 (let [tree (chemdraw/write document)
                       xml (cdxml/read (cdxml/write document))
                       binary (chemdraw/read (cdx/read (cdx/write tree)))
                       o (first (native-circles tree))
                       shifted (m/transform-selection xml #{} (fn [[x y]] [(+ x 70) (+ y 40)]))
                       duplicate (first (m/append-document xml xml [80 0]))
                       scaled (m/transform-selection xml #{} #(mapv (partial * 2) %))
                       subset (m/selected-document xml #{[:nodes (first (sort (keys (:nodes xml))))]})
                       bond-lines (dissoc xml :aromatic)
                       bond-lines-tree (chemdraw/write bond-lines)]
                   (is (= 1 (count (native-circles tree))))
                   (is (= (m/current-aromatic xml) (m/current-aromatic binary)))
                   (is (= (printed-mark xml) (printed-mark binary)))
                   (is (< (abs (- (get-in (printed-mark document) [1 :r])
                                  (get-in (printed-mark xml) [1 :r]))) 0.0001))
                   (is (= 70 (- (get-in (printed-mark shifted) [1 :cx]) (get-in (printed-mark xml) [1 :cx]))))
                   (is (= 1 (count (native-circles (chemdraw/write shifted)))))
                   (is (= 2 (count (native-circles (chemdraw/write duplicate)))))
                   (is (empty? (native-circles (chemdraw/write subset))))
                   (is (empty? (native-circles (chemdraw/write scaled))))
                   (is (empty? (native-circles bond-lines-tree)))
                   (is (= {1 3, 2 2} (frequencies (map :order (vals (:bonds (chemdraw/read bond-lines-tree)))))))
                   (is (= 4 (chemdraw/number-prop o 0xa00 0)))
                   (js/Promise.all #js [(chemistry/write-smiles document)
                                        (chemistry/write-smiles xml)
                                        (chemistry/write-smiles binary)]))))
        (.then (fn [result] (is (apply = (array-seq result))) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest native-ring-controls-show-when-circle-recognition-changes-chemistry
  (async done
    (let [filename "aromatic-ring-controls.cdxml"
          original (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" filename) "utf8"))
          saved (cdxml/read (fs/readFileSync (str "test/fixtures/native/" filename) "utf8"))
          order-counts (fn [document]
                         (mapv (fn [fragment]
                                 (count (filter #(and (= 0x8005 (:tag %))
                                                      (= 128 (chemdraw/number-prop % 0x600 1))) (:children fragment))))
                               (filter #(= 0x8003 (:tag %)) (source/objects (get-in document [:cdx-source :tree])))))
          safe-groups (for [[id members] (:groups saved)
                            :let [caption (some (fn [[kind member]] (when (= kind :objects)
                                                                    (get-in saved [:objects member :text]))) members)]
                            :when (#{"Benzene 6.86 pt" "Pyridine" "Toluene"} caption)] [:groups id])
          safe (m/selected-document saved (m/expand-selection saved (set safe-groups)))]
      (is (= [6 6 6 5 5 6] (order-counts original)))
      (is (= [6 0 6 4 4 6] (order-counts saved)))
      (is (= 3 (count (m/current-aromatic saved))))
      (is (= 3 (count (native-circles (chemdraw/write safe)))))
      (-> (chemistry/write-smiles safe)
          (.then (fn [smiles] (is (= "Cc1ccccc1.c1ccccc1.c1ccncc1" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(defn circle-geometry [document]
  (sort (for [entry (m/current-aromatic document)
              system (:systems entry)
              :let [[tag attrs & faces] (drawing/delocalized-shape document system)]
              [kind circle] (if (= :g tag) faces [[tag attrs]])
              :when (= :circle kind)]
          ((juxt :cx :cy :r) circle))))

(deftest native-resaves-preserve-aromatic-chemistry-and-depiction
  (async done
    (let [base "test/fixtures/native/aromatic-roundtrip"
          source (native/read (fs/readFileSync "test/fixtures/transfer/aromatic-roundtrip.molsketch" "utf8"))
          xml (fs/readFileSync (str base ".cdxml") "utf8")
          input (fs/readFileSync (str base ".cdx"))]
      (-> (js/Promise.all #js [(transfer/read-text xml) (transfer/read-binary input)])
          (.then (fn [documents]
                   (is (= xml (cdxml/write (aget documents 0))))
                   (doseq [document (array-seq documents)]
                     (let [circles (circle-geometry document)]
                       (is (= 6 (count circles)))
                       (is (= 1 (count (native-circles (chemdraw/write document)))))
                       (is (= [30 32] (mapv #(count (get document %)) [:nodes :bonds])))
                       (is (every? true? (map (fn [before after] (every? #(< (abs %) 0.01) (map - before after)))
                                              (circle-geometry source) circles)))))
                   (js/Promise.all (into-array (map chemistry/write-smiles (cons source (array-seq documents)))))))
          (.then (fn [identities]
                   (is (= (repeat 3 "c1cc[nH]c1.c1ccc2[nH]ccc2c1.c1ccc2ccccc2c1.c1ccccc1")
                          (array-seq identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-depiction-tags-require-complete-aromatic-bonds
  (async done
    (let [style {:line-width 0.91 :radius-ratio 0.44 :color "#3B7E88"}]
      (-> (chemistry/read-smiles "c1ccc2ccccc2c1")
          (.then #(chemistry/aromatic-depiction % #{} :circle))
          (.then (fn [{:keys [document]}]
                   (let [document (assoc-in document [:aromatic 0 :systems 0 :circle-style] style)
                         xml (cdxml/write document)]
                     (js/Promise.all
                      #js [(transfer/read-text xml)
                           (transfer/read-binary (cdx/write (chemdraw/write document)))
                           (transfer/read-text (str/replace xml "Order=\"2\"" "Order=\"1\""))
                           (transfer/read-text (str/replace-first xml "aromatic-presentation" "unknown-presentation"))]))))
          (.then (fn [documents]
                   (doseq [document (take 2 (array-seq documents))]
                     (is (= style (-> document m/current-aromatic first :systems first :circle-style)))
                     (is (= 2 (count (circle-geometry document))))
                     (is (not (str/includes? (cdxml/write (dissoc document :aromatic)) "aromatic-presentation"))))
                   (is (empty? (m/current-aromatic (aget documents 2))))
                   (is (empty? (m/current-aromatic (aget documents 3))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
