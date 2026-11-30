(ns molsketch-cljs.aromatic-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.aromatic-review :as review]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.circle-style :as circle-style]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-aromatic :as circular]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.emf-test :refer [records]]
            ["fs" :as fs]))

(defn native-circles [tree]
  (filter #(and (= 0x8007 (:tag %)) (= 1 (chemdraw/number-prop % 0xa04 0))) (source/objects tree)))

(defn printed-mark [document]
  (drawing/delocalized-shape document (-> document m/current-aromatic first :systems first)))

(deftest condensed-circles-keep-their-face-style-in-both-depictions
  (async done
    (let [source (native/read (fs/readFileSync "test/fixtures/transfer/expanded-aromatic-circles.molsketch" "utf8"))
          native "test/fixtures/native/condensed-aromatic-circles"
          rings (into #{} (mapcat (fn [{:keys [seams boundary]}] (into seams boundary)))
                      (mapcat :systems (m/current-aromatic source)))
          marks (fn [document]
                  (->> (m/current-aromatic document) (mapcat :systems)
                       (mapcat #(drawing/aromatic-circles document %))
                       (map (comp second :shape)) (sort-by :cx)))
          expected (marks source)
          expand (fn [document]
                   (let [root (ffirst (filter (comp :abbreviation val) (:nodes document)))]
                     (is (= 1 (count (:bonds document))))
                     (is (= 1 (count (get-in document [:nodes root :abbreviation :aromatic]))))
                     (abbreviations/expand document root)))
          verify (fn [drawing]
                   (let [actual (marks drawing)]
                     (is (= 2 (count expected) (count actual)))
                     (is (= 12 (count (:bonds drawing))))
                     (doseq [[original restored] (map vector expected actual)]
                       (is (= (str/lower-case (:stroke original)) (str/lower-case (:stroke restored))))
                       (is (< (abs (- (:r original) (:r restored))) 0.005))
                       (is (< (abs (- (:stroke-width original) (:stroke-width restored))) 0.005))))
                   (chemistry/write-smiles drawing))
          visible (-> (js/Promise.all #js [(transfer/read-binary (fs/readFileSync (str native ".cdx")))
                                            (transfer/read-text (fs/readFileSync (str native ".cdxml") "utf8"))])
                      (.then (fn [documents]
                               (js/Promise.all (into-array (map (comp verify expand) (array-seq documents)))))))
          hidden (-> (chemistry/aromatic-depiction source #{} :bonds)
                     (.then (fn [{:keys [document]}]
                              (let [[condensed] (abbreviations/condense document (m/molecular-items document rings) "Nap" nil)]
                                (is (some #(str/includes? % "expands condensed rings as bond lines")
                                          (chemdraw/export-warnings (first (abbreviations/condense source (m/molecular-items source rings) "Nap" nil)))))
                                (transfer/read-text (cdxml/write condensed)))))
                     (.then (fn [document]
                              (let [expanded (expand document)]
                                (is (empty? (marks expanded)))
                                (-> (chemistry/aromatic-depiction expanded #{} :circle)
                                    (.then (fn [{:keys [document]}] (verify document))))))))]
      (-> (js/Promise.all #js [visible hidden])
          (.then (fn [results]
                   (is (= (repeat 3 "Cc1ccc2ccccc2c1")
                          (conj (vec (aget results 0)) (aget results 1))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest chem-draw-circle-artwork-restores-only-intact-projections
  (let [document (native/read (fs/readFileSync "test/fixtures/transfer/aromatic-roundtrip.molsketch" "utf8"))
        tree (cdx/read (chemdraw/write-binary document true))
        groups (filter #(= 0x8002 (:tag %)) (source/objects tree))
        group (apply min-key #(count (:children %)) groups)
        fragment (first (filter #(= 0x8003 (:tag %)) (:children group)))
        atom (first (filter #(= 0x8004 (:tag %)) (:children fragment)))
        curve (first (filter #(= 0x8008 (:tag %)) (:children group)))
        edit (fn [id f]
               (letfn [(visit [object]
                         (if (= id (:id object)) (f object)
                           (update object :children #(mapv visit %))))]
                 (visit tree)))
        hidden (fn [drawing] (filter :hidden? (vals (:bonds drawing))))
        diagnostic? (fn [drawing] (some #(= :edited-aromatic-artwork (:kind %)) (:warnings drawing)))
        restored (chemdraw/read tree)]
    (is (= 3 (count groups)))
    (is (= 32 (count (:bonds restored))))
    (is (empty? (hidden restored)))
    (is (empty? (:objects restored)))
    (is (not (diagnostic? restored)))
    (doseq [[expected object-count]
            [[(edit (:id curve) #(assoc-in % [:properties 0x807] (cdx/coordinate 1.5))) 4]
             [(edit (:id group) #(update % :children (fn [children] (filterv (partial not= curve) children)))) 3]
             [(edit (:id atom) #(assoc-in % [:properties 0x402] (cdx/bytes 7 2))) 4]]]
      (let [reopened (chemdraw/read expected)]
        (is (= (frequencies (map :order (vals (:bonds restored))))
               (frequencies (map :order (vals (:bonds reopened))))))
        (is (= 3 (count (hidden reopened))))
        (is (= object-count (count (:objects reopened))))
        (is (diagnostic? reopened))))))

(deftest native-aromatic-swatches-distinguish-palette-drift-from-a-recoloured-curve
  (let [text (fs/readFileSync "test/fixtures/native/repaired-fusion-grouped-native.cdxml" "utf8")
        tree (:tree (cdxml/project (xml/element-tree (.-documentElement (xml/parse text))) text))
        group (first (filter #(= 0x8002 (:tag %)) (source/objects tree)))
        curves (filter #(= 0x8008 (:tag %)) (:children group))
        colours (source/palette tree)
        paint #(colours (chemdraw/number-prop % 0x301 0))
        visible? #(= 1 (chemdraw/number-prop % 0x11 1))
        [stroke] (filter #(and (visible? %) (= "#347d7e" (paint %))) curves)
        [swatch] (filter #(and (not (visible? %)) (= "#347d7e" (paint %))) curves)
        edit (fn [tree id f] (walk/postwalk #(if (= id (:id %)) (f %) %) tree))
        drifted (chemdraw/read tree)
        styles (vals (circular/marked-face-styles drifted))
        new-paint (count colours)
        recolour (fn [object] (assoc-in object [:properties 0x301] (cdx/bytes new-paint 2)))
        kept-edit (chemdraw/read (edit (source/append-colors tree ["#357d7e"]) (:id stroke) recolour))
        kept-palette-edit (chemdraw/read (-> (source/append-colors tree ["#187d7e"])
                                            (edit (:id stroke) recolour)
                                            (edit (:id swatch) recolour)))
        without-swatches (chemdraw/read (edit tree (:id group) #(update % :children
                                                              (fn [children] (filterv visible? children)))))]
    (is (some? stroke))
    (is (= #{"#347d7e" "#d34a3a"} (set (map paint (remove visible? curves)))))
    (is (= #{"#367d80" "#d44b3b"} (set (map :color styles))))
    (is (empty? (:objects drifted)))
    (is (= "#357d7e" (get-in kept-edit [:objects (:id stroke) :style :color])))
    (is (= "#187d7e" (get-in kept-palette-edit [:objects (:id stroke) :style :color])))
    (doseq [document [kept-edit kept-palette-edit without-swatches]]
      (is (= 7 (count (:objects document))))
      (is (empty? (m/current-aromatic document)))
      (is (= {1 6, 2 5} (frequencies (map :order (vals (:bonds document))))))
      (is (some #(= :edited-aromatic-artwork (:kind %)) (:warnings document))))))

(deftest circle-placement-finds-clear-space-in-an-uneven-face
  (let [regular (mapv #(v/rotate-degrees [14.4 0] %) (range 0 360 60))
        squeezed (assoc regular 3 [-3.6 0])
        placement #(aromatic/circle %1 4.15 2 %2 %3 [0.53 0.36])
        {centre :center radius :radius} (placement squeezed [] nil)
        turn #(v/translate [20 65] (v/rotate-degrees % 27))
        rotated (placement (mapv turn squeezed) [] nil)
        box [[-8 -1] [-4 1]]
        labelled (placement regular [box] nil)
        requested (placement squeezed [] 4.5)]
    (is (= (aromatic/center regular) (:center (placement regular [] nil))))
    (is (< 3 radius 6.6))
    (is (> (v/distance centre (aromatic/center squeezed)) 1))
    (is (v/inside-polygon? (aromatic/paired squeezed) centre))
    (doseq [[a b] (aromatic/paired squeezed)]
      (is (>= (v/distance-line-section a b centre) (- (+ radius 4.15) 1e-8))))
    (is (< (v/distance (turn centre) (:center rotated)) 1e-8))
    (is (< (abs (- radius (:radius rotated))) 1e-8))
    (is (> (first (:center labelled)) 1))
    (is (>= (aromatic/box-distance (:center labelled) box) (+ (:radius labelled) 2)))
    (is (= 4.5 (:radius requested)))
    (is (nil? (placement regular [[[-18 -18] [18 18]]] nil)))))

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
                     (is (< 7.69 (:r cyclopentadienide-circle) 7.72))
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

(deftest native-circle-geometry-survives-ink-edits
  (let [original (cdxml/read (fs/readFileSync "test/fixtures/native/aromatic-ring-controls.cdxml" "utf8"))
        ids (-> original m/current-aromatic first :atoms)
        benzene (m/selected-document original (m/expand-selection original #{[:groups 25]}))
        before (first (native-circles (chemdraw/write benzene)))
        geometry #(select-keys (:properties %) [0x204 0x20d 0x20e 0x20f])
        ink (update benzene :style merge {:line-width 1.25 :color "#E54438"})
        bond (first (sort (keys (:bonds ink))))
        local-ink (m/style-items benzene #{[:bonds bond]} {:line-width 1.25 :color "#21773F"})
        resized (circle-style/change-circle ink ids {:radius 6.7})
        shifted (m/transform-selection benzene #{} #(v/translate [25 13] %))
        turned (m/transform-selection benzene #{} #(v/rotate-degrees % 90))
        imported (first (m/append-document ink benzene [68 27]))]
    (is (seq (geometry before)))
    (doseq [[document expected] [[ink "#E54438"] [local-ink "#000000"]]
            reopened [(cdxml/read (cdxml/write document))
                      (chemdraw/read (cdx/read (cdx/write (chemdraw/write document))))]]
      (let [tree (get-in reopened [:cdx-source :tree])
            [circle :as circles] (vec (native-circles tree))
            [_ attrs] (printed-mark reopened)]
        (is (= 1 (count circles)))
        (is (= (geometry before) (geometry circle)))
        (is (= expected (str/upper-case (:stroke attrs ""))))
        (is (= 1.25 (:stroke-width attrs)))
        (is (= expected (str/upper-case (get-in reopened [:style :color]))))
        (is (= (get-in document [:bonds bond :style :color])
               (some-> (get-in reopened [:bonds bond :style :color]) str/upper-case)))
        (is (= 6 (count (filter #(and (= 0x8005 (:tag %))
                                      (= 128 (chemdraw/number-prop % 0x600 1)))
                                (source/objects tree)))))))
    (doseq [edited [resized turned]]
      (is (empty? (native-circles (chemdraw/write edited))))
      (is (= (set (keys (:bonds benzene)))
             (set (keys (circular/marked-bond-presentations (cdxml/read (cdxml/write edited))))))))
    (let [[circle :as circles] (native-circles (chemdraw/write shifted))]
      (is (= 1 (count circles)))
      (doseq [tag [0x20d 0x20e 0x20f]]
        (is (= (v/translate [25 13] (circular/native-point3 before tag))
               (circular/native-point3 circle tag)))))
    (let [[host copy :as retained] (sort-by #(first (circular/native-point3 % 0x20d))
                                           (native-circles (chemdraw/write imported)))]
      (is (= 2 (count retained)))
      (is (= (geometry before) (geometry host)))
      (doseq [tag [0x20d 0x20e 0x20f]]
        (is (= (v/translate [68 27] (circular/native-point3 before tag))
               (circular/native-point3 copy tag)))))))

(deftest joined-and-fused-aromatic-circles-survive-native-resaves
  (async done
    (let [cases [{:name "joined-aromatic-circle" :size [12 13] :centre [196 89]
                  :smiles "c1ccc(C2CCCCC2)cc1"}
                 {:name "fused-aromatic-circle" :size [10 11] :centre [137.94000244140625 89]
                  :smiles "c1ccc2c(c1)CCCC2"}]
          controls (for [{:keys [name] :as check} cases
                         :let [path (str "test/fixtures/native/" name)]
                         document [(chemdraw/read (cdx/read (fs/readFileSync (str path ".cdx"))))
                                   (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))]]
                     [document check])]
      (doseq [[document {:keys [size centre]}] controls
              :let [tree (get-in document [:cdx-source :tree])
                    fragments (filter #(= 0x8003 (:tag %)) (source/objects tree))
                    [circle :as circles] (native-circles tree)
                    [_ attrs] (printed-mark document)]]
        (is (= [1 1] [(count fragments) (count circles)]))
        (is (= size [(count (:nodes document)) (count (:bonds document))]))
        (is (= centre (circular/native-point3 circle 0x20d) (mapv attrs [:cx :cy])))
        (is (= [6.8600006103515625 1.25] (mapv attrs [:r :stroke-width])))
        (is (= {128 6 1 (- (second size) 6)}
               (frequencies (for [b (:children (first fragments)) :when (= 0x8005 (:tag b))]
                              (chemdraw/number-prop b 0x600 1))))))
      (-> (js/Promise.all (to-array (map (comp chemistry/write-smiles first) controls)))
          (.then (fn [smiles]
                   (is (= (mapv (comp :smiles second) controls) (vec smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest drawn-fused-circles-stay-native-through-chemdraw
  (async done
    (let [path "test/fixtures/native/drawn-native-ink"
          documents [(chemdraw/read (cdx/read (fs/readFileSync (str path ".cdx"))))
                     (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))]]
      (doseq [document documents
              :let [tree (get-in document [:cdx-source :tree])
                    fragments (filter #(= 0x8003 (:tag %)) (source/objects tree))
                    systems (mapcat :systems (m/current-aromatic document))
                    marks (sort-by (juxt :cx :cy) (for [system systems, circle (drawing/aromatic-circles document system)]
                                                   (second (:shape circle))))]]
        (is (= [6 11] (sort (for [fragment fragments]
                              (count (filter #(and (= 0x8005 (:tag %))
                                                   (= 128 (chemdraw/number-prop % 0x600 1)))
                                             (:children fragment)))))))
        (is (= 3 (count (native-circles tree)) (count marks)
               (count (get-in document [:cdx-source :aromatic-graphics]))))
        (is (= {1 9, 2 8} (frequencies (map :order (vals (:bonds document))))))
        (is (= 1 (count (filter :fused? systems))))
        (doseq [[mark radius] (map vector marks [8.20 8.20 8.15])]
          (is (< (abs (- radius (:r mark))) 0.001))
          (is (< (abs (- (:line-width m/reference-style) (:stroke-width mark))) 0.003)))
        (let [[red other-red green] (map (comp str/lower-case :stroke) marks)]
          (is (= red other-red))
          (is (not= red green))
          (is (re-matches #"#(20|21)77(3e|3f)" green)))
        (is (= 3 (count (native-circles (chemdraw/write document))))))
      (-> (js/Promise.all (to-array (map chemistry/write-smiles documents)))
          (.then (fn [smiles]
                   (is (= ["c1ccc2ccccc2c1.c1ccccc1" "c1ccc2ccccc2c1.c1ccccc1"] (vec smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resaves-retain-the-ink-and-orders-of-edited-circles
  (let [base "test/fixtures/native/native-aromatic-ink"
        xml (cdxml/read (fs/readFileSync (str base ".cdxml") "utf8"))
        binary (chemdraw/read (cdx/read (fs/readFileSync (str base ".cdx"))))
        marks (fn [document]
                (->> (m/current-aromatic document)
                     (mapcat :systems)
                     (keep #(second (drawing/delocalized-shape document %)))
                     (sort-by (juxt :cx :cy))))]
    (doseq [document [xml binary]]
      (let [circles (marks document)
            tree (get-in document [:cdx-source :tree])]
        (is (= 3 (count (native-circles tree))))
        (is (= 18 (count (filter #(and (= 0x8005 (:tag %))
                                       (= 128 (chemdraw/number-prop % 0x600 1)))
                                 (source/objects tree)))))
        (is (= 19 (count (:bonds document))))
        (is (= [[113 89] [401 89] [401 174]] (mapv (juxt :cx :cy) circles)))
        (is (every? #(< (abs (- 6.86 (:r %))) 0.001) circles))
        (is (= ["#e54438" "#e54438" "#e54438"] (mapv :stroke circles)))
        (is (= [125 91 91] (mapv #(js/Math.round (* 100 (:stroke-width %))) circles)))))))

(deftest native-curve-controls-separate-visible-circles-from-chemical-orders
  (let [load-source (fn [directory]
                      (cdxml/read (fs/readFileSync (str "test/fixtures/" directory "/aromatic-curve-display-controls.cdxml") "utf8")))
        source (load-source "transfer")
        native (load-source "native")
        raw (fn [doc id]
              (first (filter #(= id (:id %)) (source/objects (get-in doc [:cdx-source :tree])))))
        orders (fn [doc id]
                 (frequencies (for [bond (:children (raw doc id)) :when (= 0x8005 (:tag bond))]
                                (chemdraw/number-prop bond 0x600 1))))
        closed (fn [doc id]
                 (count (filter #(and (= 0x8008 (:tag %)) (= 1 (chemdraw/number-prop % 0xa08 0)))
                                (:children (raw doc id)))))]
    (is (= {128 11} (orders source 2165)))
    (is (= {1 4, 128 7} (orders native 2165)))
    (doseq [[id count] [[4064 6] [4165 11]]]
      (is (= {128 count} (orders source id)))
      (is (= {1 count} (orders native id))))
    (doseq [[id expected] [[3064 {1 3, 2 3}] [3165 {1 6, 2 5}]]]
      (is (= expected (orders source id) (orders native id))))
    (doseq [[id count] [[3064 1] [3165 2] [4064 1] [4165 2]]]
      (is (= count (closed source id) (closed native id))))
    (is (empty? (m/native-aromatic-warnings source)))
    (let [affected (into #{} (map #(vector :bonds (:id %)))
                         (filter #(= 0x8005 (:tag %)) (:children (raw native 2165))))
          [{:keys [items]}] (filter #(= :native-aromatic-orders (:kind %)) (:warnings native))]
      (is (seq items))
      (is (every? affected items)))))

(defn- artwork-control [directory]
  (cdxml/read (fs/readFileSync (str "test/fixtures/" directory "/aromatic-native-alternatives.cdxml") "utf8")))

(defn- control-object [document id]
  (some #(when (= id (:id %)) %) (source/objects (get-in document [:cdx-source :tree]))))

(defn- native-stroke-slices [paths [x y]]
  (sort (for [path paths
              :let [d (.getAttribute path "d")]
              :when (and (= "#000000" (.getAttribute path "fill")) (re-matches #"[MLZ0-9., -]+" d))
              :let [scale (js/Number (second (re-find #"^matrix\(([-.0-9]+) " (.getAttribute path "transform"))))
                    points (mapv (fn [[_ a b]] [(* scale (js/Number a)) (* scale (js/Number b))])
                                 (re-seq #"([-.0-9]+),([-.0-9]+)" d))
                    cuts (sort (keep (fn [[[ax ay] [bx by]]]
                                       (when (or (< ax x bx) (< bx x ax))
                                         (+ ay (* (- by ay) (/ (- x ax) (- bx ax))))))
                                     (partition 2 1 (conj points (first points)))))]
              [low high] (partition 2 cuts)
              :when (< (- y 2) low high (+ y 2))]
          [(- low y) (- high y)])))

(deftest grouped-aromatic-artwork-keeps-orders-and-stroke-width-in-chemdraw
  (async done
    (let [authored (artwork-control "transfer")
          saved (artwork-control "native")
          fragment-bonds (fn [document id] (filter #(= 0x8005 (:tag %)) (:children (control-object document id))))
          orders (fn [document id] (mapv #(chemdraw/number-prop % 0x600 1) (fragment-bonds document id)))
          group-count (fn [document id tag]
                        (count (filter #(= tag (:tag %)) (:children (control-object document id)))))
          represented (fn [document] (count (filter #(seq (get-in % [:properties 0xe]))
                                                    (:children (control-object document 9990)))))
          part (fn [id]
                 (let [atoms (keep #(when (= 0x8004 (:tag %)) [:nodes (:id %)])
                                   (:children (control-object saved id)))]
                   (m/selected-document saved (set atoms))))
          paths (array-seq (js/Array.from (.getElementsByTagName
                                          (xml/parse (fs/readFileSync "test/fixtures/native/aromatic-native-alternatives.svg" "utf8"))
                                          "path")))
          thin (native-stroke-slices paths [171.8 219.704])
          grouped (native-stroke-slices paths [171.8 514.704])]
      (doseq [id [3165 8165 9165]]
        (is (= (orders authored id) (orders saved id)))
        (is (= {1 6, 2 5} (frequencies (orders saved id)))))
      (doseq [id [8990 9990]]
        (is (= 1 (group-count saved id 0x8003)))
        (is (= 2 (group-count saved id 0x8008)))
        (is (= 5 (group-count saved id 0x8021))))
      (is (= 5 (represented authored)))
      (is (zero? (represented saved)))
      (is (= 2 (count thin)))
      (is (every? (fn [[a b]] (< 0.44 (- b a) 0.46)) thin))
      (is (< 0.66 (- (ffirst (rest thin)) (second (first thin))) 0.70))
      (is (= 1 (count grouped)))
      (is (every? (fn [[a b]] (< 0.89 (- b a) 0.93)) grouped))
      (is (= {128 6} (frequencies (orders saved 11064))))
      (is (= {128 11} (frequencies (orders authored 11165))))
      (is (= {1 4, 128 7} (frequencies (orders saved 11165))))
      (-> (js/Promise.all #js [(chemistry/write-smiles (part 3165))
                              (chemistry/write-smiles (part 8165))
                              (.catch (chemistry/write-smiles (part 11165)) (constantly :invalid))])
          (.then (fn [[thin-graph grouped-graph changed-graph]]
                   (is (= "c1ccc2ccccc2c1" thin-graph grouped-graph))
                   (is (= :invalid changed-graph))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest superseded-circles-do-not-reinterpret-aromatic-bonds
  (let [original (artwork-control "native")
        atoms (into #{} (comp (filter #(= 0x8004 (:tag %))) (map #(vector :nodes (:id %))))
                    (:children (control-object original 11064)))
        control (m/selected-document original atoms)
        tree (chemdraw/write control)
        circle (first (native-circles tree))
        replacement-id (inc (source/maximum-id tree))
        replacement (-> circle (assoc :id replacement-id) (update :properties dissoc 0xa04))]
    (is (= 1 (count (m/current-aromatic control))))
    (is (some? circle))
    (doseq [superseded [0x12 0x13]
            order [1 128]
            :let [patched (walk/postwalk (fn [object]
                                         (case (:tag object)
                                           0x8003 (update object :children conj replacement)
                                           0x8005 (assoc-in object [:properties 0x600] (cdx/bytes order 2))
                                           0x8007 (assoc-in object [:properties superseded] (cdx/bytes replacement-id 4))
                                           object))
                                       tree)
                  readback (chemdraw/read (cdx/read (cdx/write patched)))]]
      (is (empty? (m/current-aromatic readback)))
      (is (empty? (m/native-aromatic-warnings readback)))
      (is (= (repeat 6 (if (= order 128) 1.5 1)) (map :order (vals (:bonds readback)))))
      (is (= #{replacement-id} (set (keys (:objects readback))))))))

(deftest review-restores-fused-chemistry-without-editing-another-ring
  (async done
    (let [saved (artwork-control "native")
          fused-items (into #{} (keep (fn [{:keys [id] :as object}]
                                        (when-let [kind (source/visible-kind object)] [kind id])))
                            (:children (control-object saved 11165)))
          fused (m/selected-document saved fused-items)
          benzene (cdxml/read (fs/readFileSync "test/fixtures/native/benzene-circle-review.cdxml" "utf8"))
          [both _ ids] (m/append-document fused benzene [50 -60])
          first-circle [:objects 11900]
          other-bonds (into #{} (map #(ids [:bonds %])) (keys (:bonds benzene)))
          forwarded (-> both chemdraw/write-binary cdx/read chemdraw/read)]
      (-> (chemistry/restore-aromatic-orders forwarded #{first-circle})
          (.then (fn [{repaired :document rings :count}]
                   (is (= 2 rings))
                   (is (= 2 (count (mapcat #(drawing/aromatic-faces repaired %)
                                           (mapcat :systems (m/current-aromatic repaired))))))
                   (is (= (:nodes forwarded) (:nodes repaired)))
                   (is (= (select-keys (:bonds forwarded) other-bonds) (select-keys (:bonds repaired) other-bonds)))
                   (is (= {1 6, 2 5} (frequencies (map :order (vals (select-keys (:bonds repaired)
                                                                   (keys (:bonds fused))))))))
                   (is (= (set (map (fn [id] [:bonds id]) other-bonds))
                          (:items (first (:warnings repaired)))))
                   (let [reopened (-> repaired chemdraw/write-binary cdx/read chemdraw/read)
                         original-circles (keep (fn [[kind id]] (when (= kind :objects) id)) fused-items)]
                     (is (= (:items (first (:warnings repaired))) (:items (first (:warnings reopened)))))
                     (is (every? #(nil? (get-in repaired [:objects %])) original-circles)))
                   (chemistry/write-smiles repaired)))
          (.then (fn [smiles]
                   (is (= "C1CCCCC1.c1ccc2ccccc2c1" smiles))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest review-includes-the-intact-fused-face-when-selected
  (let [text (fs/readFileSync "test/fixtures/native/fused-aromatic-partial-review.cdxml" "utf8")
        imported (cdxml/read text)
        left-circle [:objects 25070]
        right-circle [:objects 25071]
        left-nodes (into #{left-circle} (map (fn [id] [:nodes id])) (range 25001 25007))
        detached (dissoc (m/selected-document imported left-nodes) :warnings)
        [sheet _ ids] (m/append-document imported detached [90 0])]
    (is (= 6 (count (:bonds detached))))
    (is (= #{1.5} (into #{} (map :order) (vals (:bonds detached)))))
    (doseq [selection [#{} #{left-circle} #{right-circle}]]
      (let [candidates (review/candidates sheet selection)]
        (is (= #{25070 25071} (set (map :circle candidates))))
        (is (= #{25071} (into #{} (comp (filter :warned?) (map :circle)) candidates)))))
    (is (empty? (review/candidates sheet #{[:objects (ids left-circle)]})))))

(deftest review-keeps-written-hydrogen-and-needs-a-centred-circle
  (async done
    (let [original (cdxml/read (fs/readFileSync "test/fixtures/native/aromatic-roundtrip.cdxml" "utf8"))
          tree (get-in original [:cdx-source :tree])
          [fragment] (filter (fn [object] (and (= 0x8003 (:tag object)) (seq (native-circles object))))
                             (source/objects tree))
          bad (update fragment :children (fn [children]
                                           (mapv #(cond-> % (= 0x8005 (:tag %)) (assoc-in [:properties 0x600] [1 0])) children)))
          imported (chemdraw/read (update tree :children #(mapv (fn [page]
                                                                 (cond-> page (= 0x8001 (:tag page)) (assoc :children [bad]))) %)))
          [circle] (keys (:objects imported))
          moved (m/transform-selection imported #{[:objects circle]} (fn [[x y]] [(+ x 1) y]))
          nitrogen (some (fn [[id atom]] (when (= :N (:elem atom)) id)) (:nodes imported))]
      (is (some? circle))
      (is (= 1 (get-in imported [:nodes nitrogen :hydrogen-count])))
      (-> (js/Promise.all #js [(chemistry/restore-aromatic-orders imported #{})
                              (chemistry/restore-aromatic-orders moved #{})])
          (.then (fn [[{:keys [document count]} skipped]]
                   (is (= 1 count))
                   (is (= {:document moved :count 0} skipped))
                   (is (= (:nodes imported) (:nodes document)))
                   (is (empty? (m/native-aromatic-warnings document)))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles] (is (= "c1cc[nH]c1" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest track-unverified-ring-orders-through-native-and-chemical-exports
  (let [text (fs/readFileSync "test/fixtures/native/benzene-circle-review.cdxml" "utf8")
        document (cdxml/read text)
        warning (first (m/native-aromatic-warnings document))
        nodes (into #{} (map #(vector :nodes %)) (keys (:nodes document)))
        selected (m/selected-document document nodes)
        copied (first (m/append-document m/blank selected [22 35]))
        xml (cdxml/read (cdxml/write-for-transfer document))
        binary (-> document chemdraw/write-binary cdx/read chemdraw/read)
        unassociated (cdxml/read (fs/readFileSync "test/fixtures/transfer/circle-near-molecule.cdxml" "utf8"))]
    (is (= text (cdxml/write document)))
    (is (str/includes? warning "Verify the intended chemistry"))
    (doseq [doc [document selected copied xml binary]]
      (is (= (repeat 6 1) (map #(:order % 1) (vals (:bonds doc)))))
      (is (some #{warning} (chemistry/smiles-warnings doc)))
      (is (some #{warning} (chemistry/mol-warnings doc :mol)))
      (is (some #{warning} (chemdraw/bond-warnings doc))))
    (is (empty? (native-circles (get-in xml [:cdx-source :tree]))))
    (is (empty? (native-circles (get-in binary [:cdx-source :tree]))))
    (is (empty? (m/native-aromatic-warnings unassociated)))))

(defn circle-geometry [document]
  (sort (for [entry (m/current-aromatic document)
              system (:systems entry)
              :let [[tag attrs & faces] (drawing/delocalized-shape document system)]
              [kind circle] (if (= :g tag) faces [[tag attrs]])
              :when (= :circle kind)]
          ((juxt :cx :cy :r) circle))))

(deftest aromatic-depiction-follows-each-ring-through-edits
  (async done
    (-> (chemistry/read-smiles "c1ccc(-c2ccccc2)cc1")
        (.then #(chemistry/aromatic-depiction % #{} :circle))
        (.then (fn [{:keys [document]}]
                 (let [[left right] (-> document m/current-aromatic first :systems)
                       left-atoms (set (:boundary left))
                       [a b] (filter #(= 2 (count (m/neighbours document %))) (:boundary left))
                       [outside terminal] (m/add-atom document [70 90] {:elem :O})
                       substituted (m/connect outside a terminal)
                       [branch-id] (first (filter (fn [[_ bond]] (= #{a terminal} (:nodes bond)))
                                                  (:bonds substituted)))
                       [join-id] (first (filter (fn [[_ bond]] (= 1 (count (filter left-atoms (:nodes bond)))))
                                                (:bonds document)))
                       detached (m/delete-selection document #{[:bonds join-id]})
                       isolated (m/selected-document substituted (m/molecular-items substituted left-atoms))
                       copied (first (m/append-document m/blank isolated [20 0]))
                       systems #(into #{} (mapcat :systems) (m/current-aromatic %))]
                   (is (= #{left right} (systems substituted)))
                   (is (= #{left right} (systems (m/delete-selection substituted #{[:nodes terminal]}))))
                   (is (= #{left right} (systems detached)))
                   (is (= #{6} (set (map (comp count :atoms) (m/current-aromatic detached)))))
                   (is (= 2 (count (m/current-aromatic detached))))
                   (is (= #{left} (systems isolated)))
                   (is (= 1 (count (circle-geometry copied))))
                   (is (= #{right} (systems (m/connect substituted b terminal))))
                   (is (= #{right} (systems (m/edit-bond substituted branch-id {:order 2}))))
                   (is (= #{right} (systems (m/edit-bond substituted branch-id {:display :dative})))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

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

(deftest a-single-bond-recolour-preserves-the-current-circle-ink
  (async done
    (-> (chemistry/read-smiles "c1ccccc1")
        (.then #(chemistry/aromatic-depiction % #{} :circle))
        (.then (fn [{:keys [document]}]
                 (let [system #(-> % m/current-aromatic first :systems first)
                       bonds (into #{} (map #(vector :bonds %)) (:bonds (system document)))
                       red (m/style-items document bonds {:color "#E54438"})
                       mixed (m/style-items red #{(first bonds)} {:color "#21773F"})
                       style #(second (drawing/delocalized-shape % (system %)))]
                   (is (= "#E54438" (:stroke (style red)) (:stroke (style mixed))))
                   (is (nil? (get-in (system red) [:circle-style :color])))
                   (is (= (dissoc (style red) :stroke) (dissoc (style mixed) :stroke)))
                   (is (= "#21773F" (:stroke (style (m/style-items mixed bonds {:color "#21773F"}))))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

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

(deftest independent-fused-circle-styles-survive-copy-and-native-transfer
  (async done
    (let [circles (fn [document]
                    (mapcat #(drawing/aromatic-circles document %)
                            (mapcat :systems (m/current-aromatic document))))
          ink (fn [document]
                (sort (map #(let [{:keys [r stroke-width]} (second (:shape %))]
                              [(.toFixed r 3) stroke-width]) (circles document))))
          colours (fn [document]
                    (sort (map #(str/upper-case (get-in % [:shape 1 :stroke])) (circles document))))
          expected [["5.700" 1.25] ["6.100" 0.8]]]
      (-> (chemistry/read-smiles "c1ccc2ccccc2c1")
          (.then #(chemistry/aromatic-depiction % #{} :circle))
          (.then (fn [{:keys [document]}]
                   (let [[a b] (map :face (circles document))
                         revised (-> document
                                     (circle-style/change-circle a {:radius 5.7 :line-width 1.25 :color "#E54438"})
                                     (circle-style/change-circle b {:radius 6.1 :line-width 0.8 :color "#435F8D"}))
                         copied (first (m/append-document revised revised [65 0]))
                         dyed (m/style-items revised (m/all-items revised) {:color "#21773F"})]
                     (is (= expected (ink revised)))
                     (is (= ["#435F8D" "#E54438"] (colours revised)))
                     (is (= ["#000000" "#435F8D"] (colours (circle-style/change-circle revised a {:color nil}))))
                     (is (= ["#21773F" "#21773F"] (colours dyed)))
                     (is (= expected (ink dyed)))
                     (is (= (sort (concat expected expected)) (ink copied)))
                     (is (= (:nodes document) (:nodes revised)))
                     (is (= (:bonds document) (:bonds revised)))
                     (is (thrown-with-msg? js/Error #"Leave room" (circle-style/change-circle revised a {:radius 20})))
                     (js/Promise.all
                      #js [(transfer/read-text (cdxml/write revised))
                           (transfer/read-binary (cdx/write (chemdraw/write revised)))
                           (transfer/read-text (cdxml/write copied))
                           (transfer/read-text (fs/readFileSync "test/fixtures/native/adjust-fused-circle.cdxml" "utf8"))]))))
          (.then (fn [[xml binary copied resaved]]
                   (is (= expected (ink xml) (ink binary)))
                   (is (= ["#435F8D" "#E54438"] (colours xml) (colours binary)))
                   (is (= ["#435F8D" "#435F8D" "#E54438" "#E54438"] (colours copied)))
                   (is (= (sort (concat expected expected)) (ink copied)))
                   (is (some #{["5.700" 1.25]} (ink resaved)))
                   (is (= 2 (count (circles resaved))))
                   (is (= 11 (count (:bonds resaved))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest hidden-circle-styles-survive-local-edits-and-copy
  (async done
    (let [systems (fn [document] (mapcat :systems (m/aromatic-entries document)))
          colour (fn [document face] (get-in (circle-style/site document face) [:shape 1 :stroke]))]
      (-> (chemistry/read-smiles "c1ccc2ccccc2c1-c1ccccc1")
          (.then #(chemistry/aromatic-depiction % #{} :circle))
          (.then (fn [{:keys [document]}]
                   (let [fused (some #(when (:fused? %) %) (systems document))
                         a (:face (first (drawing/aromatic-circles document fused)))
                         b (:boundary (first (remove :fused? (systems document))))
                         styled (circle-style/change-circle document a {:color "#E54438"})]
                     (-> (chemistry/aromatic-depiction styled #{} :toggle a)
                         (.then (fn [{hidden :document}]
                                  (is (nil? (circle-style/site hidden a)))
                                  (let [hidden (circle-style/change-circle hidden b {:color "#435F8D"})
                                        ids (into (:seams fused) (:boundary fused))
                                        fragment (m/selected-document hidden (m/molecular-items hidden ids))
                                        [copy] (m/append-document m/blank fragment [65 0])
                                        saved (native/read (native/write copy))
                                        bond (first (:bonds fused))
                                        edited (update-in hidden [:bonds bond :order] #(if (= % 1) 2 1))]
                                    (is (= "#435F8D" (colour hidden b) (colour (m/retain-aromatic edited) b)))
                                    (is (not-any? :hidden? (systems edited)))
                                    (is (empty? (m/current-aromatic saved)))
                                    (is (= 1 (count (filter :hidden? (systems saved)))))
                                    (is (not (:aromatic-omissions (chemdraw/write saved))))
                                    (js/Promise.all
                                     #js [(chemistry/aromatic-depiction hidden #{} :toggle a)
                                          (chemistry/aromatic-depiction saved #{} :circle)]))))
                         (.then (fn [[{original :document} {copied :document}]]
                                  (is (= "#E54438" (colour original a)))
                                  (is (= "#435F8D" (colour original b)))
                                  (is (= #{"#E54438" "#000000"}
                                         (into #{} (comp (mapcat #(drawing/aromatic-circles copied %))
                                                        (map #(get-in % [:shape 1 :stroke])))
                                               (systems copied))))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resaves-preserve-styles-in-bond-line-mode
  (async done
    (let [base "test/fixtures/native/styled-aromatic-bond-lines"
          check (fn [before]
                  (is (empty? (m/current-aromatic before)))
                  (is (= {1 6, 2 5} (frequencies (map :order (vals (:bonds before))))))
                  (-> (chemistry/aromatic-depiction before #{} :circle)
                      (.then (fn [{after :document}]
                               (let [system (-> after m/current-aromatic first :systems first)
                                     shapes (map (comp second :shape) (drawing/aromatic-circles after system))
                                     colours (into {} (map (juxt :stroke identity)) shapes)]
                                 (is (= (:nodes before) (:nodes after)))
                                 (is (= (:bonds before) (:bonds after)))
                                 (is (= #{"#435F8D" "#E54438"} (set (keys colours))))
                                 (is (= 1.25 (get-in colours ["#E54438" :stroke-width])))
                                 (is (< (abs (- 5.7 (get-in colours ["#E54438" :r]))) 0.002)))))))]
      (-> (js/Promise.all #js [(transfer/read-binary (fs/readFileSync (str base ".cdx")))
                              (transfer/read-text (fs/readFileSync (str base ".cdxml") "utf8"))])
          (.then #(js/Promise.all (into-array (map check (array-seq %)))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resaves-retain-all-four-pyrene-circles
  (async done
    (let [base "test/fixtures/native/customised-aromatic-pyrene"
          check (fn [document]
                  (let [system (-> document m/current-aromatic first :systems first)
                        circles (map (comp second :shape) (drawing/aromatic-circles document system))
                        colours (group-by :stroke circles)]
                    (is (= 16 (count (:nodes document))))
                    (is (= {1 11, 2 8} (frequencies (map :order (vals (:bonds document))))))
                    (is (= 4 (count circles)))
                    (is (= 2 (count (colours "#000000"))))
                    (doseq [[colour radius width] [["#E54438" 5.7 1.25] ["#21773F" 6.1 0.8]]
                            :let [{:keys [r stroke-width]} (first (colours colour))]]
                      (is (= 1 (count (colours colour))))
                      (is (< (abs (- radius r)) 0.002))
                      (is (= width stroke-width)))
                    (-> (chemistry/write-smiles document)
                        (.then #(is (= "c1cc2ccc3cccc4ccc(c1)c2c34" %))))))]
      (-> (js/Promise.all #js [(transfer/read-binary (fs/readFileSync (str base ".cdx")))
                              (transfer/read-text (fs/readFileSync (str base ".cdxml") "utf8"))])
          (.then #(js/Promise.all (into-array (map check (array-seq %)))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest styled-template-fusion-keeps-each-circles-settings
  (async done
    (let [paint (fn [document style]
                  (circle-style/change-circle document (-> document m/current-aromatic first :systems first :boundary) style))
          style-system (fn [document colour]
                         (some (fn [system]
                                 (some #(when (= colour (get-in % [:shape 1 :stroke])) %) (drawing/aromatic-circles document system)))
                               (mapcat :systems (m/current-aromatic document))))
          check (fn [document]
                  (doseq [[colour size radius width] [["#E54438" 6 5.7 1.25] ["#21773F" 5 5 0.8]]
                          :let [{:keys [face shape]} (style-system document colour)
                                {:keys [r stroke-width]} (second shape)]]
                    (is (= size (count face)))
                    (is (< (abs (- radius r)) 0.001))
                    (is (= width stroke-width))))]
      (-> (js/Promise.all #js [(chemistry/read-smiles "c1ccccc1") (chemistry/read-smiles "c1cc[nH]c1")])
          (.then #(js/Promise.all (into-array (map (fn [doc] (chemistry/aromatic-depiction doc #{} :circle)) (array-seq %)))))
          (.then (fn [[{benzene :document} {pyrrole :document}]]
                   (let [fixed (paint benzene {:color "#E54438" :radius 5.7 :line-width 1.25})
                         moving (paint pyrrole {:color "#21773F" :radius 5 :line-width 0.8})
                         [other-ring] (m/append-document fixed benzene [92 0])
                         hidden #(assoc-in % [:aromatic 0 :systems 0 :hidden?] true)
                         seam (first (sort (keys (:bonds fixed))))
                         nitrogen (some (fn [[id node]] (when (= :N (:elem node)) id)) (:nodes moving))
                         neighbours (m/neighbours moving nitrogen)
                         edge (some (fn [[id {:keys [nodes]}]]
                                      (when (and (not (nodes nitrogen)) (some neighbours nodes)) id))
                                    (sort-by key (:bonds moving)))
                         visible (:document (templates/fuse other-ring (hidden moving) seam {:edge edge}))
                         dormant (:document (templates/fuse (hidden fixed) (hidden moving) seam {:edge edge}))]
                     (check visible)
                     (is (= 3 (count (mapcat #(drawing/aromatic-circles visible %)
                                                     (mapcat :systems (m/current-aromatic visible))))))
                     (is (empty? (m/current-aromatic dormant)))
                     (is (= 2 (count (:face-styles (-> dormant m/aromatic-entries first :systems first)))))
                     (-> (chemistry/aromatic-depiction dormant #{} :circle)
                         (.then (fn [{:keys [document]}]
                                  (check document)
                                  (chemistry/write-smiles document)))))))
          (.then (fn [identity] (is (= "c1ccc2[nH]ccc2c1" identity)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-circle-only-colour-is-written-to-the-native-palette
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/native-aromatic-ink.cdxml" "utf8"))
        face (-> source m/current-aromatic first :systems first :boundary)
        revised (circle-style/change-circle source face {:color "#435F8D"})
        tree (chemdraw/write revised)
        colour #(str/upper-case (get-in (circle-style/site % face) [:shape 1 :stroke]))]
    (is (= "#E54438" (colour source)))
    (is (= "#435F8D" (colour revised)))
    (is (= (:bonds source) (:bonds revised)))
    (is (= 3 (count (native-circles tree))))
    (is (= "#435F8D" (colour (cdxml/read (cdxml/write revised)))
                     (colour (chemdraw/read (cdx/read (cdx/write tree))))))))
