(ns molsketch-cljs.arrange-test
  (:require [cljs.test :refer-macros [deftest is async]]
            ["node:fs" :as fs]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.math-formula :as formula]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as cdx-text]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.model-test :refer [ethanol]]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.util :as v]))

(defn close? [a b] (< (abs (- a b)) 1e-6))

(deftest translations-keep-visible-attachment-bonds-clear-of-labels
  (let [document (assoc m/blank
                        :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [14.4 0] :elem :N}}
                        :bonds {3 {:nodes #{1 2} :order 1}})
        atom #{[:nodes 2]}
        shorten [-10 0]
        blocked (arrange/translation document atom shorten)
        forced (arrange/translate-placement document atom shorten {:allow-overlap? true})]
    (is (= #{1 2} (:nodes (ex-data (arrange/layout-error blocked)))))
    (is (thrown-with-msg? js/Error #"Atom labels would cover the bond"
                          (arrange/translate-placement document atom shorten {})))
    (is (= #{1 2} (drawing/newly-covered-bond-labels document forced (vals (:bonds document)))))
    (is (= document (arrange/translate-placement forced atom [10 0] {})))
    (is (nil? (arrange/layout-error (arrange/translation document #{[:bonds 3]} shorten))))))

(deftest bond-length-edits-keep-label-clearance
  (let [chain (assoc m/blank
                     :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [14.4 0] :elem :N}}
                     :bonds {3 {:ends [1 2] :nodes #{1 2} :order 1}})
        ring (assoc m/blank
                    :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [14.4 0]} 3 {:pos [14.4 14.4]} 4 {:pos [0 14.4]}}
                    :bonds {5 {:nodes #{1 2}} 6 {:nodes #{2 3}} 7 {:nodes #{3 4}} 8 {:nodes #{4 1}}})]
    (is (thrown-with-msg? js/Error #"Atom labels would cover the bond"
          (arrange/resize-bond chain 3 8 1)))
    (let [shortened (arrange/resize-bond chain 3 8 1 #(assoc-in % [:bonds 3 :style :margin] 0))]
      (is (close? 8 (get-in shortened [:nodes 2 :pos 0])))
      (is (some? (drawing/visible-bond-axis shortened 1 2 0.907 0))))
    (is (thrown-with-msg? js/Error #"Atom labels would cover a bond in the ring"
          (arrange/resize-bond ring 7 3 nil)))
    (is (close? 12 (:length (arrange/bond-resize-options (arrange/resize-bond ring 7 12 nil) 7))))))

(deftest transforms-keep-visible-bonds-clear-of-atom-labels
  (let [document (-> m/blank
                     (assoc :nodes {1 {:pos [0 0] :elem :O} 2 {:pos [14.4 0] :elem :N}})
                     (m/connect 1 2))
        selected #{[:bonds 3]}
        shrink {:operation :scale :value 0.35}
        blocked (arrange/pivot-transform-layout document selected shrink {})
        forced (arrange/pivot-transform-layout document selected shrink {:allow-overlap? true})]
    (is (= #{1 2} (:covered-labels blocked) (:covered-labels forced)))
    (is (= :hidden-bond-labels (-> blocked arrange/layout-error ex-data :feature)))
    (is (nil? (arrange/layout-error forced)))
    (is (thrown-with-msg? js/Error #"Atom labels would cover a bond"
          (arrange/transform document selected {:factor 0.35})))
    (is (nil? (arrange/layout-error (arrange/transform-layout document selected {:factor 0.85}))))))

(deftest changing-other-artwork-checks-a-stationary-mechanism-arrow
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/mechanism-between-neighbouring-bonds.cdxml" "utf8"))
        [arrow-id arrow] (first (:objects document))
        spectator #{[:bonds 13]}
        blocked (arrange/translation document spectator [0 13])
        overlapping (arrange/translate document spectator [0 13] {:allow-overlap? true})
        clear (arrange/translate document spectator [0 30.8])
        arrow-in #(get-in % [:objects arrow-id])
        panel-id (m/next-id document)
        panel [:objects panel-id]
        with-panel (assoc-in document panel (assoc (shapes/from-corners :rectangle [151 79] [166 88]) :filled? true))]
    (is (= document (:document blocked)))
    (is (= #{[:stationary-arrow arrow-id]} (:obstacles (ex-data (:mechanism-error blocked)))))
    (is (= #{[:bonds 13]} (mechanism-arrows/new-obstructions document overlapping arrow-id (arrow-in overlapping))))
    (is (nil? (mechanism-arrows/new-obstructions document clear arrow-id (arrow-in clear))))
    (is (= arrow (arrow-in clear) (arrow-in overlapping)))
    (is (= arrow (arrow-in (arrange/translate overlapping spectator [0 1]))))
    (is (thrown-with-msg? js/Error #"would cross a mechanism arrow"
                          (arrange/translate with-panel #{panel} [0 15])))
    (is (thrown-with-msg? js/Error #"would cross a mechanism arrow"
                          (arrange/resize-shape with-panel panel [1 3] [151 79])))
    (is (= arrow (arrow-in (arrange/resize-shape with-panel panel [1 3] [151 79] {:allow-overlap? true}))))
    (is (= arrow (arrow-in (arrange/resize-shape (assoc-in with-panel (conj panel :layer) -1) panel [1 3] [151 79]))))))

(deftest reflection-checks-the-paint-of-a-carried-mechanism-arrow
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/mechanism-between-neighbouring-bonds.cdxml" "utf8"))
        [id arrow] (first (:objects document))
        atoms (into #{} (mapcat #(m/component document %))
                    (m/selection-nodes document (map :item (vals (:anchors arrow)))))
        selected (m/molecular-items document atoms)
        obstacle (apply max (keys (:bonds document)))
        document (arrange/translate document #{[:bonds obstacle]} [0 -20])
        conflict (arrange/reflect document selected :y {:allow-overlap? true})
        clear (arrange/reflect document selected :x)
        arrow-in #(get-in % [:objects id])
        stationary #(apply dissoc (:nodes %) atoms)]
    (is (= #{[:bonds obstacle]} (mechanism-arrows/new-obstructions document conflict id (arrow-in conflict))))
    (is (nil? (mechanism-arrows/new-obstructions document clear id (arrow-in clear))))
    (is (= (:anchors arrow) (:anchors (arrow-in conflict)) (:anchors (arrow-in clear))))
    (is (= (stationary document) (stationary conflict) (stationary clear)))
    (is (thrown-with-msg? js/Error #"The mechanism arrow would cross a bond"
                          (arrange/reflect document selected :y)))))

(deftest rotation-checks-the-paint-of-a-carried-mechanism-arrow
  (let [path "test/fixtures/transfer/mechanism-between-neighbouring-bonds.cdxml"
        document (cdxml/read (fs/readFileSync path "utf8"))
        [id arrow] (first (:objects document))
        atoms (into #{} (mapcat #(m/component document %))
                    (m/selection-nodes document (map :item (vals (:anchors arrow)))))
        selected (m/molecular-items document atoms)
        pivot (arrange/placement-center document selected)
        colliding (arrange/rotate document selected -75 pivot {:allow-overlap? true})
        clear (arrange/rotate document selected -120 pivot)
        rotated-arrow #(get-in % [:objects id])
        stationary #(apply dissoc (:nodes %) atoms)]
    (is (seq (mechanism-arrows/new-obstructions document colliding id (rotated-arrow colliding))))
    (is (nil? (mechanism-arrows/new-obstructions document clear id (rotated-arrow clear))))
    (is (= (:anchors arrow) (:anchors (rotated-arrow clear)) (:anchors (rotated-arrow colliding))))
    (is (= (stationary document) (stationary colliding) (stationary clear)))
    (is (thrown-with-msg? js/Error #"The mechanism arrow would cross a bond"
                          (arrange/rotate document selected -75 pivot)))
    (is (thrown-with-msg? js/Error #"The mechanism arrow would cross a bond"
                          (arrange/transform document selected
                            {:angle -75 :at (arrange/placement-center colliding selected)})))
    (let [at [420 300]
          placed (arrange/transform document selected {:angle -75 :at at})]
      (is (< (v/distance at (arrange/placement-center placed selected)) 1e-6))
      (is (= (stationary document) (stationary placed)))
      (is (= (:anchors arrow) (:anchors (rotated-arrow placed)))))))

(deftest rotating-a-branch-checks-its-refitted-mechanism-arrow
  (let [path "test/fixtures/transfer/mechanism-between-neighbouring-bonds.cdxml"
        document (cdxml/read (fs/readFileSync path "utf8"))
        [id arrow] (first (:objects document))
        side (first (filter #(= 8 (:fixed %)) (arrange/branch-sides document 10)))
        arrow-in #(get-in % [:objects id])
        turned (arrange/rotate-branch document side -90)
        [x y] (curves/point (arrows/path (arrow-in turned)) 0.4)
        a (m/next-id document)
        b (inc a)
        document (-> document
                     (assoc-in [:nodes a] {:pos [x (- y 4)]})
                     (assoc-in [:nodes b] {:pos [x (+ y 4)]})
                     (m/connect a b))
        blocked (arrange/branch-rotation document side -90 {})
        overlap (:document (arrange/branch-rotation document side -90 {:allow-overlap? true}))
        clear (arrange/branch-rotation document side -30 {})]
    (is (nil? (:document blocked)))
    (is (= #{id} (get-in blocked [:obstacles :mechanism-arrows])))
    (is (= #{[:bonds (inc b)]} (get-in blocked [:obstacles :arrow-obstacles])))
    (is (= "The mechanism arrow would cross a bond"
           (arrange/branch-obstruction-message "Branch" (:obstacles blocked))))
    (is (= overlap (:blocked-preview blocked)))
    (is (some? (:document clear)))
    (is (= (:anchors arrow) (:anchors (arrow-in overlap)) (:anchors (arrow-in (:document clear)))))
    (is (= (:to arrow) (:to (arrow-in overlap))))
    (is (not= (:from arrow) (:from (arrow-in overlap))))))

(deftest scaling-checks-the-paint-of-a-carried-mechanism-arrow
  (let [path "test/fixtures/transfer/mechanism-between-neighbouring-bonds.cdxml"
        document (cdxml/read (fs/readFileSync path "utf8"))
        [id arrow] (first (:objects document))
        atoms (into #{} (mapcat #(m/component document %))
                    (m/selection-nodes document (map :item (vals (:anchors arrow)))))
        selected (m/molecular-items document atoms)
        pivot (arrange/placement-center document selected)
        enlarged (arrange/scale document selected 3 pivot {:allow-overlap? true})
        clear (arrange/scale document selected 1.3 pivot)
        arrow-in #(get-in % [:objects id])
        stationary #(apply dissoc (:nodes %) atoms)]
    (is (= #{[:charges 9]} (mechanism-arrows/new-obstructions document enlarged id (arrow-in enlarged))))
    (is (nil? (mechanism-arrows/new-obstructions document clear id (arrow-in clear))))
    (is (= (:anchors arrow) (:anchors (arrow-in enlarged)) (:anchors (arrow-in clear))))
    (is (= (stationary document) (stationary enlarged) (stationary clear)))
    (is (thrown-with-msg? js/Error #"The mechanism arrow would cross a charge sign"
                          (arrange/scale document selected 3 pivot)))
    (is (thrown-with-msg? js/Error #"Leave more space"
                          (arrange/scale document selected 0.02 pivot {:allow-overlap? true})))))

(deftest atom-alignment-moves-the-entire-group-on-one-axis
  (let [document (-> ethanol
                     (assoc-in [:nodes 6] {:elem :N :pos [90 23]})
                     (assoc-in [:objects 7] {:kind :text :text "Reactant" :pos [10 16]}))
        [document _ group] (m/group-items document #{[:nodes 2] [:objects 7]})
        points #(mapv (fn [id] (get-in % [:nodes id :pos])) [1 2 3 6])
        result (arrange/atom-alignment document 2 :y 6)
        aligned (:document result)
        column (:document (arrange/atom-alignment document 2 :x 6))]
    (is (= [[0 30] [12 23] [24 30] [90 23]] (points aligned)))
    (is (= [[78 0] [90 -7] [102 0] [90 23]] (points column)))
    (is (= [10 46] (get-in aligned [:objects 7 :pos])))
    (is (= [88 16] (get-in column [:objects 7 :pos])))
    (is (= (get-in document [:groups group]) (get-in aligned [:groups group])))
    (is (= [[12 23] [90 23]] (get-in result [:guide :ends])))
    (is (thrown-with-msg? js/Error #"outside the moving molecule"
                          (arrange/atom-alignment document 2 :y 1)))))

(deftest inserting-an-atom-keeps-angles-at-the-old-bond-ends
  (let [source (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}
                                         3 {:pos [21 12] :elem :F} 4 {:pos [21 -12] :elem :Cl}})
                   (m/connect 1 2 {:style {:color "#315F58"}})
                   (m/connect 2 3)
                   (m/connect 2 4)
                   (assoc-in [:nodes 2 :tetrahedral-order] [5 6 7 0]))
        {:keys [document atom]} (arrange/insert-atom-into-bond source 5 {:element :O :fixed 1 :bend :left})
        pos #(get-in document [:nodes % :pos])
        before #(get-in source [:nodes % :pos])
        angle (fn [point a b]
                (let [axis #(v/normalize (v/displacement point %) 1)]
                  (v/inner-product (axis a) (axis b))))]
    (is (= [0 0] (pos 1)))
    (is (= [14 0] (pos atom)))
    (is (= [1 atom] (m/ends (get-in document [:bonds 5]))))
    (is (= {:color "#315F58"} (get-in document [:bonds 9 :style])))
    (is (= {:color "#315F58"} (get-in document [:nodes atom :style])))
    (is (close? 14 (v/distance (pos atom) (pos 2))))
    (is (close? -0.5 (angle (pos atom) (pos 1) (pos 2))))
    (is (close? (angle (before 2) (before 1) (before 3)) (angle (pos 2) (pos atom) (pos 3))))
    (is (close? (v/distance (before 2) (before 4)) (v/distance (pos 2) (pos 4))))
    (is (= [9 6 7 0] (m/tetrahedral-order document 2)))
    (is (nil? (:sides (arrange/insertion-site (m/connect source 1 3) 5))))))

(deftest bond-insertion-finds-the-clear-bend
  (let [obstacle (v/translate [14 0] (v/rotate-degrees [14 0] 60))
        source (m/connect (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]} 3 {:pos obstacle}}) 1 2)
        automatic (arrange/insert-atom-into-bond source 4 {:fixed 1})
        deliberate (arrange/insert-atom-into-bond source 4 {:fixed 1 :bend :left})]
    (is (= :right (:bend automatic)))
    (is (zero? (:conflicts automatic)))
    (is (pos? (:conflicts deliberate)))
    (is (= obstacle (get-in automatic [:document :nodes 3 :pos])))))

(deftest bond-insertion-fits-mechanism-contacts-on-the-retained-stroke
  (doseq [[fixed fraction] [[1 0.84] [2 0.16] [1 0.5]]
          bend [:left :right]
          element [:O :N :S]]
    (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0]}})
                   (m/connect 1 2)
                   (assoc-in [:objects 4] {:kind :arrow :arrow-type :normal :from [4 -35]
                                          :to [(* 14.4 fraction) -2] :control [1 -16]
                                          :anchors {:to {:item [:bonds 3] :fraction fraction}}}))
          {:keys [document]} (arrange/insert-atom-into-bond base 3 {:fixed fixed :bend bend :element element})
          arrow (get-in document [:objects 4])
          anchor (get-in arrow [:anchors :to])
          contact (mechanism-arrows/attached-contact document (:to arrow) anchor)]
      (is (= [4 -35] (:from arrow)))
      (is (= [:bonds 3] (:item anchor)))
      (is (some? contact))
      (when (= 0.5 fraction) (is (= fraction (:fraction anchor))))
      (is (close? (first (:point contact)) (first (:to arrow)))))))

(deftest a-bond-insertion-with-no-exposed-contact-leaves-the-preview-editable
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [2 0]}})
                 (m/connect 1 2)
                 (assoc-in [:objects 4] {:kind :arrow :arrow-type :normal :from [4 -35]
                                        :to [1 -2] :control [1 -16]
                                        :anchors {:to {:item [:bonds 3] :fraction 0.5}}}))
        started (editor/begin-bond-insertion (editor/create base) 3)
        blocked (editor/preview-bond-insertion started {:element :O})
        recovered (editor/preview-bond-insertion blocked {:element :C})]
    (is (some? (get-in started [:structure-preview :preview])))
    (is (= base (editor/document blocked)))
    (is (nil? (get-in blocked [:structure-preview :preview])))
    (is (re-find #"no visible attachment" (get-in blocked [:structure-preview :pending-label])))
    (is (some? (get-in recovered [:structure-preview :preview])))
    (is (= [:bonds 3] (get-in (editor/document recovered) [:objects 4 :anchors :to :item])))))

(deftest expanding-a-ring-carries-branches-and-its-fill
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        [a b] (m/ends (get-in document [:bonds (first bonds)]))
        root (nth atoms 3)
        position (get-in document [:nodes root :pos])
        [branch first-atom] (m/add-atom document (v/translate position [24 0]))
        [branch end] (m/add-atom branch (v/translate position [35 -6]) {:elem :O})
        old-boundary (ring-fills/boundary atoms)
        before (-> branch (m/connect root first-atom {:display :wedge}) (m/connect first-atom end)
                   (ring-fills/set-fill old-boundary "#E1ECF3"))
        {:keys [document atom ring-size]} (arrange/insert-atom-into-bond before (first bonds) {:element :O})
        anchored (:document (arrange/insert-atom-into-bond before (first bonds) {:element :O :fixed a}))
        ring (first (ring-fills/faces document))
        pos #(get-in %1 [:nodes %2 :pos])
        mid #(v/scale (v/translate (pos % a) (pos % b)) 0.5)
        lengths (fn [doc]
                  (mapv (fn [[a b]] (v/distance (pos doc a) (pos doc b))) [[root first-atom] [first-atom end]]))
        unsaturated (m/edit-bond before (second bonds) {:order 2})
        unsaturated-expanded (:document (arrange/insert-atom-into-bond unsaturated (first bonds) {}))
        fused (:document (construction/ring before {:bond (second bonds) :size 5}))]
    (is (= 7 ring-size (count ring)))
    (is (some #{atom} ring))
    (is (= :O (get-in document [:nodes atom :elem])))
    (is (= {ring "#E1ECF3"} (:ring-fills document)))
    (is (close? 0 (v/distance (mid before) (mid document))))
    (is (= (pos before a) (pos anchored a)))
    (is (every? true? (map close? (lengths before) (lengths document))))
    (is (= (m/wedged-atom (first (filter m/wedged-atom (vals (:bonds before)))))
           (m/wedged-atom (first (filter m/wedged-atom (vals (:bonds document)))))))
    (is (= (get-in unsaturated [:bonds (second bonds)])
           (get-in unsaturated-expanded [:bonds (second bonds)])))
    (is (nil? (arrange/insertion-site (m/edit-bond before (second bonds) {:order 1.5}) (first bonds))))
    (is (= (set (m/ends (get-in before [:bonds (second bonds)])))
           (set (:shared-edge (arrange/insertion-site fused (first bonds))))))
    (is (nil? (arrange/insertion-site fused (second bonds))))))

(deftest removing-a-chain-linker-restores-both-end-angles
  (let [original (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}
                                           3 {:pos [21 12] :elem :F} 4 {:pos [21 -12] :elem :Cl}})
                     (m/connect 1 2 {:style {:color "#315F58"}})
                     (m/connect 2 3)
                     (m/connect 2 4)
                     (assoc-in [:nodes 2 :tetrahedral-order] [5 6 7 0]))
        {:keys [document atom]} (arrange/insert-atom-into-bond original 5 {:element :O :fixed 1})
        {shortened :document bond :bond fixed :fixed} (arrange/remove-linker document atom nil)]
    (is (= 9 bond))
    (is (= [1 2] (vec (sort (m/ends (get-in shortened [:bonds bond]))))))
    (is (= 2 fixed) "the default keeps the larger branch stationary")
    (is (= (get-in document [:nodes 2 :pos]) (get-in shortened [:nodes 2 :pos])))
    (let [{restored :document} (arrange/remove-linker document atom 1)]
      (is (= (:bonds original) (:bonds restored)))
      (is (= [5 6 7 0] (m/tetrahedral-order restored 2)))
      (doseq [atom (keys (:nodes original))]
        (is (close? 0 (v/distance (get-in original [:nodes atom :pos]) (get-in restored [:nodes atom :pos]))))))
    (is (nil? (arrange/linker-site (assoc-in document [:nodes atom :charge] 1) atom)))
    (is (nil? (arrange/linker-site (assoc-in document [:objects 30]
                                          {:kind :arrow :anchors {:from {:item [:nodes atom]}}}) atom)))))

(deftest a-shortened-link-keeps-arrow-sites-from-both-original-bonds
  (let [chain (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [12 0] :elem :O} 3 {:pos [12 20]}})
                  (m/connect 2 1) (m/connect 2 3))]
    (doseq [[source from to] [[4 [3 -1] [-20 -35]] [5 [13 15] [45 38]]]
            fixed [1 3]]
      (let [arrow {:kind :arrow :type :normal :from from :to to
                   :anchors {:from {:item [:bonds source] :fraction 0.75}}}
            {shortened :document kept :bond} (arrange/remove-linker (assoc-in chain [:objects 6] arrow) 2 fixed)
            updated (get-in shortened [:objects 6])
            anchor (get-in updated [:anchors :from])
            fraction (/ (if (= source 4) 3 27) 32)]
        (is (= [:bonds kept] (:item anchor)))
        (is (close? (if (= fixed 1) (- 1 fraction) fraction) (:fraction anchor)))
        (is (= to (:to updated)))
        (is (not= from (:from updated)))))))

(deftest a-ring-resize-checks-new-label-ink-and-foreground-layers
  (let [{:keys [document bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        {expanded :document inserted :atom} (arrange/insert-atom-into-bond document (first bonds) {:element :O})
        [x y] (get-in expanded [:nodes inserted :pos])
        panel-id (m/next-id expanded)
        tiny-panel (assoc (shapes/from-corners :rectangle [(- x 2) (- y 2)] [(+ x 2) (+ y 2)]) :filled? true)
        foreground #(assoc-in % [:objects panel-id] tiny-panel)
        backdrop #(assoc-in % [:objects panel-id] (assoc tiny-panel :layer -1))
        foreground-result (arrange/ring-resize-obstacles (foreground document) (foreground expanded))
        water-id (inc panel-id)
        water #(assoc-in % [:nodes water-id] {:pos [x y] :elem :O})
        label-result (arrange/ring-resize-obstacles (water document) (water expanded))]
    (is (= #{panel-id} (:objects foreground-result)))
    (is (= #{water-id} (:nodes label-result)))
    (is (nil? (arrange/ring-resize-obstacles (backdrop document) (backdrop expanded))))))

(deftest a-contracted-ring-checks-a-new-chord-between-stationary-atoms
  (let [panel {:layer 0 :filled? true}
        document (-> m/blank
                     (assoc :nodes {1 {:pos [107 100]} 2 {:pos [123 100]} 3 {:pos [115 112]}})
                     (m/connect 1 3) (m/connect 3 2)
                     (assoc-in [:objects 8] (merge (shapes/from-corners :rectangle [114 99] [116 101]) panel)))
        contracted (-> document (m/delete-selection #{[:nodes 3]}) (m/connect 1 2))]
    (is (= (:nodes contracted) (dissoc (:nodes document) 3)))
    (is (= #{8} (:objects (arrange/ring-resize-obstacles document contracted))))))

(deftest a-ring-resize-checks-painted-bonds-without-requiring-a-centreline-crossing
  (let [before (assoc m/blank
                      :nodes {1 {:pos [100 100]} 2 {:pos [116 100]} 3 {:pos [100 104]} 4 {:pos [116 104]}}
                      :bonds {10 {:nodes #{1 2} :ends [1 2] :order 1}
                              11 {:nodes #{3 4} :ends [3 4] :order 1 :style {:line-width 3}}})
        move #(m/transform-selection %1 #{[:nodes 1] [:nodes 2]} (fn [point] (v/translate point [0 %2])))
        clear (move before 1)
        touching (move before 2.6)]
    (is (empty? (drawing/bond-crossings touching)))
    (is (nil? (arrange/ring-resize-obstacles before clear)))
    (is (= #{11} (:bonds (arrange/ring-resize-obstacles before touching))))
    (is (nil? (arrange/ring-resize-obstacles touching (move touching 0.1))))))

(deftest split-and-rejoined-ring-bonds-retain-existing-crossings
  (let [before (assoc m/blank
                      :nodes {1 {:pos [100 100]} 2 {:pos [140 100]} 3 {:pos [134 90]} 4 {:pos [134 110]}}
                      :bonds {10 {:nodes #{1 2} :ends [1 2] :order 1}
                              11 {:nodes #{3 4} :ends [3 4] :order 1}})
        split (-> before
                  (assoc-in [:nodes 5] {:pos [115 101]})
                  (assoc-in [:bonds 10] {:nodes #{1 5} :ends [1 5] :order 1})
                  (assoc-in [:bonds 12] {:nodes #{5 2} :ends [5 2] :order 1}))]
    (is (= 1 (count (drawing/bond-crossings before)) (count (drawing/bond-crossings split))))
    (is (nil? (arrange/ring-resize-obstacles before split)))
    (is (nil? (arrange/ring-resize-obstacles split before)))))

(deftest a-contraction-can-turn-its-new-chord-clear-of-foreground-artwork
  (let [{:keys [document atoms]} (construction/ring m/blank {:at [100 100] :size 7})
        atom (first atoms)
        panel (assoc (shapes/from-corners :rectangle [106.05 105] [106.45 105.4]) :filled? true)
        id (m/next-id document)
        before (assoc-in document [:objects id] panel)
        standard (:document (arrange/remove-linker document atom nil))
        {fitted :document bond :bond :keys [clear-fit?]} (arrange/remove-linker before atom nil)
        chord (fn [drawing]
                (mapv #(get-in drawing [:nodes % :pos]) (m/ends (get-in drawing [:bonds bond]))))
        midpoint (fn [[a b]] (v/scale (v/translate a b) 0.5))]
    (is (= #{id} (:objects (arrange/ring-resize-obstacles before (assoc-in standard [:objects id] panel)))))
    (is clear-fit?)
    (is (nil? (arrange/ring-resize-obstacles before fitted)))
    (is (= panel (get-in fitted [:objects id])))
    (is (close? 0 (v/distance (midpoint (chord standard)) (midpoint (chord fitted)))))
    (is (close? (apply v/distance (chord standard)) (apply v/distance (chord fitted))))))

(deftest contracting-a-ring-keeps-the-old-chord-midpoint-and-fill
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        [a b] (m/ends (get-in document [:bonds (first bonds)]))
        root (nth atoms 3)
        [branch end] (m/add-atom document (v/translate (get-in document [:nodes root :pos]) [24 0]))
        original (-> branch (m/connect root end {:display :wedge})
                     (ring-fills/set-fill (ring-fills/boundary atoms) "#E1ECF3"))
        {expanded :document atom :atom} (arrange/insert-atom-into-bond original (first bonds) {:element :O})
        {contracted :document size :ring-size} (arrange/remove-linker expanded atom nil)
        fixed (:document (arrange/remove-linker expanded atom b))
        point #(get-in %1 [:nodes %2 :pos])]
    (is (= 6 size))
    (is (= (:bonds original) (:bonds contracted)))
    (is (= (:ring-fills original) (:ring-fills contracted)))
    (doseq [id (keys (:nodes original))]
      (is (close? 0 (v/distance (point original id) (point contracted id)))))
    (is (close? 0 (v/distance (point expanded b) (point fixed b))))
    (let [with-double (m/edit-bond expanded (second bonds) {:order 2})
          shortened (:document (arrange/remove-linker with-double atom nil))]
      (is (= (get-in with-double [:bonds (second bonds)])
             (get-in shortened [:bonds (second bonds)]))))
    (is (:shared-edge (arrange/linker-site (:document (construction/ring expanded {:bond (second bonds) :size 5})) atom)))
    (let [{:keys [document atoms]} (construction/ring m/blank {:at [0 0] :size 3})]
      (is (nil? (arrange/linker-site document (first atoms)))))))

(deftest resizing-a-ring-keeps-the-double-stroke-gap-and-unknown-stereo
  (let [{:keys [document bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        alkene (nth bonds 3)
        [a b] (m/ends (get-in document [:bonds alkene]))
        start (get-in document [:nodes a :pos])
        skewed (m/transform-selection document #{[:nodes b]}
                                      #(v/translate % (v/scale (v/displacement start %) 0.12)) false)
        before (m/edit-bond skewed alkene {:order 2 :display :wavy :double-side 0})
        {resized :document} (arrange/insert-atom-into-bond before (first bonds) {})
        length (fn [doc] (apply v/distance (map #(get-in doc [:nodes % :pos]) [a b])))
        gap (fn [doc]
              (let [{:keys [bond-spacing bond-spacing-abs]}
                    (drawing/style doc (get-in doc [:bonds alkene]))]
                (or bond-spacing-abs (* (length doc) bond-spacing))))]
    (is (not (close? (length before) (length resized))))
    (is (close? (gap before) (gap resized)))
    (is (m/crossed-double? (get-in resized [:bonds alkene])))
    (is (= 0 (get-in resized [:bonds alkene :double-side])))
    (is (nil? (arrange/linker-site before a)))))

(deftest resizing-keeps-kekule-aromatic-circuits-intact
  (doseq [size [5 6]
          :let [{:keys [document bonds atoms]} (construction/ring m/blank {:at [100 100] :size size :alternating? true})
                lone-pair-donor (some #(when (= 2 (m/bond-order document %)) %) atoms)
                aromatic (if (= 5 size) (assoc-in document [:nodes lone-pair-donor :elem] :N) document)]]
    (doseq [bond bonds]
      (is (nil? (arrange/insertion-site aromatic bond))))))

(deftest ring-expansion-blocks-a-flipped-exocyclic-double-bond
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        [a b] atoms
        start (get-in document [:nodes a :pos])
        edge-angle (v/angle (v/displacement start (get-in document [:nodes b :pos])))
        ;; This alkene is just outside the ring. Changing the interior angle would
        ;; move the ring ray across it in the frame of the attached branch.
        tip (v/translate start (v/rotate-degrees [20 0] (- edge-angle 2)))
        [document carbon] (m/add-atom document tip)
        [document fluorine] (m/add-atom document (v/translate tip [-14 0]) {:elem :F})
        alkene (m/next-id document)
        before (-> document (m/connect a carbon {:order 2}) (m/connect carbon fluorine))
        unknown (m/edit-bond before alkene {:display :wavy})]
    (is (:ring (arrange/insertion-site before (first bonds))))
    (is (thrown-with-msg? js/Error #"change double-bond stereochemistry"
                          (arrange/insert-atom-into-bond before (first bonds) {})))
    (is (= 7 (:ring-size (arrange/insert-atom-into-bond unknown (first bonds) {}))))))

(deftest resizing-a-spiro-ring-checks-both-rays-at-the-shared-centre
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        pin (apply max-key #(get-in document [:nodes % :pos 0]) atoms)
        outer (construction/ring document {:atom pin :size 5})
        original (:document outer)
        edge (nth (:bonds outer) 2)
        {expanded :document atom :atom shared :shared-atom} (arrange/insert-atom-into-bond original edge {:element :O})
        {restored :document smaller :ring-size restored-pin :shared-atom} (arrange/remove-linker expanded atom pin)
        [a b] (m/ends (get-in original [:bonds edge]))
        at #(get-in %1 [:nodes %2 :pos])
        near-pin (second (:atoms outer))
        pivot (at original pin)
        old-ray (v/displacement pivot (at original near-pin))
        new-ray (v/displacement pivot (at expanded near-pin))
        swing (v/signed-angle (- (v/angle new-ray) (v/angle old-ray)))
        ;; Place a second ring just beyond the old spoke and put a wedge on its
        ;; nearer edge. Widening the first ring would cross that fixed ray.
        crowded-ray (v/normalize (v/translate old-ray new-ray) 14.4)
        [crowded first-atom] (m/add-atom (m/selected-document original (:selection outer))
                                        (v/translate pivot crowded-ray))
        [crowded second-atom] (m/add-atom crowded (v/translate pivot (v/rotate-degrees crowded-ray (* (js/Math.sign swing) 42))))
        crowded (-> crowded
                    (m/connect pin first-atom {:display :wedge})
                    (m/connect first-atom second-atom)
                    (m/connect second-atom pin))
        blocked (editor/begin-bond-insertion (editor/create crowded) edge)]
    (is (= pin shared restored-pin))
    (is (= 5 smaller))
    (is (= (select-keys (:nodes original) atoms) (select-keys (:nodes expanded) atoms) (select-keys (:nodes restored) atoms)))
    (is (= (select-keys (:bonds original) bonds) (select-keys (:bonds restored) bonds)))
    (is (close? 6 (abs swing)))
    (is (thrown-with-msg? js/Error #"shared atom stays fixed"
                          (arrange/insert-atom-into-bond original edge {:fixed a})))
    (is (thrown-with-msg? js/Error #"shared atom stays fixed"
                          (arrange/remove-linker expanded atom b)))
    (is (nil? (get-in blocked [:structure-preview :preview])))
    (is (re-find #"change stereochemistry at the spiro junction" (get-in blocked [:structure-preview :pending-label])))))

(deftest a-shortened-ring-fits-a-wide-chord-between-two-spiro-centres
  (let [{:keys [document atoms]} (construction/ring m/blank {:at [100 100] :size 6})
        [a removed _ b] atoms
        left (construction/ring document {:atom a :size 5})
        right (construction/ring (:document left) {:atom b :size 5})
        original (:document right)
        fixed (into (set (:atoms left)) (:atoms right))
        pins #{a b}
        {contracted :document shared :shared-atoms size :ring-size}
        (arrange/remove-linker original removed nil)
        face (some #(when (= (set %) (disj (set atoms) removed)) %) (ring-fills/faces contracted))
        points (ring-fills/points contracted face)
        lengths (map #(apply v/distance %) (partition 2 1 (conj points (first points))))
        original-length (get-in document [:style :bond-length])]
    (is (= pins (set shared)))
    (is (= 5 size (count face)))
    (is (= (select-keys (:nodes original) fixed) (select-keys (:nodes contracted) fixed)))
    ;; Two original-length bonds could only form a straight path along this
    ;; chord. A regular pentagon has room to bow above the chord.
    (is (> (first lengths) original-length))
    (is (every? #(close? (first lengths) %) lengths))
    (is (= 3 (count (ring-fills/faces contracted))))))

(deftest resizing-a-ring-keeps-three-spiro-junctions-fixed
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        [a _ b _ c] atoms
        spiro-a (construction/ring document {:atom a :size 4})
        spiro-b (construction/ring (:document spiro-a) {:atom b :size 4})
        spiro-c (construction/ring (:document spiro-b) {:atom c :size 4})
        original (:document spiro-c)
        fixed (into #{} (mapcat :atoms) [spiro-a spiro-b spiro-c])
        {expanded :document junctions :shared-atoms inserted :atom size :ring-size conflicts :conflicts}
        (arrange/insert-atom-into-bond original (first bonds) {:element :O})
        {restored :document restored-junctions :shared-atoms}
        (arrange/remove-linker expanded inserted nil)]
    (is (= #{a b c} (set junctions) (set restored-junctions)))
    (is (= 7 size))
    (is (zero? conflicts))
    (is (= 4 (count (ring-fills/faces expanded))))
    (is (= (select-keys (:nodes original) fixed)
           (select-keys (:nodes expanded) fixed)
           (select-keys (:nodes restored) fixed)))
    (doseq [atom atoms]
      (is (< (v/distance (get-in original [:nodes atom :pos]) (get-in restored [:nodes atom :pos])) 1e-6)))))

(deftest editing-an-outer-ring-leaves-the-fused-core-untouched
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 6})
        lower (construction/ring document {:bond (nth bonds 3) :size 6})
        upper (construction/ring (:document lower) {:bond (first bonds) :size 6})
        upper-face (ring-fills/boundary (:atoms upper))
        core-face (ring-fills/boundary atoms)
        original (-> (:document upper)
                     (ring-fills/set-fill upper-face "#F4E4E8")
                     (ring-fills/set-fill core-face "#E1ECF3"))
        outside-edge (nth (:bonds upper) 3)
        {expanded :document atom :atom pins :shared-edge size :ring-size}
        (arrange/insert-atom-into-bond original outside-edge {:element :O})
        {restored :document smaller :ring-size restored-pins :shared-edge} (arrange/remove-linker expanded atom nil)
        resized-face (some #(when (some #{atom} %) %) (keys (:ring-fills expanded)))
        core-ids (into (set atoms) (:atoms lower))
        point #(get-in %1 [:nodes %2 :pos])
        [pin] (:atoms upper)
        near-pin (peek (:atoms upper))
        ray-before (v/displacement (point original pin) (point original near-pin))
        ray-after (v/displacement (point expanded pin) (point expanded near-pin))
        crowded-ray (v/normalize (v/translate ray-before ray-after) 15)
        [crowded substituent] (m/add-atom original (v/translate (point original pin) crowded-ray))
        crowded (m/connect crowded pin substituent {:display :wedge})
        blocked (editor/begin-bond-insertion (editor/create crowded) outside-edge)
        delocalized (reduce #(m/edit-bond %1 %2 {:order 1.5}) original bonds)
        delocalized-resized (:document (arrange/insert-atom-into-bond delocalized outside-edge {:element :O}))]
    (is (= 7 size))
    (is (= 6 smaller))
    (is (= (set (take 2 (:atoms upper))) (set pins) (set restored-pins)))
    (is (= (select-keys (:nodes original) core-ids) (select-keys (:nodes expanded) core-ids)))
    (is (= (select-keys (:bonds original) bonds) (select-keys (:bonds expanded) bonds)))
    (is (= (select-keys (:bonds delocalized) bonds) (select-keys (:bonds delocalized-resized) bonds)))
    (is (= "#E1ECF3" (get-in expanded [:ring-fills core-face])))
    (is (= 7 (count resized-face)))
    (is (= "#F4E4E8" (get-in expanded [:ring-fills resized-face])))
    (is (= (:ring-fills original) (:ring-fills restored)))
    (doseq [id (keys (:nodes original))]
      (is (close? 0 (v/distance (point original id) (point restored id)))))
    (is (nil? (arrange/insertion-site original (first bonds))))
    (is (= 2 (count (:shared-edges (arrange/insertion-site original (second bonds))))) "the exposed edge still belongs to only one face")
    (is (thrown-with-msg? js/Error #"change stereochemistry"
                          (arrange/insert-atom-into-bond crowded outside-edge {})))
    (is (nil? (get-in blocked [:structure-preview :preview])))
    (is (re-find #"change stereochemistry" (get-in blocked [:structure-preview :pending-label])))))

(deftest shortening-a-ring-between-fused-edges-fits-the-edited-path-to-its-fixed-chord
  (let [{:keys [document atoms bonds]} (construction/ring m/blank {:at [100 100] :size 8})
        above (construction/ring document {:bond (first bonds) :size 5})
        below (construction/ring (:document above) {:bond (nth bonds 4) :size 5})
        original (:document below)
        [_ a removed remaining b] atoms
        {contracted :document edges :shared-edges size :ring-size} (arrange/remove-linker original removed nil)
        at #(get-in %1 [:nodes %2 :pos])
        fixed (into (set (:atoms above)) (:atoms below))
        old-length (get-in original [:style :bond-length])
        lengths [(v/distance (at contracted a) (at contracted remaining))
                 (v/distance (at contracted remaining) (at contracted b))]]
    (is (= 7 size))
    (is (= 2 (count edges)))
    (is (= 3 (count (ring-fills/faces contracted))))
    (is (= (select-keys (:nodes original) fixed) (select-keys (:nodes contracted) fixed)))
    (is (every? #(< old-length % (* 1.4 old-length)) lengths))
    (is (close? (first lengths) (second lengths)))
    (doseq [atom (disj (set atoms) remaining removed)]
      (is (= (at original atom) (at contracted atom))))))

(deftest bracket-pair-handles-follow-the-rotated-spines
  (let [[drawing _ group] (brackets/add-pair ethanol :curly [20 10] [60 34] {:line-width 1.1})
        selection #{[:groups group]}
        rotated (arrange/rotate drawing selection 33 [0 0])
        {:keys [pair handles center] :as frame} (arrange/selection-frame rotated selection 2.5)
        {:keys [point anchor] :as grip} (handles 2)
        [across down] (:axes pair)
        resize (fn [delta modifiers]
                 (let [{:keys [pivot value]} (arrange/frame-transform frame grip point
                                                                     (v/translate point delta) modifiers)]
                   (brackets/stretch-pair rotated pair value pivot)))
        dimensions (fn [document]
                     (let [[l t r b] (:box (brackets/selected-pair document selection))] [(- r l) (- b t)]))
        width-only (resize (v/scale across 9) {})
        centred (resize (v/scale down 5) {:alt true})
        proportional (resize (v/scale (v/displacement center anchor) 0.4) {:alt true :shift true})
        narrow (resize (v/scale across -100) {})]
    (is (= :stretch (:operation grip)))
    (is (every? true? (map close? [49 24] (dimensions width-only))))
    (is (every? true? (map close? [40 34] (dimensions centred))))
    (is (< (v/distance center (:center (arrange/selection-frame centred selection 2.5))) 1e-6))
    (is (every? true? (map close? [56 33.6] (dimensions proportional))))
    (is (close? 10.4 (first (dimensions narrow))))
    (doseq [document [width-only centred proportional narrow]
            item (:items pair)]
      (is (= (select-keys (get-in rotated item) [:lip :style])
             (select-keys (get-in document item) [:lip :style])))
      (is (= (:nodes rotated) (:nodes document))))))

(def area-document
  (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [10 0]} 3 {:pos [0 10]} 4 {:pos [10 10]}}
                :objects {5 {:kind :arrow :from [40 0] :to [80 0]}
                          6 {:kind :text :text "Unicode αβ" :pos [30 50]}}))
(def concave [[-5 -5] [15 -5] [15 4] [4 4] [4 15] [-5 15]])

(deftest an-alkene-mirror-detects-a-new-crossing-with-a-stationary-bond
  (let [source (assoc m/blank
                      :nodes {1 {:pos [0 0]} 2 {:pos [18 0]} 3 {:pos [-9 -15]} 4 {:pos [27 15] :elem :F}
                              5 {:pos [17 -8]} 6 {:pos [32 -8]}}
                      :bonds {7 {:ends [1 2] :nodes #{1 2} :order 2}
                              8 {:ends [1 3] :nodes #{1 3}} 9 {:ends [2 4] :nodes #{2 4}}
                              10 {:ends [5 6] :nodes #{5 6}}})
        [short-side other-side] (arrange/alkene-sides source 7)
        reflected (arrange/flip-alkene-side source short-side)
        obstacles (arrange/mirrored-branch-obstacles source short-side reflected)]
    (is (= #{2 4} (:atoms short-side)))
    (is (= {:bonds #{10}} obstacles))
    (is (nil? (arrange/mirrored-branch-obstacles source other-side (arrange/flip-alkene-side source other-side))))
    (is (nil? (arrange/mirrored-branch-obstacles reflected short-side reflected)))))

(deftest branch-rotation-keeps-the-painted-stereochemistry
  (let [source (-> m/blank
                   (assoc :nodes {1 {:pos [-10 0] :elem :O} 2 {:pos [0 0]}
                                  3 {:pos [10 0]} 4 {:pos [16 -8]} 5 {:pos [0 -10] :elem :N}})
                   (m/connect 2 1 {:display :wedge}) (m/connect 2 5) (m/connect 3 4) (m/connect 2 3))
        bond-id (fn [ends] (some (fn [[id bond]] (when (= ends (:nodes bond)) id)) (:bonds source)))
        attachment (bond-id #{2 3})
        branch (editor/begin-branch-edit (editor/create source) attachment)
        preview (editor/step-branch-angle branch 120)
        rotated (editor/document preview)
        placed (editor/place-branch preview)
        position #(get-in %1 [:nodes %2 :pos])
        length (fn [document [a b]] (v/distance (position document a) (position document b)))]
    (is (= #{3 4} (get-in branch [:branch-edit :side :atoms])))
    (is (= [-84 84] (get-in branch [:branch-edit :side :limits])))
    (is (= 84 (get-in preview [:branch-edit :angle])))
    (is (get-in preview [:branch-edit :limited?]))
    (is (= (:bonds source) (:bonds rotated)))
    (is (= (select-keys (:nodes source) [1 2 5]) (select-keys (:nodes rotated) [1 2 5])))
    (doseq [bond (vals (:bonds source)) :let [ends (m/ends bond)]]
      (is (close? (length source ends) (length rotated ends))))
    (is (= source (editor/document (editor/cancel preview)) (editor/document (editor/undo placed))))
    (is (= rotated (editor/document placed)))
    (let [selection (m/molecular-items source #{3 4})
          grab [13 -4]
          dragged (-> (assoc (editor/create source) :selection selection)
                      (editor/pointer-down grab {})
                      (editor/pointer-move (v/rotate-degrees grab 120) {}))]
      (is (= (get-in branch [:branch-edit :side]) (arrange/selected-branch source selection)))
      (is (= rotated (editor/document dragged)))
      (is (= "Rotation limited by stereochemistry" (get-in dragged [:gesture :drag-hint])))
      (is (nil? (arrange/selected-branch source (conj selection [:nodes 1]))))
      (is (nil? (arrange/selected-branch source (conj selection [:objects 6])))))
    (let [alkene (-> source (update :bonds dissoc (bond-id #{1 2}))
                     (assoc-in [:bonds (bond-id #{2 5}) :order] 2))
          side (first (filter #(= 2 (:fixed %)) (arrange/branch-sides alkene attachment)))]
      (is (= [-84 84] (:limits side)))
      (is (= -84 (arrange/branch-rotation-angle -120 (:limits side)))))))

(deftest a-rotating-branch-keeps-its-attached-caption-clear
  (let [source (-> m/blank
                   (assoc :nodes {1 {:pos [0 0]} 2 {:pos [14 0]} 3 {:pos [28 0]}})
                   (m/connect 1 2) (m/connect 2 3)
                   (assoc-in [:objects 6] {:kind :text :text "Assigned" :pos [45 -15]
                                            :analysis-basis {:atoms #{2 3} :bonds #{5}}}))
        side {:fixed 1 :atoms #{2 3}}
        rotate #(arrange/rotate-branch % side -90)
        paint (first (drawing/object-ink-regions (rotate source) 6))
        center (v/box-center (:box paint))
        panel (assoc (shapes/from-corners :rectangle (v/translate center [-2 -2]) (v/translate center [2 2]))
                     :filled? true)
        near-panel (assoc-in source [:objects 7] panel)
        back-panel (assoc-in near-panel [:objects 7 :layer] -1)
        fixed-caption (assoc-in near-panel [:objects 6 :analysis-basis :page-fixed?] true)
        obstacles #((arrange/branch-clearance % side) (rotate %))]
    (is (= {:objects #{7}} (obstacles near-panel)))
    (is (nil? (obstacles back-panel)))
    (is (nil? (obstacles fixed-caption)))
    (is (= (get-in fixed-caption [:objects 6]) (get-in (rotate fixed-caption) [:objects 6])))))

(deftest branch-rotation-preserves-a-four-coordinate-stereocentre
  (async done
    (let [source (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [16 3] :elem :F}
                                              3 {:pos [0 -16] :elem :Cl} 4 {:pos [-16 5] :elem :Br}
                                              5 {:pos [-4 15] :elem :O}})
                     (m/connect 1 2) (m/connect 1 3) (m/connect 1 4) (m/connect 1 5 {:display :wedge}))
          side (first (arrange/branch-sides source 6))
          angles (map #(arrange/branch-rotation-angle % (:limits side)) [-137 137])]
      (is (= #{2} (:atoms side)))
      (is (every? #(and (< 0 (abs %)) (< (abs %) 137)) angles))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles
                                           (cons source (map #(arrange/rotate-branch source side %) angles)))))
          (.then (fn [results]
                   (is (re-find #"@" (aget results 0)))
                   (is (apply = (array-seq results)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest terminal-stereochemistry-survives-a-native-resave
  (async done
    (let [read-fixture #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/terminal-stereo.cdxml") "utf8"))
          browser (read-fixture "transfer")
          native (read-fixture "native")
          position #(get-in %1 [:nodes %2 :pos])]
      (is (= 6 (count (:nodes native))))
      (is (= #{4} (set (keep m/wedged-atom (vals (:bonds native))))))
      (doseq [id (keys (:nodes browser))]
        (is (< (v/distance (position browser id) (position native id)) 0.003)))
      (-> (chemistry/write-smiles native)
          (.then (fn [smiles]
                   (is (= "O[C@H](Cl)/C=C/F" smiles))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest invert-selection-protects-atom-and-bond-boundaries-and-keeps-groups-intact
  (let [group #{[:nodes 6] [:nodes 7] [:bonds 8] [:objects 9]}
        document (-> ethanol
                     (assoc :groups {10 group})
                     (assoc-in [:nodes 6] {:pos [45 0]})
                     (assoc-in [:nodes 7] {:pos [59 0]})
                     (assoc-in [:bonds 8] {:nodes #{6 7}})
                     (assoc-in [:objects 9] {:kind :text :pos [50 15] :text "Control"}))
        all (m/all-items document)
        atom #{[:nodes 3]}
        bond #{[:bonds 4]}
        neighbours #{[:nodes 1] [:nodes 2] [:bonds 4]}]
    (is (= all (selection/invert-items document #{})))
    (is (= #{} (selection/invert-items document all)))
    (is (= (into group neighbours) (selection/invert-items document atom)))
    (is (= (conj group [:nodes 3]) (selection/invert-items document bond)))
    (is (= atom (selection/invert-items document (selection/invert-items document atom))))
    (is (= neighbours (selection/invert-items document (selection/invert-items document bond))))
    (is (= (m/all-items ethanol) (selection/invert-items document #{[:objects 9]})))
    (let [title [:objects 11]
          with-alternatives (-> document
                                (assoc-in title {:kind :text :pos [42 26] :text "R1"})
                                (assoc :alternative-definitions [{:title title :items #{[:nodes 6]}}]))]
      (is (= (m/all-items ethanol) (selection/invert-items with-alternatives #{[:nodes 6]}))))
    (let [state (assoc (editor/create document) :selection group :hover [:nodes 3] :tool :lasso)
          inverted (editor/invert-selection state)]
      (is (identical? (:history state) (:history inverted)))
      (is (= :lasso (:tool inverted)))
      (is (nil? (:hover inverted)))
      (is (= (m/all-items ethanol) (:selection inverted))))))

(deftest matching-chemistry-respects-types-and-the-current-selection
  (let [document (assoc m/blank
                        :nodes {1 {:elem :O} 2 {:elem :O :isotope 18} 3 {:elem :O :charge -1}
                                4 {:elem :C} 5 {:elem :C :label "Boc"}
                                6 {:elem :* :element-list {:elements [:O :N]}}
                                7 {:elem :O :mol-alias "Ligand"} 8 {}}
                        :bonds {9 {:nodes #{1 4} :order 2}
                                10 {:nodes #{2 8} :order 2 :display2 :solid :double-side -1}
                                11 {:nodes #{3 8} :order 2 :display2 :dash}
                                12 {:nodes #{1 2} :display :wedge}
                                13 {:nodes #{3 4} :display :wedge-end}
                                14 {:nodes #{4 8} :display :hash}})]
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (selection/chemical-matches document [:nodes 1])))
    (is (= #{[:nodes 4] [:nodes 8]} (selection/chemical-matches document [:nodes 4])))
    (is (nil? (selection/chemical-matches document [:nodes 6])))
    (is (= #{[:nodes 1]} (selection/chemical-matches document [:nodes 1] #{[:bonds 9] [:nodes 5]})))
    (is (= #{[:bonds 9] [:bonds 10]} (selection/chemical-matches document [:bonds 9])))
    (is (= #{[:bonds 12] [:bonds 13]} (selection/chemical-matches document [:bonds 13])))
    (is (= #{[:bonds 9]} (selection/chemical-matches document [:bonds 9] #{[:nodes 1] [:nodes 4] [:nodes 8]})))))

(deftest selection-follows-the-lasso-rather-than-its-bounding-box
  (is (= #{[:nodes 1] [:nodes 2] [:nodes 3]} (selection/lasso area-document concave)))
  (is (selection/inside-polygon? concave [4 4]) "Boundary points are included")
  (is (not (selection/inside-polygon? concave [10 10])))
  (is (not (selection/inside-polygon? [[0 0] [10 0]] [2 0])))
  (is (not (contains? (selection/rectangle area-document [35 -5] [45 5]) [:objects 5]))
      "Enclosing only the arrow's start does not select the whole arrow")
  (is (contains? (selection/rectangle area-document [-10 -10] [100 60]) [:objects 6])))

(deftest dense-lasso-keeps-boundaries-and-crossing-parity
  (let [points (concat (for [x (range -5 16) y (range -5 16)] [x y])
                       [[(+ 4 1e-9) 9] [(+ 4 1e-7) 9] [9 (+ 4 1e-9)] [9 (+ 4 1e-7)]])
        nodes (into {} (map-indexed (fn [index point] [(inc index) {:pos point}])) points)
        document (assoc m/blank :nodes nodes)
        segments (partition 2 1 (conj concave (first concave)))
        sampled (into [] (mapcat (fn [[a b]] (map #(curves/interpolate a b (/ % 16)) (range 16)))) segments)]
    (doseq [trace [sampled (vec (reverse sampled))
                   (mapv #(v/rotate-degrees % 27) (conj sampled (peek sampled)))]
            laps [1 2 3]
            :let [polygon (into [] cat (repeat laps trace))
                  bounds (v/points-box polygon)
                  expected (into #{} (keep (fn [[id {:keys [pos]}]]
                                             (when (and (selection/inside-box? bounds pos)
                                                        (selection/inside-polygon? polygon pos))
                                               [:nodes id])))
                                 nodes)]]
      (is (= expected (selection/lasso document polygon))))))

(deftest enclosing-an-offset-atom-label-selects-its-atom
  (let [document (assoc-in m/blank [:nodes 1]
                           {:elem :O :pos [20 20] :label-pos [57 22] :label-alignment :left
                            :label-runs [{:text "OH"}] :label-box [[57 12] [71 22]]})
        outer [[55 10] [73 10] [73 24] [55 24]]
        notch [[55 10] [73 10] [73 24] [65 24] [65 17] [63 17] [63 24] [55 24]]]
    (is (= [[57 12] [71 22]] (:box (drawing/label-layout document 1))))
    (is (= #{[:nodes 1]} (selection/rectangle document [55 10] [73 24])))
    (is (= #{[:nodes 1]} (selection/lasso document outer)))
    (is (empty? (selection/lasso document notch)))
    (let [dense (fn [trace]
                  (into [] (mapcat (fn [[a b]]
                                    (map #(curves/interpolate a b (/ % 24)) (range 24))))
                        (v/polygon-edges trace)))]
      (doseq [trace [outer notch]
              :let [path (dense trace)
                    expected (if (= trace outer) #{[:nodes 1]} #{})]
              laps [1 2 3]
              direction [path (rseq path)]]
        (is (= (if (odd? laps) expected #{})
               (selection/lasso document (into [] cat (repeat laps direction)))))))))

(deftest a-concave-lasso-selects-an-arrow-by-its-shaft-and-head
  (let [arrow (arrows/set-handle {:kind :arrow :from [0 0] :to [108 0]} :bend [54 21.6])
        document (assoc m/blank :nodes {1 {:pos [54 4]}} :objects {2 arrow})
        wrapped [[-14 -14] [4 -14] [10 2] [22 10] [36 15] [54 18] [72 15] [88 6] [101 -2] [104 -14]
                 [121 -14] [121 10] [102 23] [81 32] [54 35] [28 33] [9 24] [-11 10]]]
    (is (= #{[:objects 2]} (selection/lasso document wrapped)))
    (is (= #{[:nodes 1]} (selection/lasso document [[-5 -4] [106 -4] [106 28] [-5 28]])))))

(deftest lasso-detects-a-cut-between-sampled-arrow-points
  (let [arrow {:kind :arrow :from [0 0] :to [96 0] :head :none}
        document (assoc-in m/blank [:objects 1] arrow)
        notch [[-5 -5] [100 -5] [100 5] [10.6 5] [10.6 -1] [10.4 -1] [10.4 5] [-5 5]]
        paths (arrows/painted-paths arrow (drawing/style document arrow))]
    (is (every? #(selection/inside-polygon? notch %) (mapcat curves/samples paths)))
    (is (empty? (selection/lasso document notch)))
    (is (= #{[:objects 1]} (selection/lasso document [[-5 -5] [100 -5] [100 5] [-5 5]])))))

(deftest lasso-must-enclose-the-width-of-a-reaction-shaft
  (let [arrow {:kind :arrow :from [0 0] :to [96 0] :head :none :style {:line-width 4}}
        document (assoc-in m/blank [:objects 1] arrow)
        trace (fn [top] [[-5 top] [100 top] [100 5] [-5 5]])]
    (is (empty? (selection/lasso document (trace -1))))
    (is (= #{[:objects 1]} (selection/lasso document (trace -3))))))

(deftest multiline-caption-picking-follows-the-written-lines-at-either-angle
  (let [origin [10 20]
        caption {:kind :text :pos origin :text "Isolation note\n\nrt" :style {:line-spacing 20}}
        trace [[-2 4] [107 4] [107 34] [28 34] [28 65] [-2 65]]]
    (doseq [angle [0 23]
            :let [rotate #(v/transform-with-origin (fn [p] (v/rotate-degrees p (- angle))) % origin)
                  arrow {:kind :arrow :head :none :from (rotate [5 56]) :to (rotate [102 56])}
                  document (assoc m/blank :objects {1 arrow 2 (assoc caption :rotation angle)})
                  gap (rotate [35 56])
                  text-only (update document :objects dissoc 1)]]
      (is (= 1 (second (selection/object-ink-hit document gap 0.1))))
      (is (= #{[:objects 2]} (selection/lasso document (mapv rotate trace))))
      (is ((selection/sweep-visibility text-only gap gap) [:bonds 3] [0 1])))))

(deftest styled-caption-spaces-leave-underlying-ink-pickable
  (let [origin [20 30]
        caption {:kind :text :pos origin
                 :runs [{:text "N" :face 1 :size 12} {:text "            "} {:text "H" :face 2}]}]
    (doseq [angle [0 23 -48]
            :let [rotate #(v/transform-with-origin (fn [point] (v/rotate-degrees point (- angle))) % origin)
                  arrow {:kind :arrow :head :none :from (rotate [10 25]) :to (rotate [75 25])}
                  document (assoc m/blank :objects {1 arrow 2 (assoc caption :rotation angle)})
                  gap (rotate [42 25])
                  letter (rotate [24 25])]]
      (is (= [0 1] (selection/object-ink-hit document gap 0.01)))
      (is (= [0 2] (selection/object-ink-hit document letter 0.01)))
      (is (= [:objects 2] (editor/hit (update document :objects dissoc 1) gap 0.01)))
      (is (nil? (selection/selected-object-ink-at document gap #{[:objects 2]}))))))

(deftest region-selection-follows-svg-paint-and-transparent-holes
  (let [[artwork] (svg-artwork/from-source
                   (str "<svg xmlns='http://www.w3.org/2000/svg' width='100pt' height='100pt' viewBox='0 0 100 100'>"
                        "<path fill-rule='evenodd' d='M25 25H75V75H25Z M42 42H58V58H42Z'/></svg>"))
        selected #{[:objects 1]}
        outer [[18 18] [82 18] [82 82] [18 82] [18 18]]
        cutout (fn [left right]
                 (into outer [[left 45] [right 45] [right 55] [left 55] [left 45] [18 18]]))]
    (doseq [kind [:svg-artwork :math-formula]
            :let [document (assoc-in m/blank [:objects 1] (assoc artwork :kind kind))]]
      (is (= selected (selection/rectangle document [18 18] [82 82])))
      (is (empty? (selection/rectangle document [28 18] [82 82])))
      (is (= selected (selection/lasso document outer)))
      (is (= selected (selection/lasso document (cutout 45 55))))
      (is (empty? (selection/lasso document (cutout 30 39))))
      (is (empty? (selection/lasso document (into outer (rest outer))))))))

(deftest lasso-and-modifier-selections-have-no-document-history
  (let [initial (assoc (editor/create area-document) :tool :lasso :selection #{[:nodes 4]})
        dragged (reduce #(editor/pointer-move %1 %2 {:shift true})
                        (editor/pointer-down initial (first concave) {:shift true}) (rest concave))
        finished (editor/pointer-up dragged (first concave) {:shift true})]
    (is (= area-document (editor/document dragged)))
    (is (= #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]} (:selection finished)))
    (is (= #{[:nodes 4]} (:selection (editor/cancel dragged)))))
  (let [initial (assoc (editor/create area-document) :selection #{[:nodes 1] [:nodes 2]})
        toggled (-> initial (editor/pointer-down [0 0] {:shift true}) (editor/pointer-up [0 0] {:shift true}))]
    (is (= #{[:nodes 2]} (:selection toggled)))
    (is (empty? (get-in toggled [:history :past])))))

(deftest shift-updates-region-selection-throughout-the-drag
  (doseq [tool [:select :lasso]]
    (let [initial (assoc (editor/create area-document) :tool tool :selection #{[:nodes 4]})
          start (editor/pointer-down initial [-6 -6] {})
          points (if (= tool :select) [[5 5]] [[5 -6] [5 5] [-6 5] [-6 -6]])
          dragged (reduce #(editor/pointer-move %1 %2 {}) start points)
          held (editor/refresh-modifiers dragged {:shift true})
          released (editor/refresh-modifiers held {})
          finished (editor/pointer-up released (peek points) {:shift true})]
      (is (= #{[:nodes 1] [:nodes 4]} (:selection finished)))
      (is (= (:selection initial) (:selection (editor/cancel dragged))))
      (is (= area-document (editor/document finished)))
      (is (empty? (get-in finished [:history :past])))
      (is (= #{[:nodes 1] [:nodes 4]} (get-in held [:gesture :selection-preview])))
      (is (= #{[:nodes 1]} (get-in released [:gesture :selection-preview]))))))

(deftest duplicate-drags-preview-cancel-and-commit-once
  (let [source (cdxml/read (cdxml/write ethanol)) selected (m/all-items source)
        initial (assoc (editor/create source) :selection selected)
        dragged (-> initial (editor/pointer-down [0 0] {:alt true})
                    (editor/pointer-move [40 20] {:alt true :shift true}))
        copy (m/selected-document (editor/document dragged) (get-in dragged [:gesture :selection-preview]))
        finished (editor/pointer-up dragged [40 20] {:alt true :shift true})]
    (is (= 6 (count (:nodes (editor/document dragged)))))
    (is (= (:nodes source) (select-keys (:nodes (editor/document dragged)) (keys (:nodes source)))))
    (is (= (set (map #(v/translate (:pos %) [40 0]) (vals (:nodes source)))) (set (map :pos (vals (:nodes copy))))))
    (is (empty? (get-in dragged [:history :past])))
    (is (= source (editor/document (editor/cancel dragged))))
    (is (= selected (:selection (editor/cancel dragged))))
    (is (= 1 (count (get-in finished [:history :past]))))
    (is (= source (editor/document (editor/undo finished))))
    (is (= 6 (count (:nodes (cdxml/read (cdxml/write (editor/document finished)))))))
    (let [clicked (-> initial (editor/pointer-down [0 0] {:alt true}) (editor/pointer-up [0 0] {:alt true}))]
      (is (= source (editor/document clicked)))
      (is (= selected (:selection clicked)))
      (is (empty? (get-in clicked [:history :past]))))))

(deftest rotation-grip-previews-its-snapped-pose-and-commits-once
  (let [drawing (-> area-document
                    (assoc-in [:objects 7] {:kind :text :text "Unaffected" :pos [150 50]})
                    (m/connect 1 2)
                    (m/connect 2 4)
                    (m/connect 4 3)
                    (m/connect 3 1))
        picked (disj (m/all-items drawing) [:objects 7])
        before (assoc (editor/create drawing) :selection picked)
        {:keys [center handles]} (editor/selection-frame before)
        grip (:point (peek handles))
        start (v/translate grip [0.8 0])
        turn #(v/translate start (v/displacement grip (v/transform-with-origin (fn [p] (v/rotate-degrees p %)) grip center)))
        aim (turn 31)
        held (editor/pointer-down before start {})
        snapped (editor/pointer-move held aim {})
        same-snap (editor/pointer-move snapped (turn 34) {})
        coarse (editor/pointer-move snapped aim {:shift true})
        free (editor/pointer-move snapped aim {:alt true})
        placed (editor/pointer-up free aim {:shift true})
        expected (arrange/rotate drawing picked 45 center)]
    (is (= :transform (get-in held [:gesture :mode])))
    (is (= "Rotation 30°" (editor/transform-status snapped)))
    (is (identical? (editor/document snapped) (editor/document same-snap)))
    (is (= "Rotation 45°" (editor/transform-status coarse)))
    (is (= "Rotation 31°" (editor/transform-status free)))
    (is (= drawing (get-in coarse [:history :present]) (editor/document (editor/cancel coarse))))
    (is (= picked (:selection snapped) (:selection (editor/cancel snapped))))
    (is (= expected (editor/document coarse) (editor/document placed)))
    (is (= (get-in drawing [:objects 7]) (get-in (editor/document placed) [:objects 7])))
    (is (not= (:corners (editor/selection-frame before)) (:corners (editor/selection-frame coarse))))
    (is (= 1 (count (get-in placed [:history :past]))))
    (is (= drawing (editor/document (editor/undo placed))))
    (is (= expected (editor/document (editor/redo (editor/undo placed)))))
    (is (= drawing (editor/document (editor/pointer-up held start {}))))))

(deftest corner-grips-scale-uniformly-around-opposite-corner-or-centre
  (let [picked (m/all-items ethanol)
        before (assoc (editor/create ethanol) :selection picked)
        {:keys [center handles]} (editor/selection-frame before)
        {:keys [point opposite]} (handles 2)
        aim (fn [pivot] (v/transform-with-origin #(v/scale % 1.26) point pivot))
        held (editor/pointer-down before point {})
        free (editor/pointer-move held (aim opposite) {})
        corner (editor/pointer-move held (aim opposite) {:shift true})
        central (editor/pointer-move held (aim center) {:alt true :shift true})
        through (editor/pointer-move held (v/translate opposite (v/displacement point opposite)) {})
        placed (editor/pointer-up central (aim center) {:alt true :shift true})]
    (is (= "Scale 126%" (editor/transform-status free)))
    (is (= "Scale 130%" (editor/transform-status corner) (editor/transform-status central)))
    (is (= opposite (first (:corners (editor/selection-frame corner)))))
    (is (= (arrange/scale ethanol picked 1.3 opposite) (editor/document corner)))
    (is (= (arrange/scale ethanol picked 1.3 center) (editor/document central) (editor/document placed)))
    (is (pos? (get-in through [:gesture :transformation :value])))
    (is (= ethanol (editor/document through)))
    (is (= (:corners (editor/selection-frame before)) (:corners (editor/selection-frame through))))
    (is (= (:style ethanol) (:style (editor/document placed))))))

(deftest a-single-arrow-keeps-its-existing-geometry-handles
  (let [state (assoc (editor/create area-document) :selection #{[:objects 5]})
        active (editor/pointer-down state [40 0] {})]
    (is (nil? (editor/selection-frame state)))
    (is (= :arrow-handle (get-in active [:gesture :mode])))))

(deftest exact-transform-positions-a-group-with-an-undoable-preview
  (let [source (cdxml/read (cdxml/write ethanol))
        artwork (assoc-in source [:objects 50] {:kind :text :text "Ethyl alcohol" :pos [18 24]
                                                 :style {:font-size 12 :color "#21773F"}})
        [grouped _ id] (m/group-items artwork (m/all-items artwork))
        outside {:kind :text :text "Stationary" :pos [70 35]}
        base (assoc-in grouped [:objects 70] outside)
        picked #{[:groups id]}
        state (assoc (editor/create base) :selection picked)
        opened (editor/arrange-selection state :transform nil)
        rotated (editor/document (editor/preview-transform-edit opened :angle "37.5"))
        draft (-> opened
                  (editor/preview-transform-edit :x "123.25")
                  (editor/preview-transform-edit :y "89.5")
                  (editor/preview-transform-edit :angle "37.5")
                  (editor/preview-transform-edit :percent "125"))
        invalid (editor/preview-transform-edit draft :percent "0")
        preview (editor/document draft)
        committed (editor/apply-transform-edit (editor/allow-transform-overlap draft true))
        at [123.25 89.5]
        span (fn [document] (v/displacement (get-in document [:nodes 1 :pos]) (get-in document [:nodes 2 :pos])))]
    (is (empty? (get-in (editor/apply-transform-edit opened) [:history :past])))
    (is (< (v/distance (arrange/placement-center base picked) (arrange/placement-center rotated picked)) 1e-8))
    (is (= base (get-in draft [:history :present]) (editor/document (editor/cancel draft))))
    (is (= base (editor/document invalid)))
    (is (= :percent (get-in invalid [:transform-edit :error-field])))
    (is (= invalid (editor/apply-transform-edit invalid)))
    (is (< (v/distance at (arrange/placement-center preview picked)) 1e-8))
    (is (< (v/distance (v/scale (v/rotate-degrees (span base) 37.5) 1.25) (span preview)) 1e-8))
    (is (= outside (get-in preview [:objects 70])))
    (is (= (get-in base [:objects 50 :style]) (get-in preview [:objects 50 :style])))
    (is (= (:groups base) (:groups preview)))
    (is (= #{50} (get-in draft [:transform-edit :artwork-overlap :objects]))
        "The upright caption moves across the rotated molecule's OH label")
    (is (= draft (editor/apply-transform-edit draft)))
    (is (= [base] (get-in committed [:history :past])))
    (is (= base (editor/document (editor/undo committed))))
    (is (= preview (editor/document (editor/redo (editor/undo committed)))))
    (doseq [reopened [(cdxml/read (cdxml/write preview)) (-> preview chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (< (v/distance at (arrange/placement-center reopened picked)) 0.01))
      (is (< (v/distance (span preview) (span reopened)) 0.001)))))

(deftest exact-transform-checks-the-molecule-even-when-its-first-atom-stays-fixed
  (let [base (-> (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [40 20]}
                                      3 {:pos [20 30]} 4 {:pos [20 50]}})
                 (m/connect 1 2)
                 (m/connect 3 4))
        selection (m/molecular-items base #{1 2})
        options {:at [20 30] :angle -90}
        {:keys [document molecule-overlap] :as layout} (arrange/transform-layout base selection options)]
    (is (< (v/distance [20 20] (get-in document [:nodes 1 :pos])) 1e-8))
    (is (< (v/distance [20 40] (get-in document [:nodes 2 :pos])) 1e-8))
    (is (= #{#{1 2}} (:moved molecule-overlap)))
    (is (= #{#{1 2} #{3 4}} (:molecules molecule-overlap)))
    (is (= :molecule-overlap (:feature (ex-data (arrange/layout-error layout)))))
    (is (thrown-with-msg? js/Error #"overlap another molecule" (arrange/transform base selection options)))
    (is (= document (arrange/transform base selection (assoc options :allow-overlap? true))))
    (is (some? (arrange/transform document selection {:at [20 29]})))))

(deftest a-skewed-shape-resizes-along-its-original-axes
  (let [item [:objects 99]
        oval {:kind :shape :shape :oval :center [55 70] :major [73 78] :minor [60 83]
              :filled? true :style {:color "#315F58"}}
        document (assoc-in ethanol item oval)
        frame (arrange/selection-frame document #{item} 2)
        {:keys [point anchor opposite] :as grip} (nth (:handles frame) 2)
        delta (v/translate (v/scale [18 8] 0.5) (v/scale [5 13] -0.25))
        transform #(arrange/frame-transform frame grip point (v/translate point %) {})
        {:keys [operation value pivot]} (transform delta)
        after (arrange/resize-shape document item value pivot)
        shape (get-in after item)
        axis #(v/displacement (:center shape) (% shape))
        right (some #(when (= "right" (:id %)) %) (:handles frame))
        side (arrange/frame-transform frame right (:point right) (v/translate (:point right) delta) {})
        widened (get-in (arrange/resize-shape document item (:value side) (:pivot side)) item)
        past-opposite (v/scale (v/displacement anchor opposite) 2)]
    (is (= :resize-shape operation))
    (is (close? 1.25 (first value)))
    (is (close? 0.875 (second value)))
    (is (close? 0 (v/distance opposite (nth (shapes/corners shape) 2))))
    (is (close? 0 (v/distance [22.5 10] (axis :major))))
    (is (close? 0 (v/distance [4.375 11.375] (axis :minor))))
    (is (close? 1.25 (first (:value side))))
    (is (= 1 (second (:value side))))
    (is (close? 0 (v/distance [5 13] (v/displacement (:center widened) (:minor widened)))))
    (is (every? #(< 0 % 1) (:value (transform past-opposite))))
    (is (= (:nodes document) (:nodes after)))
    (is (= (select-keys oval [:filled? :style]) (select-keys shape [:filled? :style])))))

(deftest a-caption-turns-around-the-centre-of-its-ink
  (let [id 50
        item [:objects id]
        caption {:kind :text :pos [80 48] :rotation 30 :text "H2O"
                 :text-anchor "end" :runs [{:text "H"} {:text "2" :face 32} {:text "O"}]}
        document (assoc-in ethanol item caption)
        selection #{item}
        {pivot :center :keys [handles corners]} (arrange/selection-frame document selection 2.5)
        rotated (arrange/rotate document selection 40 pivot)
        frame (arrange/selection-frame rotated selection 2.5)
        rotation (fn [doc] (get-in doc (conj item :rotation)))
        turn #(v/transform-with-origin (fn [point] (v/rotate-degrees point 40)) % pivot)
        grouped (arrange/rotate document (m/all-items document) 40 pivot)
        placed (arrange/transform document selection {:at [40 100] :angle 30})]
    (is (= [:scale :scale :scale :scale :wrap :rotate] (mapv :operation handles)))
    (is (< (v/distance pivot (:center frame)) 1e-9))
    (is (every? #(< % 1e-9) (map v/distance (:corners frame) (map turn corners))))
    (is (= -10 (rotation rotated)))
    (is (= 30 (rotation grouped)))
    (is (nil? (rotation placed)))
    (is (< (v/distance [40 100] (arrange/placement-center placed selection)) 1e-9))
    (is (= (:runs caption) (get-in rotated (conj item :runs)) (get-in placed (conj item :runs))))
    (is (= (:nodes document) (:nodes rotated)))))

(deftest a-caption-scales-its-mixed-type-around-the-chosen-ink-corner
  (let [id 50
        caption {:kind :text :pos [60 40] :rotation 35 :text "H2O\nYield"
                 :style {:font-size 12 :line-height 1.4}
                 :text-anchor "middle"
                 :runs [{:text "H"} {:text "2" :face 32 :size 9} {:text "O\n"} {:text "Yield" :face 1 :size 10}]}
        document (assoc-in ethanol [:objects id] caption)
        selection #{[:objects id]}
        {:keys [center handles] :as frame} (arrange/selection-frame document selection 2.5)
        {:keys [point anchor opposite] :as grip} (handles 2)
        motion (v/scale (v/displacement opposite anchor) 0.5)
        transformation (fn [modifiers] (arrange/frame-transform frame grip point (v/translate point motion) modifiers))
        resized (arrange/scale document selection 1.5 opposite)
        object (get-in resized [:objects id])
        scaled-type (dissoc object :pos)
        rescaled-figure (arrange/scale document (m/all-items document) 1.5 nil)
        corners (drawing/caption-corners document caption)
        moved (drawing/caption-corners resized object)
        expected (map #(v/transform-with-origin (fn [p] (v/scale p 1.5)) % opposite) corners)]
    (is (= {:pivot opposite :operation :scale :value 1.5} (transformation {})))
    (is (= center (:pivot (transformation {:alt true}))))
    (is (close? 2 (:value (transformation {:alt true}))))
    (is (every? #(< % 1e-8) (map v/distance moved expected)))
    (is (= 18 (get-in object [:style :font-size])))
    (is (= [nil 13.5 nil 15] (mapv :size (:runs object))))
    (is (= [nil 32 nil 1] (mapv :face (:runs object))))
    (is (= 35 (:rotation object)))
    (is (= scaled-type (dissoc (get-in (arrange/transform document selection {:factor 1.5}) [:objects id]) :pos)))
    (is (= (dissoc caption :pos) (dissoc (get-in rescaled-figure [:objects id]) :pos)))
    (is (= (:nodes document) (:nodes resized)))))

(deftest caption-wrap-follows-the-baseline-and-keeps-original-typography
  (doseq [[anchor direction factor] [["start" 1 1] ["middle" 1 2] ["end" -1 1]]
          width [nil 120]]
    (let [item [:objects 50]
          selection #{item}
          runs [{:text "Keep " :size 10} {:text "the heading" :size 14 :face 1}
                {:text "\nand H"} {:text "2" :face 32} {:text "O."}]
          caption (cond-> {:kind :text :pos [100 60] :rotation 37 :runs runs :text-anchor anchor}
                    width (assoc :wrap-width width :wrap-breaks [5]))
          document (assoc-in ethanol item caption)
          frame (arrange/selection-frame document selection 2.5)
          {:keys [point] measured :width :as grip} (first (filter #(= :wrap (:operation %)) (:handles frame)))
          across (v/rotate-degrees [direction 0] -37)
          down (v/rotate-degrees [0 12] -37)
          moved (v/translate point (v/translate (v/scale across (/ (- 42 measured) factor)) down))
          new-width (:value (arrange/frame-transform frame grip point moved {}))
          no-motion (:value (arrange/frame-transform frame grip point (v/translate point down) {}))
          result (arrange/wrap-caption document selection new-width)]
      (is (= 42 new-width))
      (is (= width no-motion))
      (is (identical? document (arrange/wrap-caption document selection no-motion)))
      (is (= (assoc (dissoc caption :wrap-breaks) :wrap-width 42) (get-in result item)))
      (is (= (:nodes document) (:nodes result)))
      (is (= (:bonds document) (:bonds result))))))

(deftest native-caption-resizing-retains-its-style-and-stationary-chemistry
  (let [initial (cdxml/read (fs/readFileSync "test/fixtures/transfer/resized-caption.cdxml" "utf8"))
        native (-> (fs/readFileSync "test/fixtures/native/resized-caption.cdx") cdx/read chemdraw/read)
        id (ffirst (:objects initial))
        scaled (arrange/scale initial #{[:objects id]} 1.5 nil)
        caption #(first (vals (:objects %)))
        runs #(mapv (juxt :text :face :size) (:runs (caption %)))
        coordinates #(sort (map :pos (vals (:nodes %))))]
    (is (= [15 15 15] (mapv :size (:runs (caption initial)))))
    (is (= [["Yield in H" 0 22.5] ["2" 32 22.5] ["O" 0 22.5]] (runs scaled) (runs native)))
    (is (= 30 (:rotation (caption initial)) (:rotation (caption scaled)) (:rotation (caption native))))
    (is (= (coordinates initial) (coordinates native)))
    (is (= 6 (count (:bonds initial)) (count (:bonds native))))))

(deftest direct-caption-rotation-agrees-with-the-native-save
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/rotated-yield.cdxml" "utf8"))
        native (-> (fs/readFileSync "test/fixtures/native/rotated-yield.cdx") cdx/read chemdraw/read)
        id (ffirst (:objects input))
        rotated (arrange/rotate input #{[:objects id]} -15 nil)
        caption #(first (vals (:objects %)))
        runs #(mapv (juxt :text :face :size) (:runs (caption %)))
        coordinates #(sort (map :pos (vals (:nodes %))))
        native-caption (caption native)]
    (is (= 45 (:rotation (caption input))))
    (is (= 60 (:rotation (caption rotated)) (:rotation native-caption)))
    (is (= "Yield in H2O" (:text native-caption)))
    (is (= [["Yield in H" 0 10] ["2" 32 10] ["O" 0 10]] (runs rotated) (runs native)))
    (is (= (coordinates input) (coordinates native)))
    (is (< (v/distance (:pos (caption rotated)) (:pos native-caption)) 0.3))))

(deftest rotating-imported-labels-and-captions-keeps-the-ink-upright
  (let [source (cdxml/read (cdxml/write ethanol))
        caption 50
        document (assoc-in source [:objects caption] {:kind :text :text "Ethyl alcohol" :pos [15 23]
                                                       :style {:font-size 12 :color "#21773F"}})
        picked (m/all-items document)
        pivot [31 18]
        turned (arrange/rotate document picked 180 pivot)
        enlarged (arrange/scale document picked 1.5 pivot)
        reopened (cdxml/read (cdxml/write turned))
        atom-text #(apply str (map :text (:runs (drawing/label-layout % 3))))
        ink #(arrange/center (selection/object-box % caption))
        expected-centre (v/transform-with-origin #(v/rotate-degrees % 180) (ink document) pivot)]
    (is (= "OH" (atom-text source)))
    (is (= "HO" (atom-text turned) (atom-text reopened)))
    (is (= (get-in document [:nodes 3 :label-runs]) (get-in turned [:nodes 3 :label-runs])))
    (is (< (v/distance expected-centre (ink turned)) 1e-10))
    (is (< (v/distance (v/transform-with-origin #(v/scale % 1.5) (ink document) pivot) (ink enlarged)) 1e-10))
    (is (= (get-in document [:objects caption :style]) (get-in turned [:objects caption :style])
           (get-in enlarged [:objects caption :style])))))

(deftest regenerating-cached-label-geometry-registers-the-output-font
  (let [input (str "<CDXML BondLength='30' LabelFont='3' LabelSize='10'><page id='10'><fragment id='5'>"
                   "<n id='1' p='60 70'/><n id='2' p='90 70' Element='8' NumHydrogens='1'>"
                   "<t id='4' p='86.11 73.68' LabelAlignment='Left'><s font='3' size='10' face='96'>OH</s></t></n>"
                   "<b id='3' B='1' E='2'/></fragment></page></CDXML>")
        tree (-> (cdxml/read input) chemdraw/write
                 (assoc-in [:properties 0x100] (cdx-text/write-fonts {3 {:name "Helvetica" :charset 10000}})))
        legacy (-> tree cdx/write cdx/read chemdraw/read)
        enlarged (arrange/transform legacy (m/all-items legacy) {:factor 1.125})
        runs (fn [doc] (select-keys (first (:runs (drawing/label-layout doc 2))) [:font :size :text]))]
    (is (= 10000 (:charset (get (chemdraw/font-table tree) 3))))
    (is (some? (get-in legacy [:nodes 2 :label-pos])))
    (is (nil? (get-in enlarged [:nodes 2 :label-pos])))
    (doseq [restored [(cdxml/read (cdxml/write enlarged)) (-> enlarged chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (= (runs legacy) (runs restored))))))

(deftest fragment-alignment-keeps-bond-geometry-rigid
  (let [[document _] (m/append-document ethanol ethanol [80 35])
        selected (m/all-items document)
        aligned (arrange/align document selected :left)
        parts (arrange/units document selected)
        first-box (arrange/bounds aligned (first parts)) second-box (arrange/bounds aligned (second parts))]
    (is (close? (first first-box) (first second-box)))
    (doseq [[id bond] (:bonds document) :let [[a b] (m/ends bond)]]
      (is (= (v/displacement (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos]))
             (v/displacement (get-in aligned [:nodes a :pos]) (get-in aligned [:nodes b :pos])))))
    (is (= (:style document) (:style aligned))))
  (let [state (assoc (editor/create ethanol) :selection (m/all-items ethanol))
        unchanged (editor/arrange-selection state :align :left)]
    (is (= ethanol (editor/document unchanged)))
    (is (empty? (get-in unchanged [:history :past])))))

(deftest orienting-a-bond-rotates-complete-grouped-molecules
  (let [document (assoc m/blank
                        :nodes {1 {:pos [0 0]} 2 {:pos [10 10]} 3 {:pos [18 12]}
                                4 {:pos [40 0]} 5 {:pos [50 0]} 6 {:pos [110 0]} 7 {:pos [100 2]}}
                        :bonds {8 {:ends [1 2] :nodes #{1 2}} 9 {:nodes #{2 3}}
                                10 {:nodes #{4 5}} 11 {:ends [6 7] :nodes #{6 7}}}
                        :groups {12 #{[:nodes 3] [:nodes 4] [:objects 13]}}
                        :objects {13 {:kind :text :text "A" :pos [67 12]}})
        {:keys [selection] oriented :document} (arrange/bond-alignment document 8 :parallel 11)
        position #(get-in %1 [:nodes %2 :pos])
        [dx dy] (v/displacement (position oriented 1) (position oriented 2))
        [ex ey] (v/displacement (position document 6) (position document 7))]
    (is (= #{1 2 3 4 5} (m/selection-nodes document selection)))
    (is (= [5 5] (v/scale (v/translate (position oriented 1) (position oriented 2)) 0.5)))
    (is (close? (* dx ey) (* dy ex)))
    (is (pos? dx) "The shortest turn keeps the bond facing right")
    (is (= (mapv (partial position document) [6 7]) (mapv (partial position oriented) [6 7])))
    (is (close? 10 (v/distance (position oriented 4) (position oriented 5))))
    (is (not= (get-in document [:objects 13 :pos]) (get-in oriented [:objects 13 :pos])))
    (is (thrown-with-msg? js/Error #"stationary" (arrange/bond-alignment document 8 :parallel 10)))))

(deftest exact-bond-orientation-uses-the-shorter-turn-and-checks-new-paint
  (let [document (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [26 0]}
                                        3 {:pos [18 -6.5]} 4 {:pos [30 -6.5]}}
                                :bonds {5 {:ends [1 2] :nodes #{1 2}} 6 {:ends [3 4] :nodes #{3 4}}})
        preview (arrange/bond-alignment document 5 :angle -150)
        error (arrange/layout-error preview)
        permitted (arrange/align-bond document 5 :angle 30 {:allow-overlap? true})
        [a b] (mapv #(get-in permitted [:nodes % :pos]) [1 2])]
    (is (= :molecule-overlap (:feature (ex-data error))))
    (is (thrown-with-msg? js/Error #"would overlap" (arrange/align-bond document 5 :angle 30)))
    (is (= permitted (:document preview)))
    (is (close? 30 (v/angle (v/displacement a b))))
    (is (close? 26 (v/distance a b)))
    (is (= [13 0] (v/scale (v/translate a b) 0.5)))
    (is (= (select-keys (:nodes document) [3 4]) (select-keys (:nodes permitted) [3 4])))))

(deftest matching-a-bond-length-scales-the-group-and-keeps-double-stroke-spacing
  (let [document (assoc m/blank
                        :nodes {1 {:pos [0 0]} 2 {:pos [6 8]} 3 {:pos [38 0]} 4 {:pos [48 0]}
                                5 {:pos [90 10]} 6 {:pos [102 26]}}
                        :bonds {7 {:ends [1 2] :nodes #{1 2} :order 2}
                                8 {:ends [3 4] :nodes #{3 4}}
                                9 {:ends [5 6] :nodes #{5 6}}}
                        :groups {10 #{[:nodes 2] [:bonds 8] [:objects 11]}}
                        :objects {11 {:kind :text :pos [45 18] :text "Fragment" :style {:font-size 12}}})
        {:keys [selection lengths] fitted :document} (arrange/bond-alignment document 7 :length 9)
        position #(get-in %1 [:nodes %2 :pos])
        before-style (drawing/style document (get-in document [:bonds 7]))
        after-style (drawing/style fitted (get-in fitted [:bonds 7]))]
    (is (= [10 20] lengths))
    (is (= #{1 2 3 4} (m/selection-nodes document selection)))
    (is (= [[-3 -4] [9 12]] (mapv (partial position fitted) [1 2])))
    (is (= [[73 -4] [93 -4]] (mapv (partial position fitted) [3 4])))
    (is (= (mapv (partial position document) [5 6]) (mapv (partial position fitted) [5 6])))
    (is (close? (* 10 (:bond-spacing before-style)) (* 20 (:bond-spacing after-style))))
    (is (= (:line-width before-style) (:line-width after-style)))
    (is (= {:font-size 12} (get-in fitted [:objects 11 :style])))
    (is (thrown-with-msg? js/Error #"stationary" (arrange/bond-alignment document 7 :length 8)))))

(deftest orienting-to-a-linked-reagent-keeps-its-reference-bond-fixed
  (let [document (assoc m/blank
                        :nodes {1 {:pos [10 54]} 2 {:pos [17 71]}
                                3 {:pos [190 50]} 4 {:pos [205 48]}
                                5 {:pos [91 27]} 6 {:pos [115 20]}}
                        :bonds {7 {:nodes #{1 2}} 8 {:nodes #{3 4}} 9 {:nodes #{5 6}}}
                        :objects {10 {:kind :arrow :from [35 61] :to [175 50]}}
                        :schemes {11 [{:id 12 :arrows [10] :follow-participants? true
                                       :reactants [[1 2]] :products [[3 4]] :above [{:atoms [5 6]}]}]})
        result (:document (arrange/bond-alignment document 7 :parallel 9))
        state (-> (editor/create document) (editor/begin-bond-alignment 7)
                  (editor/set-alignment-mode :parallel)
                  (editor/pointer-move [103 23.5] {}))
        posed (editor/document (editor/place-alignment state))]
    (is (= (select-keys (:nodes document) [3 4 5 6]) (select-keys (:nodes result) [3 4 5 6])))
    (is (not= (get-in document [:objects 10 :from]) (get-in result [:objects 10 :from])))
    (is (= (:nodes result) (:nodes posed)))
    (is (= (get-in document [:schemes 11 0 :above]) (get-in posed [:schemes 11 0 :above])))))

(deftest native-saves-preserve-the-oriented-reactant-and-its-stationary-product
  (let [read-xml #(cdxml/read (fs/readFileSync % "utf8"))
        before (read-xml "test/fixtures/transfer/orient-reactant-before.cdxml")
        browser (read-xml "test/fixtures/transfer/oriented-reactant.cdxml")
        native (read-xml "test/fixtures/native/oriented-reactant-rotate.cdxml")
        xml (read-xml "test/fixtures/native/oriented-reactant.cdxml")
        binary (-> (fs/readFileSync "test/fixtures/native/oriented-reactant.cdx") cdx/read chemdraw/read)
        headless (:document (arrange/bond-alignment before 10 :parallel 20))
        moving (m/component before 4)
        all (keys (:nodes before))
        stationary (remove moving all)
        pos #(get-in %1 [:nodes %2 :pos])
        pivot #(v/scale (v/translate (pos % 4) (pos % 5)) 0.5)
        error (fn [expected actual atoms shift]
                (apply max (map #(v/distance (v/translate (pos expected %) shift) (pos actual %)) atoms)))]
    (is (zero? (error before browser stationary [0 0])))
    (is (< (v/distance (pivot before) (pivot browser)) 0.00002))
    (is (< (error browser headless all [0 0]) 0.00002))
    (is (> (v/distance (pivot before) (pivot native)) 20))
    (is (< (error browser native moving (v/displacement (pos browser 4) (pos native 4))) 0.01))
    (doseq [document [xml binary]]
      (is (< (error browser document all (v/displacement (pos browser 4) (pos document 4))) 0.012))
      (is (= 12 (count (:bonds document))))
      (is (= 1 (count (filter m/wedged-atom (vals (:bonds document))))))
      (is (= 1 (count (mapcat val (:schemes document))))))))

(deftest alignment-snapping-honours-axes-and-a-screen-sized-distance
  (let [geometry {:box [0 0 40 20] :fixed [[100 40 160 70]]}
        both (arrange/alignment-snap geometry [108 43] [0 1] 3)
        horizontal (arrange/alignment-snap geometry [108 43] [0] 3)]
    (is (= [110 45] (:delta both)))
    (is (= [{:axis 0 :ends [[130 40] [130 70]]}
            {:axis 1 :ends [[100 55] [160 55]]}] (:guides both)))
    (is (= [110 43] (:delta horizontal)))
    (is (= [0] (mapv :axis (:guides horizontal))))
    (is (= {:delta [108 43] :guides []}
           (arrange/alignment-snap geometry [108 43] [0 1] 1)))))

(deftest a-guided-drag-can-insert-or-extend-equal-gaps-on-either-axis
  (doseq [[axis index orient] [[:x 0 identity] [:y 1 (comp vec reverse)]]
          [points probe] [[[[0 0] [20 20] [80 3] [115 16]] [24 -56]]
                          [[[0 0] [20 20] [40 3] [75 16]] [78 -56]]
                          [[[0 0] [20 20] [40 3] [75 16]] [-48 -56]]]]
    (let [[a b c d] (mapv orient points)
          document (assoc m/blank :objects {1 (shapes/from-corners :rectangle a b)
                                             2 (shapes/from-corners :rectangle c d)
                                             3 (shapes/from-corners :rectangle (orient [20 60]) (orient [30 75]))})
          selection #{[:objects 3]}
          geometry (arrange/alignment-geometry document selection)
          {:keys [spacing] result :document} (arrange/guided-translation document selection geometry (orient probe) [index] 4)
          lengths (map (fn [[from to]] (v/distance from to)) (:guides spacing))]
      (is (= axis (:axis spacing)))
      (is (and (= 2 (count lengths)) (every? pos? lengths) (apply close? lengths)))
      (is (= (select-keys (:objects document) [1 2]) (select-keys (:objects result) [1 2])))
      (is (nil? (:spacing (arrange/guided-translation document selection geometry (orient probe) [(- 1 index)] 4)))))))

(deftest a-spacing-snap-needs-two-clear-neighbours-on-one-lane
  (let [box #(apply shapes/from-corners :rectangle %)
        selection #{[:objects 3]}]
    (doseq [[other probe] [[[[80 42] [115 63]] [24 -56]]
                          [[[26 3] [46 16]] [-2 -56]]]]
      (let [document (assoc m/blank :objects {1 (box [[0 0] [20 20]])
                                             2 (box other)
                                             3 (box [[20 60] [30 75]])})
            result (arrange/guided-translation document selection (arrange/alignment-geometry document selection)
                                               probe [0] 4)]
        (is (nil? (:spacing result)))))))

(deftest a-spacing-snap-rejects-a-reference-arrow-that-would-move
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/shifted-route.cdxml" "utf8"))
        [scheme [step]] (first (:schemes source))
        selection (m/molecular-items source (set (first (:products step))))
        arrow #{[:objects (first (:arrows step))]}
        edge (nth (arrange/bounds source (reaction-geometry/with-conditions source arrow)) 2)
        [l t r b] (arrange/bounds source selection)
        next-left (+ r 12 (- (+ l 12) edge))
        id (m/next-id source)
        document (assoc-in source [:objects id] (shapes/from-corners :rectangle [next-left t] [(+ next-left 32) b]))
        detached (assoc-in document [:schemes scheme 0 :follow-participants?] false)
        drag #(arrange/guided-translation % selection (arrange/alignment-geometry % selection) [14 0] [0] 4)
        independent (drag detached)
        following (drag document)]
    (is (= :x (get-in independent [:spacing :axis])))
    (is (nil? (:spacing following)))
    (is (= (:document (arrange/translation document selection [14 0])) (:document following)))
    (is (not= (get-in document (first arrow)) (get-in (:document following) (first arrow))))))

(deftest a-guided-caption-drag-previews-and-commits-once
  (let [caption {:kind :text :text "Ethyl alcohol" :pos [50 110] :text-anchor "middle"}
        document (assoc m/blank :objects {1 caption 2 (assoc caption :pos [130 50])})
        initial (editor/create document)
        held (editor/pointer-down initial [50 107] {})
        aim [129 118]
        free (editor/pointer-move held aim {})
        snapped (editor/pointer-move free aim {:align true})
        locked (editor/pointer-move snapped aim {:align true :shift true})
        committed (editor/pointer-up snapped aim {:align true})
        left #(get-in (editor/document %) [:objects 1 :pos])]
    (is (= [129 121] (left free)))
    (is (= [130 121] (left snapped) (left committed)))
    (is (= [130 110] (left locked)))
    (is (= [0] (mapv :axis (get-in snapped [:gesture :guides]))))
    (is (nil? (get-in committed [:gesture :guides])))
    (is (= document (get-in snapped [:history :present]) (editor/document (editor/cancel snapped))))
    (is (= 1 (count (get-in committed [:history :past]))))
    (is (= document (editor/document (editor/undo committed))))
    (is (= (editor/document committed) (editor/document (editor/redo (editor/undo committed)))))))

(deftest guided-duplicate-keeps-the-source-and-can-use-it-as-a-reference
  (let [caption {:kind :text :text "One caption" :pos [50 50] :text-anchor "middle"}
        document (assoc-in m/blank [:objects 1] caption)
        held (editor/pointer-down (editor/create document) [50 47] {:alt true})
        moved (editor/pointer-move held [51 107] {:alt true :align true})
        result (editor/document (editor/pointer-up moved [51 107] {:alt true :align true}))]
    (is (= [0] (mapv :axis (get-in moved [:gesture :guides]))))
    (is (= caption (get-in result [:objects 1])))
    (is (= [50 110] (get-in result [:objects 2 :pos])))
    (is (= document (editor/document (editor/cancel moved))))))

(deftest alignment-uses-complete-molecules-and-preserves-a-stationary-reference
  (let [caption {:kind :text :text "Ethanol" :pos [64 54] :text-anchor "middle"}
        document (assoc-in ethanol [:objects 9] caption)
        reference #{[:nodes 2]}
        selection #{[:objects 9]}
        aligned (arrange/align document selection :center reference)
        reference-bounds (drawing/bounds-with-bond-ink document (keys (:nodes ethanol)) [] (keys (:bonds ethanol)) nil)]
    (is (nil? (arrange/alignment-geometry document #{[:nodes 1] [:nodes 2]})))
    (is (= [reference-bounds] (:fixed (arrange/alignment-geometry document selection))))
    (is (close? (first (arrange/center reference-bounds))
                (first (arrange/center (arrange/bounds aligned selection)))))
    (is (= (:nodes document) (:nodes aligned)))
    (is (= (:bonds document) (:bonds aligned)))
    (is (= 54 (get-in aligned [:objects 9 :pos 1])))
    (is (thrown-with-msg? js/Error #"stationary" (arrange/align document selection :center selection)))))

(deftest a-partially-grouped-import-aligns-as-one-rigid-molecule
  (let [document (assoc m/blank
                        :nodes {1 {:pos [20 30]} 2 {:pos [30 39]} 3 {:pos [45 39]} 4 {:pos [60 30]}}
                        :bonds {5 {:nodes #{1 2}} 6 {:nodes #{2 3}} 7 {:nodes #{3 4}}}
                        :objects {8 {:kind :text :text "A" :pos [20 16]}
                                  9 {:kind :text :text "B" :pos [60 16]}
                                  10 (shapes/from-corners :rectangle [140 75] [160 85])}
                        :groups {11 #{[:nodes 1] [:objects 8]} 12 #{[:nodes 4] [:objects 9]}})
        {aligned :document selection :selection} (arrange/alignment document #{[:objects 8]} :left #{[:objects 10]})
        offset (v/displacement (get-in document [:nodes 1 :pos]) (get-in aligned [:nodes 1 :pos]))]
    (is (= (disj (m/all-items document) [:objects 10]) selection))
    (is (pos? (first offset)))
    (is (= (:groups document) (:groups aligned)))
    (is (= (:bonds document) (:bonds aligned)))
    (is (= (get-in document [:objects 10]) (get-in aligned [:objects 10])))
    (doseq [id (keys (:nodes document))]
      (is (< (v/distance (v/translate (get-in document [:nodes id :pos]) offset)
                         (get-in aligned [:nodes id :pos])) 1e-8)))
    (doseq [id [8 9]]
      (is (< (v/distance (v/translate (get-in document [:objects id :pos]) offset)
                         (get-in aligned [:objects id :pos])) 1e-8)))
    (is (thrown-with-msg? js/Error #"stationary"
          (arrange/alignment document #{[:objects 8]} :left #{[:objects 9]})))))

(deftest alignment-requires-the-chosen-reference-to-stay-fixed
  (let [document (assoc-in ethanol [:objects 9]
                           {:kind :arrow :from [40 10] :to [90 15]
                            :anchors {:from {:item [:nodes 3]}}})]
    (is (thrown-with-msg? js/Error #"stays fixed"
          (arrange/align document (m/all-items ethanol) :left #{[:objects 9]})))))

(deftest alignment-checks-new-molecular-ink-contacts
  (let [base (-> (assoc m/blank :nodes {1 {:pos [10 20]} 2 {:pos [25 20]}
                                       3 {:pos [58 20]} 4 {:pos [73 20]}})
                 (m/connect 1 2) (m/connect 3 4))
        moving #{[:nodes 1]} fixed #{[:nodes 3]}
        preview (arrange/alignment base moving :center fixed)
        collision {:moved #{#{1 2}} :molecules #{#{1 2} #{3 4}} :message "The alignment would overlap another molecule"}
        placed (:document preview)
        pre-overlap (assoc-in placed [:objects 9] {:kind :text :text "X" :pos [68 70] :text-anchor "middle"})
        label-only (assoc m/blank :nodes {1 {:pos [10 20] :elem :O} 2 {:pos [58 20] :elem :N}})
        offset (-> base (update-in [:nodes 3 :pos 1] + 8) (update-in [:nodes 4 :pos 1] + 8))]
    (is (= collision (:molecule-overlap preview)))
    (is (= :molecule-overlap (:feature (ex-data (arrange/layout-error preview)))))
    (is (= #{#{1 2} #{3 4}} (:molecules (:molecule-overlap (arrange/alignment base (m/all-items base) :center nil)))))
    (is (= (:bonds base) (:bonds placed)))
    (is (= (get-in placed [:nodes 1 :pos]) (get-in placed [:nodes 3 :pos])))
    (is (thrown-with-msg? js/Error #"overlap another molecule" (arrange/align base moving :center fixed)))
    (is (thrown-with-msg? js/Error #"overlap another molecule" (arrange/align-atom base 1 :x 3)))
    (is (= placed (arrange/align base moving :center fixed {:allow-overlap? true})))
    (is (nil? (:molecule-overlap (arrange/alignment pre-overlap moving :center #{[:objects 9]}))))
    (is (nil? (:molecule-overlap (arrange/alignment offset moving :center fixed))))
    (is (nil? (:molecule-overlap (arrange/alignment (assoc-in base [:bonds 6 :hidden?] true) moving :center fixed))))
    (is (thrown-with-msg? js/Error #"overlap another molecule" (arrange/align-atom label-only 1 :x 2)))))

(deftest aligning-foreground-artwork-checks-stationary-formulas
  (async done
    (-> (formula/typeset "E=mc^2" 10)
        (.then (fn [typeset]
                 (let [panel (shapes/from-corners :rectangle [0 64] [80 96])
                       equation (formula/placed typeset [120 80] nil)
                       caption {:kind :text :text "Reference" :pos [120 140] :text-anchor "middle"}
                       base (assoc m/blank :objects {1 (assoc panel :filled? true) 2 equation 3 caption})
                       moving #{[:objects 1]} fixed #{[:objects 3]}
                       preview (arrange/alignment base moving :center fixed)
                       proposed (:document preview)
                       message "The layout would overlap a caption or formula"]
                   (is (= {:objects #{1 2} :moved-objects #{1} :message message} (:artwork-overlap preview)))
                   (is (= :artwork-overlap (:feature (ex-data (arrange/layout-error preview)))))
                   (is (= equation (get-in proposed [:objects 2])))
                   (is (= proposed (arrange/align base moving :center fixed {:allow-overlap? true})))
                   (is (nil? (arrange/layout-error (arrange/alignment (assoc-in base [:objects 1] panel)
                                                                     moving :center fixed))))
                   (is (nil? (arrange/layout-error (arrange/alignment (assoc-in base [:objects 1 :layer] -1)
                                                                     moving :center fixed))))
                   (is (nil? (arrange/layout-error (arrange/alignment (update-in proposed [:objects 3 :pos 0] + 3)
                                                                     moving :center fixed)))))
                 (done)))
        (.catch (fn [error] (is false (ex-message error)) (done))))))

(deftest distribution-allows-touching-edges-and-reports-overlapping-strokes
  (let [base (-> (assoc m/blank :nodes {1 {:pos [10 12]} 2 {:pos [10 28]}
                                       3 {:pos [51 12]} 4 {:pos [51 28]}
                                       5 {:pos [81 12]} 6 {:pos [81 28]}})
                 (m/connect 1 2) (m/connect 3 4) (m/connect 5 6))
        selected #{[:nodes 1] [:nodes 3]}
        width (:line-width (drawing/style base {}))
        gap (- 81 10 width)
        touching (arrange/distribution base selected :x 0 :start)
        blocked (arrange/distribution base selected :x gap :start)
        allowed (arrange/distribute base selected :x gap :start {:allow-overlap? true})]
    (is (nil? (:molecule-overlap touching)))
    (is (close? (+ 10 width) (get-in touching [:document :nodes 3 :pos 0])))
    (is (= :molecule-overlap (:feature (ex-data (arrange/layout-error blocked)))))
    (is (= {:moved #{#{3 4}} :molecules #{#{3 4} #{5 6}} :message "Spacing would overlap another molecule"}
           (:molecule-overlap blocked)))
    (is (thrown-with-msg? js/Error #"Spacing would overlap" (arrange/distribute base selected :x gap :start)))
    (is (= allowed (:document blocked)))
    (is (close? 81 (get-in allowed [:nodes 3 :pos 0])))
    (is (= (get-in base [:nodes 5]) (get-in allowed [:nodes 5])))))

(deftest arrangement-checks-painted-foreground-artwork-in-both-directions
  (let [base (-> (assoc m/blank :nodes {1 {:pos [10 20]} 2 {:pos [25 20]} 3 {:pos [58 52]}})
                 (m/connect 1 2))
        with-frame #(assoc-in base [:objects 9] (shapes/from-corners :rectangle %1 %2))
        crossing (with-frame [53 14] [68 26])
        open-frame (with-frame [53 14] [81 26])
        behind (assoc-in crossing [:objects 9 :layer] -1)
        depth-ordered (assoc-in crossing [:objects 9 :z-order] 0)
        align #(arrange/atom-alignment % 1 :x 3)
        preview (align crossing)
        placed (arrange/align-atom crossing 1 :x 3 {:allow-overlap? true})
        moving-frame (with-frame [32 15] [43 25])
        align-frame #(arrange/alignment % #{[:objects 9]} :center #{[:nodes 1]})
        artwork-preview (align-frame moving-frame)]
    (is (= :artwork-overlap (:feature (ex-data (arrange/layout-error preview)))))
    (is (= {:moved #{#{1 2}} :molecules #{#{1 2}} :objects #{9} :moved-objects #{}
            :message "The alignment would put a molecule under foreground artwork"}
           (:artwork-overlap preview)))
    (is (thrown-with-msg? js/Error #"under foreground artwork" (arrange/align-atom crossing 1 :x 3)))
    (is (= (:document preview) placed))
    (is (= (get-in crossing [:objects 9]) (get-in placed [:objects 9])))
    (doseq [document [open-frame behind depth-ordered]]
      (is (nil? (:artwork-overlap (align document)))))
    (is (= #{9} (get-in artwork-preview [:artwork-overlap :moved-objects])))
    (is (= #{} (get-in artwork-preview [:artwork-overlap :moved])))
    (is (= (:nodes moving-frame) (:nodes (:document artwork-preview))))
    (is (nil? (:artwork-overlap (align-frame (:document artwork-preview)))))))

(deftest a-moved-copy-preserves-its-authored-overlap-without-hiding-new-contacts
  (let [frame [:objects 9]
        original (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [26 0]}})
                     (m/connect 1 2)
                     (assoc-in frame (shapes/from-corners :rectangle [10 -4] [17 4])))
        [staged items ids] (arrange/duplicate original (m/all-items original) [0 0])
        copied-frame (ids frame)
        preview (fn [delta options]
                  (arrange/translation-placement staged (arrange/translation staged items delta)
                                                 (assoc options :copied-items items)))
        blocked (preview [6 0] {})
        permitted (preview [6 0] {:allow-overlap? true})
        clear (preview [0 15] {})]
    (is (= #{9 copied-frame} (get-in blocked [:artwork-overlap :objects])))
    (is (= #{copied-frame} (get-in blocked [:artwork-overlap :moved-objects])))
    (is (= :molecule-overlap (:feature (ex-data (arrange/layout-error blocked)))))
    (is (= (:document blocked) (:document permitted)))
    (is (nil? (arrange/layout-error permitted)))
    (is (nil? (arrange/layout-error clear)))
    (is (nil? (:artwork-overlap clear)))))

(deftest painted-overlap-requires-area-even-with-intersecting-bounds
  (let [triangle (fn [points]
                   (first (drawing/bond-shape-regions [:g {} [[:polygon {:fill "#000" :points points}]]])))
        first-side (triangle "0,0 12,0 0,12")
        other-side (triangle "12,0 12,12 0,12")
        intersects (triangle "11,0 12,12 0,11")]
    (is (drawing/ink-contact? first-side other-side))
    (is (not (drawing/ink-overlap? first-side other-side)))
    (is (drawing/ink-overlap? first-side intersects))
    (is (drawing/ink-overlap? intersects first-side))))

(deftest distribution-spaces-visible-ink-with-fixed-outer-items
  (let [document (assoc m/blank :objects {1 {:kind :text :text "I" :pos [0 20]}
                                         2 {:kind :text :text "Middle" :pos [40 30]}
                                         3 {:kind :text :text "Longer label" :pos [160 10]}})
        selected (m/all-items document) distributed (arrange/distribute document selected :x)
        boxes (mapv #(selection/object-box distributed %) [1 2 3])
        gap-a (- (get-in boxes [1 0]) (get-in boxes [0 2]))
        gap-b (- (get-in boxes [2 0]) (get-in boxes [1 2]))]
    (is (close? gap-a gap-b))
    (is (= (get-in document [:objects 1 :pos]) (get-in distributed [:objects 1 :pos])))
    (is (close? (get-in document [:objects 3 :pos 0]) (get-in distributed [:objects 3 :pos 0])))))

(deftest distribution-can-keep-either-edge-or-the-centre-fixed
  (let [document (assoc m/blank :objects {1 {:kind :text :text "I" :pos [0 22]}
                                         2 {:kind :text :text "Middle" :pos [50 60]}
                                         3 {:kind :text :text "Longer label" :pos [160 112]}})
        selected (m/all-items document)]
    (doseq [[axis index] [[:x 0] [:y 1]]
            anchor [:start :center :end]]
      (let [end (+ index 2)
            edges (fn [doc] (mapv (fn [id]
                                   (let [box (selection/object-box doc id)]
                                     [(nth box index) (nth box end)]))
                                 [1 2 3]))
            [[start _] _ [_ finish]] (edges document)
            [[left a] [b c] [d right]] (edges (arrange/distribute document selected axis 23 anchor))]
        (is (close? (- b a) 23))
        (is (close? (- d c) 23))
        (is (case anchor
              :start (close? start left)
              :center (close? (+ start finish) (+ left right))
              :end (close? finish right)))))))

(deftest wedges-determine-the-painted-edges-of-equal-gaps
  (doseq [[axis index orient] [[:x 0 identity] [:y 1 (comp vec reverse)]]]
    (let [document (-> m/blank
                       (update :style assoc :line-width 1 :bold-width 8)
                       (assoc :nodes (into {} (map-indexed (fn [i point] [(inc i) {:pos (orient point)}]))
                                           [[0 0] [0 20] [50 60] [50 80] [100 0] [100 20]])
                              :bonds {7 {:ends [1 2] :nodes #{1 2} :display :wedge}
                                      8 {:nodes #{3 4}}
                                      9 {:nodes #{5 6}}}))
          moving #{[:nodes 3] [:nodes 4]}
          geometry (arrange/alignment-geometry document moving)
          snapped (arrange/guided-translation document moving geometry (orient [1 -60]) [index] 4)
          spaced (arrange/distribution document (m/all-items document) axis 12)
          intervals (fn [guides] (mapv (fn [line] (mapv #(nth % index) line)) guides))]
      (is (= axis (get-in snapped [:spacing :axis])))
      (is (= [[6 52.25] [53.25 99.5]] (intervals (get-in snapped [:spacing :guides]))))
      (is (= (orient [52.75 0]) (get-in snapped [:document :nodes 3 :pos])))
      (is (= [[6 18] [19 31]] (intervals (:guides spaced))))
      (is (= (orient [18.5 60]) (get-in spaced [:document :nodes 3 :pos]))))))

(deftest spacing-fits-a-mechanism-curve-after-both-molecules-move
  (let [base (assoc m/blank
                    :nodes {1 {:pos [0 40]} 2 {:pos [14 40]}
                            3 {:pos [40 40]} 4 {:pos [54 40]}
                            5 {:pos [114 40]} 6 {:pos [128 40]}}
                    :bonds {7 {:nodes #{1 2}} 8 {:nodes #{3 4}} 9 {:nodes #{5 6}}})
        items (m/all-items base)
        gap 100
        nominal (arrange/distribute base items :x gap)
        start (v/translate (get-in base [:nodes 3 :pos]) [0 -4])
        end (v/translate (get-in nominal [:nodes 3 :pos]) [0 -4])
        middle (v/translate (v/box-center (v/points-box [start end])) [0 -20])
        anchors {:from {:item [:nodes 3]} :to {:item [:nodes 5]}}
        arrow {:kind :arrow :from start :to end :arc (arrows/arc-through start middle end) :anchors anchors}
        document (-> (m/transform-selection base #{[:nodes 5] [:nodes 6]}
                                           #(v/translate % (v/displacement (get-in base [:nodes 5 :pos])
                                                                           (get-in nominal [:nodes 3 :pos]))))
                     (assoc-in [:objects 10] arrow))
        {spaced :document :keys [guides]} (arrange/distribution document items :x gap)
        selected-arrow (conj items [:objects 10])
        with-arrow (arrange/distribution document selected-arrow :x gap)
        placed (get-in spaced [:objects 10])]
    (is (some? (:arc arrow)))
    (is (= (:nodes nominal) (:nodes spaced)))
    (is (= anchors (:anchors placed)))
    (is (some? (:arc placed)))
    (is (close? (get-in arrow [:arc :angle]) (get-in placed [:arc :angle])))
    (is (every? #(close? gap (apply v/distance %)) guides))
    (is (= spaced (:document with-arrow)))
    (is (= guides (:guides with-arrow)))
    (is (= selected-arrow (:selection with-arrow)))))

(deftest reaction-annotations-follow-selected-participants-during-alignment-and-spacing
  (let [document (assoc m/blank
                        :nodes {1 {:pos [15 40]} 2 {:pos [59 42]} 3 {:pos [147 47]}}
                        :objects {10 (m/plus-mark m/blank [37 41])
                                  11 {:kind :arrow :from [76 43] :to [131 46]}
                                  12 {:kind :text :text "Heat" :pos [103 31] :text-anchor "middle"}}
                        :schemes {15 [{:id 16 :arrows [11] :reactants [[1] [2]] :products [[3]]
                                       :pluses [10] :above [{:object 12}] :follow-participants? true}]})
        molecules #{[:nodes 1] [:nodes 2] [:nodes 3]}
        selection (m/all-items document)
        space #(arrange/distribution document % :x 36)
        align #(arrange/alignment document % :top nil)
        {spaced :document guides :guides :as spaced-result} (space selection)
        {aligned :document :as aligned-result} (align selection)]
    (is (= spaced (:document (space molecules))))
    (is (= aligned (:document (align molecules))))
    (is (= 2 (count guides)))
    (is (every? #(close? 36 (apply v/distance %)) guides))
    (is (= selection (:selection spaced-result) (:selection aligned-result)))
    (is (get-in spaced [:schemes 15 0 :follow-participants?]))
    (is (not= (:objects document) (:objects spaced)))
    (is (not= (:objects document) (:objects aligned)))))

(deftest exact-spacing-keeps-connected-molecules-and-imported-groups-rigid
  (let [document (assoc m/blank
                        :nodes {1 {:pos [10 0]} 2 {:pos [26 0]}}
                        :bonds {3 {:nodes #{1 2}}}
                        :objects {4 {:kind :text :text "A" :pos [14 -10]}
                                  5 {:kind :text :text "Start" :pos [25 -60]}
                                  6 {:kind :text :text "End" :pos [55 55]}
                                  7 {:kind :text :text "Stationary" :pos [125 24]}}
                        :groups {8 #{[:nodes 1] [:objects 4]}})
        selection #{[:nodes 1] [:objects 5] [:objects 6]}
        {:keys [guides] spaced :document selected :selection} (arrange/distribution document selection :y 19.75)
        pos #(get-in %1 [%2 %3 :pos])
        offset (v/displacement (pos document :nodes 1) (pos spaced :nodes 1))]
    (is (= 2 (count guides)))
    (is (every? #(close? 19.75 (apply v/distance %)) guides))
    (is (contains? selected [:nodes 2]))
    (is (= (:groups document) (:groups spaced)))
    (is (= (pos spaced :nodes 2) (v/translate (pos document :nodes 2) offset)))
    (is (= (pos spaced :objects 4) (v/translate (pos document :objects 4) offset)))
    (is (= (pos document :objects 7) (pos spaced :objects 7)))
    (is (thrown-with-msg? js/Error #"coordinate range"
          (arrange/distribute document selection :x js/Number.MAX_VALUE)))))

(deftest arrangement-keeps-each-arrows-exclusive-conditions-with-it
  (let [arrow {:kind :arrow :arrow-type :normal :from [50 80] :to [110 80]}
        left {:id 21 :arrows [5] :reactants [[1]] :products [[2]]
              :above [{:object 7} {:object 9}]}
        right {:id 22 :arrows [6] :reactants [[2]] :products [[3]]
               :above [{:object 9}] :below [{:object 8}]}
        base (assoc m/blank :nodes {1 {:pos [30 80]} 2 {:pos [130 80]} 3 {:pos [230 80]}}
                            :objects {5 arrow 6 (assoc arrow :from [150 80] :to [210 80])
                                      7 {:kind :text :text "Hydrogen" :pos [70 59]}
                                      8 {:kind :text :text "Heat" :pos [175 101]}
                                      9 {:kind :text :text "Shared" :pos [130 40]}}
                            :schemes {20 [left right]})
        first-step #{[:objects 5] [:objects 7]}
        second-step #{[:objects 6] [:objects 8]}
        {:keys [selection guides] spaced :document}
        (arrange/distribution base #{[:objects 5] [:objects 6] [:objects 7]} :y 18)
        delta (v/displacement (get-in base [:objects 6 :from]) (get-in spaced [:objects 6 :from]))
        aligned (arrange/align spaced #{[:objects 6]} :top #{[:objects 5]})
        with-fixed-caption (arrange/align base #{[:objects 6]} :middle #{[:objects 8]})]
    (is (= (into first-step second-step) selection))
    (is (= 1 (count guides)))
    (is (close? 18 (apply v/distance (first guides))))
    (is (close? 18 (- (nth (arrange/bounds spaced second-step) 1)
                     (nth (arrange/bounds spaced first-step) 3))))
    (is (= (get-in spaced [:objects 8 :pos]) (v/translate (get-in base [:objects 8 :pos]) delta)))
    (is (= (get-in base [:objects 8]) (get-in aligned [:objects 8]) (get-in with-fixed-caption [:objects 8])))
    (is (= (get-in base [:objects 6]) (get-in aligned [:objects 6])))
    (is (not= (get-in base [:objects 6]) (get-in with-fixed-caption [:objects 6])))
    (doseq [drawing [spaced aligned with-fixed-caption]]
      (is (= (:nodes base) (:nodes drawing)))
      (is (= (:schemes base) (:schemes drawing)))
      (is (= (select-keys (:objects base) [5 7 9]) (select-keys (:objects drawing) [5 7 9]))))))

(deftest chem-draw-resave-retains-exact-spacing-between-three-fragments
  (let [browser (cdxml/read (fs/readFileSync "test/fixtures/transfer/spaced-molecules.cdxml" "utf8"))
        native (-> (fs/readFileSync "test/fixtures/native/spaced-molecules.cdx") cdx/read chemdraw/read)
        positions (fn [document] (into {} (map (fn [[id node]] [id (:pos node)])) (:nodes document)))
        boxes (sort-by first (map #(drawing/bounds native % []) (m/components native)))]
    (is (= (positions browser) (positions native)))
    (is (= [24 24] (mapv (fn [[a b]] (- (first b) (nth a 2))) (partition 2 1 boxes))))
    (is (apply = (map (comp second v/box-center) boxes)))))

(deftest reflection-keeps-labels-outward-and-rejects-partial-structures
  (let [source (cdxml/read (cdxml/write ethanol))
        reflected (arrange/reflect source (m/all-items source) :x)]
    (is (= "HO" (apply str (map :text (:runs (drawing/label-layout reflected 3))))))
    (is (= 10 (get-in (drawing/label-layout reflected 3) [:style :font-size])))
    (is (thrown-with-msg? js/Error #"complete structures" (arrange/reflect source #{[:nodes 1]} :x)))
    (is (thrown-with-msg? js/Error #"Select something" (arrange/reflect source #{} :x)))))

(deftest reflected-ink-keeps-its-side-in-native-formats
  (let [fixture #(fs/readFileSync (str "test/fixtures/" % "/reflected-fused-artwork.cdxml") "utf8")
        browser (cdxml/read (fixture "transfer"))
        native-source (fixture "native")
        native (cdxml/read native-source)
        unsigned (cdxml/read (.replace native-source "HeadSize=\"-1000\"" "HeadSize=\"64536\""))
        arrow #(first (filter (fn [object] (= :arrow (:kind object))) (vals (:objects %))))
        position #(get-in %1 [:nodes %2 :pos])
        delta (v/displacement (position browser 1) (position native 1))
        binary (cdx/read (chemdraw/write-binary native))
        legacy (first (filter #(= 25 (:id %)) (tree-seq (comp seq :children) :children binary)))]
    (is (= -1000 (chemdraw/signed-prop legacy 0xa20 nil)))
    (is (= :half-right (:head (arrow (chemdraw/read binary)))))
    (is (= (arrow native) (arrow unsigned)))
    (is (= 1 (get-in browser [:bonds 11 :double-side]) (get-in native [:bonds 11 :double-side])))
    (is (= :half-right (:head (arrow browser)) (:head (arrow native))))
    (is (= -87.2 (get-in (arrow browser) [:arc :angle]) (get-in (arrow native) [:arc :angle])))
    (is (= 9 (count (:nodes browser)) (count (:nodes native))))
    (is (= 10 (count (:bonds browser)) (count (:bonds native))))
    (doseq [id (keys (:nodes browser))]
      (is (< (v/distance (v/translate (position browser id) delta) (position native id)) 0.006)))
    (doseq [end [:from :to]]
      (is (< (v/distance (v/translate (end (arrow browser)) delta) (end (arrow native))) 0.006)))
    (doseq [axis [:x :y]
            :let [reflected (arrange/reflect native (m/all-items native) axis)]]
      (is (= -1 (get-in reflected [:bonds 11 :double-side])))
      (is (= :half-left (:head (arrow reflected))))
      (is (= 87.2 (get-in (arrow reflected) [:arc :angle])))))
  (let [arrow {:kind :arrow :arrow-type :both :from [10 5] :to [30 8] :head :half-left :tail :half-right}
        reflected (m/transform-object arrow (fn [[x y]] [x (- y)]))]
    (is (= {:head :half-right :tail :half-left} (select-keys reflected [:head :tail])))))

(deftest reflecting-linked-captions-updates-their-side-without-changing-the-text
  (let [document (-> (fs/readFileSync "test/fixtures/native/moved-reaction-condition.cdx") cdx/read chemdraw/read)
        selection (m/all-items document)
        step #(second (first (vals (:schemes %))))
        captions (:below (step document))
        mirrored (arrange/reflect document selection :x)
        flipped (arrange/reflect document selection :y)
        participants #(select-keys (step %) [:reactants :products :follow-participants?])
        ids (mapv :object captions)
        levels (fn [drawing]
                 (mapv #(drawing/bounds drawing [] [%]) ids))
        [water heat] (levels flipped)]
    (is (= captions (:below (step mirrored)) (:above (step flipped))))
    (is (empty? (:below (step flipped))))
    (is (< (nth heat 3) (nth water 1)))
    (is (= (mapv #(dissoc (get-in document [:objects %]) :pos :native-pos :native-bounds) ids)
           (mapv #(dissoc (get-in flipped [:objects %]) :pos :native-pos :native-bounds) ids)))
    (is (= (participants document) (participants mirrored) (participants flipped)))))

(deftest transforming-one-arrow-keeps-a-shared-condition-stationary
  (let [arrow {:kind :arrow :arrow-type :normal :from [50 80] :to [110 80]}
        caption {:kind :text :text "Hydrogen" :pos [70 59]}
        shared {:kind :text :text "Heat" :pos [158 59]}
        left {:id 21 :arrows [5] :reactants [[1]] :products [[2]]
              :above [{:object 7} {:object 8}]}
        right {:id 22 :arrows [6] :reactants [[2]] :products [[3]]
               :above [{:object 8}]}
        base (assoc m/blank :nodes {1 {:pos [30 80]} 2 {:pos [130 80]} 3 {:pos [230 80]}}
                            :objects {5 arrow 6 (assoc arrow :from [150 80] :to [210 80]) 7 caption 8 shared}
                            :schemes {20 [left right]})
        picked #{[:objects 5]}
        reflected (arrange/reflect base picked :y)
        offset [10 4]
        shifted (arrange/translate base picked offset)
        turned (arrange/rotate base picked 30 [80 80])
        spot #(v/box-center (drawing/bounds % [] [7]))]
    (is (= arrow (get-in reflected [:objects 5])))
    (is (> (second (spot reflected)) 80))
    (is (close? 160 (+ (second (spot base)) (second (spot reflected)))))
    (is (= [{:object 7}] (get-in reflected [:schemes 20 0 :below])))
    (is (= [{:object 8}] (get-in reflected [:schemes 20 0 :above])))
    (is (= (v/translate (:pos caption) offset) (get-in shifted [:objects 7 :pos])))
    (is (= (select-keys caption [:text :style]) (select-keys (get-in turned [:objects 7]) [:text :style])))
    (doseq [drawing [reflected shifted turned]]
      (is (= (:nodes base) (:nodes drawing)))
      (is (= shared (get-in drawing [:objects 8])))
      (is (= (get-in base [:objects 6]) (get-in drawing [:objects 6])))
      (is (= right (get-in drawing [:schemes 20 1]))))))

(deftest reflection-preserves-absolute-and-alkene-stereochemistry
  (async done
    (-> (js/Promise.all
         (clj->js
          (for [smiles ["C[C@H](O)C(=O)O" "C[C@@H](O)C(=O)O" "F/C=C/F" "F/C=C\\F"
                        "[13CH3][C@H]([2H])O" "[H][C@@](F)(Cl)Br" "C[C@H]1CCC[C@@H]1O"]]
            (-> (chemistry/read-smiles smiles)
                (.then (fn [document]
                         (js/Promise.all
                          (clj->js (concat [(chemistry/write-smiles document)]
                                           (for [axis [:x :y]]
                                             (chemistry/write-smiles (arrange/reflect document (m/all-items document) axis))))))))
                (.then (fn [values] (is (= (aget values 0) (aget values 1) (aget values 2)) smiles)))))))
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))
