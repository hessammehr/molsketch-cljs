(ns molsketch-cljs.bonds-test
  (:require [clojure.string :as str]
            [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-bond-display :as bond-display]
            [molsketch-cljs.formats.cdx-double-position :as double-position]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.emf-test :refer [records]]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn midpoint [a b] (v/scale (v/translate a b) 0.5))

(defn path-numbers [text]
  (mapv js/parseFloat (re-seq #"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?" text)))

(defn native-polygons [filename & [include?]]
  (let [svg (xml/parse (fs/readFileSync filename "utf8"))]
    (keep (fn [path]
            (let [commands (.getAttribute path "d")]
              (when (and (or (nil? include?) (include? path))
                         (re-matches #"M[MLZ\s.,0-9+eE-]+" commands))
                ;; Discard the crop translation, retaining document units.
                (let [[a b c d] (path-numbers (.getAttribute path "transform"))
                      points (mapv (fn [[x y]] [(+ (* a x) (* c y)) (+ (* b x) (* d y))])
                                   (partition 2 (path-numbers commands)))]
                  (if (= (first points) (peek points)) (pop points) points)))))
          (array-seq (.getElementsByTagName svg "path")))))

(defn native-bond-strokes [filename]
  (for [[p q r s :as points] (native-polygons filename) :when (= 4 (count points))]
    {:ends (if (< (v/distance p q) (v/distance q r))
             [(midpoint p q) (midpoint r s)] [(midpoint q r) (midpoint s p)])
     :width (min (v/distance p q) (v/distance q r))}))

(defn shape-polygons [shape]
  (for [node (tree-seq coll? seq shape)
        :when (and (vector? node) (= :polygon (first node)))
        :let [[_ attrs] node]]
    (mapv #(mapv js/parseFloat (str/split % #",")) (str/split (:points attrs) #"\s+"))))

(defn rendered-polygons [document id] (shape-polygons (drawing/bond document id)))

(deftest native-wavy-bond-has-continuous-curves-and-a-pickable-stroke
  (let [root "test/fixtures/native/ecdysteroid-unknown"
        document (chemdraw/read (cdx/read (fs/readFileSync (str root ".cdx"))))
        [id bond] (first (filter #(= :wavy (:display (val %))) (:bonds document)))
        [a b] (m/ends bond)
        svg (xml/parse (fs/readFileSync (str root ".svg") "utf8"))
        reference (first (filter #(str/includes? (.getAttribute % "d") " C ")
                                 (array-seq (.getElementsByTagName svg "path"))))
        [scale] (path-numbers (.getAttribute reference "transform"))
        native (mapv vec (partition 2 (map #(* scale %) (path-numbers (.getAttribute reference "d")))))
        [[tag attrs]] (drawing/bond-primitives (drawing/bond document id))
        actual (mapv vec (partition 2 (path-numbers (:d attrs))))
        along-wave (fn [points]
                     (let [start (first points) axis (v/displacement start (peek points))
                           [dx dy] (v/normalize axis 1)]
                       (mapv (fn [point]
                               (let [delta (v/displacement start point)]
                                 [(/ (v/inner-product [dx dy] delta) (v/len axis))
                                  (v/inner-product [(- dy) dx] delta)]))
                             points)))]
    (is (= :path tag))
    (is (= 31 (count native) (count actual)))
    (is (< (apply max (map v/distance actual native)) 0.2))
    (is (< (apply max (map v/distance (along-wave actual) (along-wave native))) 0.001))
    (is (= id (selection/bond-at document (nth actual 12) 0.2)))
    (is (< (v/distance (first actual) (get-in document [:nodes a :pos])) 1e-8))
    (is (< (v/distance (peek actual) (second (drawing/visible-bond-axis document a b nil))) 1e-8))))

(deftest a-compact-labelled-wave-fits-without-losing-the-bond-or-its-style
  (let [start [20 20]
        end (v/translate start (v/rotate-degrees [14.4 0] -67))
        style {:bold-width 5 :margin 0.75}
        document (assoc m/blank
                        :nodes {1 {:pos start :elem :O :hydrogen-count 1}
                                2 {:pos end :elem :N :hydrogen-count 2 :isotope 15}}
                        :bonds {3 {:ends [1 2] :nodes #{1 2} :order 1 :display :wavy :style style}})
        stroke #(drawing/bond % 3)
        wave (stroke document)
        [from to] (::drawing/axis (meta wave))
        [dx dy] (v/normalize (v/displacement from to) 1)
        [[tag attrs]] (drawing/bond-primitives wave)
        points (mapv vec (partition 2 (path-numbers (:d attrs))))
        excursion (apply max (map #(abs (v/inner-product [(- dy) dx] (v/displacement from %))) points))]
    (is (= :path tag))
    (is (> (v/distance from to) 3.5))
    (is (< 0.5 excursion 2.49) "A full-size lobe would touch the nitrogen label")
    (is (= style (get-in (cdxml/read (cdxml/write document)) [:bonds 3 :style])))
    (is (= :wavy (get-in (chemdraw/read (chemdraw/write document)) [:bonds 3 :display])))))

(deftest snapped-indane-side-chain-matches-the-native-hydroxyl-bond
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/local-bond-snap.cdxml" "utf8"))
        [native-tip native-start] (:ends (last (native-bond-strokes "test/fixtures/native/local-bond-snap.svg")))
        [start tip] (drawing/visible-bond-axis document 20 22)]
    (is (< (v/distance start native-start) 0.001))
    (is (< (v/distance tip native-tip) 0.055))))

(deftest dative-bond-vector-head-and-shaft-match-native-artwork
  (let [root "test/fixtures/native/coordinate-controls"
        document (cdxml/read (fs/readFileSync (str root ".cdxml") "utf8"))
        [head shaft] (mapv #(vec (take 4 %)) (drop 5 (native-polygons (str root ".svg"))))
        [actual] (rendered-polygons document 15)
        [[_ {:keys [x1 y1 x2 y2]}]] (drawing/bond-primitives (drawing/bond document 15))]
    ;; The unlabelled control isolates the arrow geometry from label autoposition.
    (is (= 4 (count head) (count actual)))
    (is (every? #(< % 0.026) (map v/distance actual head)))
    (is (< (v/distance [x1 y1] (midpoint (nth shaft 2) (nth shaft 3))) 0.001))
    (is (< (v/distance [x2 y2] (midpoint (first shaft) (second shaft))) 0.001))
    (let [reversed (construction/change-bond document 5 {:display :dative-end})
          reopened (cdxml/read (cdxml/write reversed))]
      (is (= [4 3] (m/dative-ends (get-in reopened [:bonds 5]))))
      (is (empty? (filter #(= :unsupported-chemistry (:kind %)) (:warnings reopened))))
      (is (not (m/dative-bond? (get-in (cdxml/read (cdxml/write (construction/change-bond reversed 5 {:display :solid})))
                                       [:bonds 5])))))))

(deftest dative-bond-uses-only-acceptor-valence-and-survives-chemical-exports
  (async done
    (let [base (-> m/blank
                   (assoc :nodes {1 {:pos [0 0] :elem :C}
                                  2 {:pos [14.4 0] :elem :N :hydrogen-count 2}
                                  3 {:pos [54.4 0] :elem :Cu :charge 1}})
                   (m/connect 1 2))
          drawn (construction/draw-bond base 2 3 {:display :dative})
          reversed (construction/change-bond drawn 5 {:display :dative-end})
          double (construction/change-bond drawn 5 {:order 2})
          mol (molfile/write drawn)]
      (is (= [1 1] (mapv #(m/bond-order drawn %) [2 3])))
      (is (= 2 (m/hydrogens drawn 2)))
      (is (= 1 (m/hydrogens reversed 2)))
      (is (= 2 (m/hydrogens (construction/change-bond reversed 5 {:display :dative}) 2)))
      (is (= :solid (get-in double [:bonds 5 :display])))
      (is (str/includes? mol "M  V30 2 9 2 3"))
      (is (thrown? js/Error (m/connect base 2 3 {:display :dative :order 2})))
      (-> (chemistry/read-smiles "CN->[Cu+]")
          (.then (fn [inserted]
                   (js/Promise.all
                    (into-array (map chemistry/write-smiles
                                     [drawn inserted
                                      (cdxml/read (cdxml/write drawn))
                                      (chemdraw/read (chemdraw/write drawn))
                                      (molfile/read mol)])))))
          (.then (fn [identities]
                   (is (= (repeat 5 "C[NH2]->[Cu+]") (array-seq identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest standalone-dative-bond-survives-a-native-resave
  (let [coordinates (fn [filename]
                      (let [document (cdxml/read (fs/readFileSync filename "utf8"))
                            dative (filter m/dative-bond? (vals (:bonds document)))
                            [donor acceptor] (mapv (:nodes document) (m/dative-ends (first dative)))]
                        (is (= 2 (count (:bonds document))))
                        (is (= 1 (count dative)))
                        (is (= [:N 2 :Cu 1]
                               [(:elem donor) (:hydrogen-count donor) (:elem acceptor) (:charge acceptor)]))
                        [(:pos donor) (:pos acceptor)]))
        browser (coordinates "test/fixtures/transfer/drawn-coordinate-bond.cdxml")
        native (coordinates "test/fixtures/native/drawn-coordinate-native.cdxml")]
    (is (every? #(< % 0.01) (map v/distance browser native)))))

(deftest compact-coordinate-bond-keeps-the-donor-and-dimensions-in-chemdraw
  (let [read-xml #(cdxml/read (fs/readFileSync % "utf8"))
        browser (read-xml "test/fixtures/transfer/compact-coordinate-labels.cdxml")
        native-xml (read-xml "test/fixtures/native/compact-coordinate-labels.cdxml")
        native-cdx (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/compact-coordinate-labels.cdx")))
        [old-head old-shaft] (native-polygons "test/fixtures/native/compact-coordinate-labels-wide.svg")
        [head shaft] (native-polygons "test/fixtures/native/compact-coordinate-labels.svg")
        bond (fn [document] (first (vals (:bonds document))))
        positions (fn [document] (mapv (comp :pos (:nodes document)) (m/dative-ends (bond document))))]
    (is (= old-head head))
    (is (< 2.399 (v/distance (old-shaft 0) (old-shaft 1)) 2.402))
    (is (< 0.589 (v/distance (shaft 0) (shaft 1)) 0.591 (v/distance (head 1) (head 3))))
    (is (< (v/distance (midpoint (old-shaft 2) (old-shaft 3)) (midpoint (shaft 2) (shaft 3))) 0.001))
    (doseq [document [browser native-xml native-cdx]]
      (let [[donor acceptor] (mapv (:nodes document) (m/dative-ends (bond document)))]
        (is (= 1 (count (:bonds document))))
        (is (= [:N 15 3 :Cu 1]
               [(:elem donor) (:isotope donor) (:hydrogen-count donor) (:elem acceptor) (:charge acceptor)]))
        (is (< (abs (- 2.4 (get-in (bond document) [:style :line-width]))) 0.00001))
        (is (every? #(< % 0.00001) (map v/distance (positions browser) (positions document))))))))

(deftest compact-coordinate-exports-keep-authored-width-and-accept-native-edits
  (let [source (fs/readFileSync "test/fixtures/transfer/compact-coordinate-labels.cdxml" "utf8")
        imported (cdxml/read source)
        authored (-> imported (dissoc :cdx-source) (update :bonds update-vals #(dissoc % :cdx-path)))
        objects #(tree-seq (comp seq :children) :children %)
        bond-object #(first (filter (fn [object] (= 0x8005 (:tag object))) (objects %)))
        wire-width #(get-in (bond-object %) [:properties 0x807])
        width #(get-in % [:bonds 3 :style :line-width])
        tree (chemdraw/write-for-transfer authored)
        binary (chemdraw/read (cdx/read (chemdraw/write-binary authored)))
        xml (cdxml/write-for-transfer authored)
        reopened (cdxml/read xml)
        edit-width (fn edit-width [object]
                     (if (= 0x8005 (:tag object))
                       (assoc-in object [:properties 0x807] (cdx/coordinate 0.76))
                       (update object :children #(mapv edit-width %))))
        edited (chemdraw/read (edit-width tree))
        plain (assoc-in reopened [:bonds 3 :display] :solid)
        longer (update-in reopened [:nodes 1] m/transform-node #(v/translate % [60 0]))]
    (is (= source (cdxml/write-for-transfer imported)))
    (is (= (cdx/coordinate 0.59) (wire-width tree)))
    (is (= (width authored) (width binary) (width reopened)))
    (is (= xml (cdxml/write-for-transfer reopened)))
    (is (< (abs (- (width edited) 0.76)) 0.00001))
    (doseq [document [plain longer]]
      (let [tree (chemdraw/write-for-transfer document)]
        (is (= (cdx/coordinate (width authored)) (wire-width tree)))
        (is (empty? (:children (bond-object tree))))))))

(deftest compact-bonds-stop-at-both-labels
  (let [document (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [9 0] :elem :O}}
                               :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        [[x _] [y _]] (::drawing/axis (meta (drawing/bond document 3)))
        labelled (-> document
                     (assoc-in [:nodes 1 :elem] :N)
                     (assoc-in [:nodes 2 :pos] [12 0]))
        [[from _] [to _]] (::drawing/axis (meta (drawing/bond labelled 3)))]
    (is (= 0 x))
    (is (< 3 y 4.5))
    (is (< 4.3 from 4.6))
    (is (< 6.7 to 7.1))
    (doseq [display [:solid :bold :dash :wedge :hash :hollow :wavy]]
      (let [covered (-> labelled
                        (assoc-in [:nodes 2 :pos] [6 0])
                        (assoc-in [:bonds 3 :display] display))
            shape (drawing/bond covered 3)]
        (is (nil? (nth shape 2)))
        (is (= [[0 0] [0 0]] (::drawing/axis (meta shape))))))))

(deftest a-drag-reuses-other-molecules-and-recalculates-crossing-gaps
  (let [base (-> (assoc m/blank :nodes {1 {:pos [-18 30]} 2 {:pos [18 30] :elem :O}
                                      3 {:pos [0 -15]} 4 {:pos [0 15]}})
                 (m/connect 1 2) (m/connect 3 4 {:display :bold :z-order 10}))
        moved #(m/transform-selection base #{[:bonds 5]} (fn [p] (v/translate p [0 %])))
        stationary (get (drawing/bond-artwork base) 6)]
    (doseq [[offset crosses?] [[-30 true] [-60 false]]
            :let [preview (moved offset)
                  reused (xml/hiccup (drawing/structure preview base))
                  full (xml/hiccup (drawing/structure (into {} preview)))
                  painted (drawing/bond-artwork preview)]]
      (is (= full reused))
      (is (identical? stationary (painted 6)))
      (is (= crosses? (boolean (seq (shape-polygons (painted 5)))))))))

(deftest previewing-a-bond-join-or-split-rebuilds-its-stroke-neighbours
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 30]} 2 {:pos [14 30] :elem :N}
                                      3 {:pos [20 40]} 4 {:pos [33 35]}
                                      5 {:pos [20 0]} 6 {:pos [34 0]}})
                 (m/connect 1 2) (m/connect 3 4) (m/connect 5 6))
        original (get (drawing/bond-artwork base) 9)
        joined (m/connect base 2 3)
        split (m/delete-selection joined #{[:bonds 10]})]
    (doseq [[before after] [[base joined] [joined split]]]
      (is (= (xml/hiccup (drawing/structure (into {} after)))
             (xml/hiccup (drawing/structure after before))))
      (is (identical? original (get (drawing/bond-artwork after) 9))))))

(defn polygon-error [a b]
  (let [directed (fn [p q] (apply max (map (fn [point] (apply min (map #(v/distance-squared point %) q))) p)))]
    (max (directed a b) (directed b a))))

(defn polygon-matches [shapes native]
  (mapv (fn [points]
          (let [[index error] (apply min-key second (map-indexed (fn [i polygon] [i (polygon-error points polygon)]) native))]
            {:path index :error (js/Math.sqrt error)}))
        shapes))

(defn stereo-matches [document id native]
  (polygon-matches (rendered-polygons document id) native))

(deftest the-chair-glucose-strokes-meet-at-native-junctions
  (let [name "glucose-chair-projection"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (vec (native-polygons (str "test/fixtures/native/" name ".svg")))]
    (doseq [id [13 14 15 16 18 20 21 22 23 24]
            :let [[outline :as shapes] (rendered-polygons document id)
                  [{:keys [path]}] (polygon-matches shapes native)]
            atom (m/ends (get-in document [:bonds id]))
            :when (empty? (drawing/atom-runs document atom))]
      (is (= 1 (count shapes)) (str "Expected a joined polygon for bond " id))
      (let [reference (native path)
            center (get-in document [:nodes atom :pos])
            nearby (fn [points] (filter #(< (v/distance % center) 3) points))
            error (fn [points other]
                    (for [point (nearby points)]
                      (apply min (map (fn [[a b]] (v/distance-line-section a b point))
                                      (v/polygon-edges other)))))
            errors (concat (error outline reference) (error reference outline))]
        (is (and (seq errors) (< (apply max errors) 0.015)) (str id " at " atom ": " errors))))))

(deftest a-hashed-branch-leaves-the-other-two-strokes-joined
  (let [base (assoc m/blank :nodes {1 {:pos [30 30]} 2 {:pos [10 20]} 3 {:pos [50 20]} 4 {:pos [30 50]}})
        chain (-> base (m/connect 1 2) (m/connect 3 1))
        with-hash (m/connect chain 1 4 {:display :hash})
        with-wedge (m/connect chain 1 4 {:display :wedge})
        wedge (first (rendered-polygons with-wedge 7))
        [left right] (map #(first (rendered-polygons with-hash %)) [5 6])]
    (is (some? (drawing/outside-bond-join chain 1)))
    (is (= 2 (count (filter (set left) right))) "The two solid strokes share both cap corners")
    (is (every? #(> (second %) 31) (mapcat identity (rendered-polygons with-hash 7))))
    (doseq [id [5 6]]
      (let [line (first (rendered-polygons with-wedge id))]
        (is (= 2 (count (filter (set wedge) line))) "The axial stroke shares the wedge's seam")))))

(deftest mixed-colour-bond-caps-match-native-contours
  (doseq [[id expected-strokes expected-corners] [["split-colour-bond-join" 2 4] ["clipboard-route" 3 8]]]
    (let [source (str "test/fixtures/transfer/" id ".cdxml")
          target (str "test/fixtures/native/" id ".svg")
          document (cdxml/read (fs/readFileSync source "utf8"))
          contours (for [bond (keys (:bonds document))
                         :let [[[_ attrs :as shape]] (drawing/bond-primitives (drawing/bond document bond))]
                         :when (:data-joined-bond attrs)]
                     [(str/lower-case (:fill attrs)) (first (shape-polygons shape))])
          errors (for [[paint outline] contours
                       :let [peer-points (into #{} cat (for [[colour peer] contours :when (not= paint colour)] peer))
                             native (mapcat identity (native-polygons target #(= paint (.getAttribute % "fill"))))]
                       point outline :when (peer-points point)]
                   (apply min (map #(v/distance point %) native)))]
      (is (= expected-strokes (count contours)))
      (is (= expected-corners (count errors)))
      (is (every? #(< % 0.006) errors) (str id " " errors)))))

(deftest coloured-branches-match-native-junction-contours
  (doseq [[name degree] [["four-colour-carbon-junction" 4] ["coloured-alkene-junction" 3]]
          :let [document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                native (str "test/fixtures/native/" name ".svg")
                junction (first (filter #(= degree (count (m/neighbours document %))) (keys (:nodes document))))
                origin (get-in document [:nodes junction :pos])
                ids (sort (keys (:bonds document)))]]
    (is (= degree (count ids)))
    (doseq [id ids
            :let [[_ {:keys [fill data-joined-bond]} :as shape] (first (drawing/bond-primitives (drawing/bond document id)))
                  [outline] (shape-polygons shape)
                  expected (first (filter #(= 5 (count %))
                                          (native-polygons native #(= (str/lower-case fill) (.getAttribute % "fill")))))]]
      (is data-joined-bond)
      (is (= 5 (count outline) (count expected)))
      (is (some #{origin} outline))
      (is (< (js/Math.sqrt (polygon-error outline expected)) 0.001) (str name ", contour of bond " id)))
    (let [wider (assoc-in document [:bonds (first ids) :style :line-width] 1.4)
          corners (for [id ids, point (first (rendered-polygons wider id))
                        :when (< 0.01 (v/distance origin point) 5)]
                    point)]
      (is (= (repeat degree 2) (sort (vals (frequencies corners))))))))

(deftest plain-branches-match-the-native-bond-silhouette
  (doseq [name ["painted-norbornane" "four-colour-carbon-junction"]
          :let [source (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                native (native-polygons (str "test/fixtures/native/" name ".svg"))]]
    (let [document (update source :bonds
                           #(into (sorted-map) (map (fn [[id bond]] [id (assoc-in bond [:style :color] "#000000")])) %))
          ink (fn [[tag {:keys [d fill]} :as primitive]]
                (case tag
                  :line (map second (crossings/ink primitive false))
                  :polygon (when (= "#000000" fill) (shape-polygons primitive))
                  :path (when (and (= "#000000" fill) (re-matches #"M[MLZ\s.,0-9+eE-]+" d))
                          (map #(mapv vec (partition 2 (path-numbers %))) (re-seq #"M[^M]+" d)))
                  nil))
          union (fn [outlines]
                  (polygon/union (map (fn [outline]
                                        (if (neg? (aromatic/signed-area-twice outline)) (reverse outline) outline))
                                      outlines)))
          expected (union native)
          actual (union (mapcat ink (filter vector? (tree-seq coll? seq (drawing/structure document)))))
          error (fn [point contours]
                  (apply min (for [outline contours, [a b] (v/polygon-edges outline)]
                               (v/distance-line-section a b point))))]
      (doseq [[id {:keys [pos]}] (:nodes document) :when (<= 3 (count (m/neighbours document id)))
              :let [nearby #(filter (fn [point] (< (v/distance pos point) 3)) (mapcat identity %))
                    errors (concat (map #(error % expected) (nearby actual))
                                   (map #(error % actual) (nearby expected)))]]
        (is (seq errors))
        (is (< (apply max errors) 0.002) (str name " at " id ": " errors))))))

(deftest offset-double-strokes-share-mixed-colour-junctions
  (let [joint [64 52]
        origin (fn [angle] (v/translate joint (v/rotate-degrees [18 0] angle)))
        parts (fn [document id] (drawing/bond-primitives (drawing/bond document id)))
        outlines #(keep (fn [[_ attributes :as shape]]
                          (when (:data-joined-bond attributes) (first (shape-polygons shape)))) %)]
    (doseq [angle [0 37 154]
            order [1 2]
            side [-1 1]
            display [:solid :bold]
            :let [left (origin (+ angle 30)) right (origin (+ angle 150))
                  document (assoc m/blank
                                  :nodes {1 {:pos joint} 2 {:pos left} 3 {:pos right}}
                                  :bonds {4 {:ends [2 1] :nodes #{1 2} :order order :double-side side
                                             :style {:line-width 0.8 :color "#21773F"}}
                                          5 {:ends [1 3] :nodes #{1 3} :order 2 :double-side side :display display
                                             :style {:line-width 1.2 :bold-width 2.3}}})
                  lp (parts document 4) rp (parts document 5)
                  [a] (outlines lp) [b] (outlines rp)
                  seam (filter (set b) a)
                  distance-from-axis (fn [toward point]
                                       (let [[x y] (v/normalize (v/displacement joint toward) 1)]
                                         (abs (v/inner-product [(- y) x] (v/displacement joint point)))))]]
      (is (= 2 (count seam)))
      (doseq [point seam]
        (is (< (abs (- 0.4 (distance-from-axis left point))) 1e-8))
        (is (< (abs (- (if (= display :bold) 1.15 0.6) (distance-from-axis right point))) 1e-8)))
      (is (= (second rp) (second (parts (assoc-in document [:bonds 4 :style :color] "#000000") 5))))
      (doseq [changed [(assoc-in document [:bonds 5 :double-side] 0)
                       (assoc-in document [:bonds 5 :display] :wavy)
                       (assoc-in document [:bonds 5 :display] :dash)]]
        (is (empty? (outlines (mapcat #(parts changed %) [4 5]))))))))

(deftest native-lactic-acid-stereobonds
  (doseq [[input target id polygons tolerance]
          [["transfer/reference-style-lactic-acid.cdxml" "native/reference-style-lactic-acid.svg" 7 1 0.001]
           ["native/lactic-acid.cdxml" "native/lactic-acid.svg" 8 10 0.01]]]
    (let [document (cdxml/read (fs/readFileSync (str "test/fixtures/" input) "utf8"))
          matches (stereo-matches document id (native-polygons (str "test/fixtures/" target)))]
      (is (= polygons (count matches) (count (distinct (map :path matches)))))
      (is (every? #(< (:error %) tolerance) matches) (str input " " matches)))))

(deftest native-reference-scale-stereobond-joins
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/stereo-controls.cdxml" "utf8"))
        native (vec (native-polygons "test/fixtures/native/stereo-controls.svg"))]
    (doseq [[id expected tolerance] [[3 1 0.001] [11 1 0.001] [19 1 0.001] [29 1 0.001] [41 1 0.001]
                                     [53 6 0.01] [61 5 0.01] [71 4 0.06]]]
      (let [matches (stereo-matches document id native)]
        (is (= expected (count matches) (count (distinct (map :path matches)))))
        (is (every? #(< (:error %) tolerance) matches) (str "Bond " id " " matches))))))

(deftest native-hash-bar-spacing-across-lengths-and-junctions
  (let [name "hashed-wedge-controls"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (vec (native-polygons (str "test/fixtures/native/" name ".svg")
                                     #(= "#3f7f72" (.getAttribute % "fill"))))
        expected [5 7 7 6 6 4 5 7 2 1 1 2 5 5 9 9]
        ids (range 13 164 10)
        matches (mapv #(stereo-matches document % native) ids)]
    (is (= expected (mapv count matches)))
    (is (= (count native) (count (into #{} (map :path) (mapcat identity matches)))))
    (doseq [[id bars] (map vector ids matches)]
      (let [labelled? (>= id 133)
            error (reduce max 0 (map :error bars))]
        (is (< error (if labelled? 0.085 0.013)) (str "Bond " id " differs by " error " pt"))))))

(defn- perimeter-error [a b]
  (let [distances (fn [points contour]
                    (let [edges (partition 2 1 (conj contour (first contour)))]
                      (for [p points]
                        (apply min (map (fn [[a b]] (if (= a b) (v/distance a p) (v/distance-line-section a b p))) edges)))))]
    (apply max (concat (distances a b) (distances b a)))))

(deftest hollow-wedge-contours-match-the-native-perimeters
  (let [read-control #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/hollow-wedge-controls.cdxml") "utf8"))
        native (vec (native-polygons "test/fixtures/native/hollow-wedge-controls.svg"
                                     #(= "#e34437" (.getAttribute % "stroke"))))
        ids (range 30 211 20)]
    (is (= 10 (count native)))
    (doseq [document [(read-control "transfer") (read-control "native")]
            [id expected] (map vector ids native)]
      (let [[actual :as polygons] (rendered-polygons document id)
            [[tag {:keys [fill stroke-width]}]] (drawing/bond-primitives (drawing/bond document id))
            error (perimeter-error actual expected)
            tolerance (if (#{110 130 150} id) 0.055 0.005)]
        (is (= (if (= 50 id) :hollow-end :hollow) (get-in document [:bonds id :display])))
        (is (= 1 (count polygons)))
        (is (= [:polygon "none"] [tag fill]))
        (when (= id 210) (is (< (abs (- 1.2 stroke-width)) 1e-5)))
        (is (< error tolerance) (str "Bond " id " perimeter error " error " pt"))))))

(deftest the-short-isotope-wedge-remains-visible-through-native-saves
  (let [name "compact-isotope-hollow-wedge"
        stem (str "test/fixtures/native/" name)
        read-xml #(cdxml/read (fs/readFileSync (str % ".cdxml") "utf8"))
        browser (read-xml (str "test/fixtures/transfer/" name))
        binary (-> (fs/readFileSync (str stem ".cdx")) cdx/read chemdraw/read)
        native (first (native-polygons (str stem ".svg")
                                       #(= "transparent" (.getAttribute % "fill"))))]
    (doseq [document [browser binary (read-xml stem)]]
      (is (= 15 (get-in document [:nodes 2 :isotope])))
      (is (= :hollow (get-in document [:bonds 3 :display])))
      (is (< (abs (- 12 (m/bond-length document (get-in document [:bonds 3])))) 0.003))
      (let [polygons (rendered-polygons document 3)]
        (is (= 1 (count polygons)))
        (when-let [outline (first polygons)]
          (is (< (js/Math.sqrt (polygon-error outline native)) 0.55)))))))

(deftest hollow-wedges-match-the-native-ecdysteroid
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/ecdysteroid-hollow-wedges.cdxml" "utf8"))
        native (vec (native-polygons "test/fixtures/native/ecdysteroid-hollow-wedges.svg"
                                     #(and (= "transparent" (.getAttribute % "fill"))
                                           (.hasAttribute % "stroke-width"))))
        matches (for [[id bond] (:bonds document) :when (#{:hollow :hollow-end} (:display bond))
                      :let [[actual] (rendered-polygons document id)
                            error (partial perimeter-error actual)
                            expected (apply min-key error native)]]
                  [id expected (error expected)])]
    (is (= 8 (count matches) (count native) (count (set (map second matches)))))
    (doseq [[id _ error] matches]
      (is (< error 0.05) (str "Bond " id " perimeter error " error " pt")))))

(deftest straight-bonds-beside-hollow-wedges-reach-the-native-corners
  (let [name "ecdysteroid-hollow-wedges"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        native (mapcat identity (native-polygons (str "test/fixtures/native/" name ".svg")
                                 #(= "#000000" (.getAttribute % "fill"))))
        position #(get-in document [:nodes % :pos])]
    (doseq [atom [1 6 13 31 54]
            :let [adjacent (for [[id bond] (:bonds document)
                                 :when (and ((:nodes bond) atom) (m/plain-single-bond? bond))]
                             [id (first (disj (:nodes bond) atom))])
                  origin (position atom)
                  axes (map (fn [[_ other]] (v/normalize (v/displacement origin (position other)) 1)) adjacent)
                  outward (v/invert (reduce v/translate axes))
                  extent #(crossings/projection origin outward %)
                  reference (apply max-key extent (filter #(< (v/distance origin %) 1.25) native))
                  actual (for [[id] adjacent
                               primitive (drawing/bond-primitives (drawing/bond document id))
                               [_ outline] (crossings/ink primitive true)
                               point outline
                               :when (< (v/distance origin point) 1.25)]
                           point)]]
      (is (= 2 (count adjacent)))
      (is (< (v/distance reference (apply max-key extent actual)) 0.002)
          (str "Outside corner at atom " atom)))))

(deftest hollow-wedge-stroke-leaves-its-interior-and-crossing-clear
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.3984375 0]}
                                       3 {:pos [8 -7.2]} 4 {:pos [8 7.2]}})
                 (m/connect 1 2 {:display :hollow}))
        document (m/connect base 3 4)
        [wedge straight] (sort (keys (:bonds document)))
        pick #(selection/bond-at %1 %2 0.05)
        gap [8.6 1.1]]
    (is (nil? (pick document [11.8 0])))
    (is (= wedge (pick document [11.8 1.3])))
    (is (= wedge (pick document [14.7 1.73])))
    (is (= wedge (pick base gap)))
    (is (nil? (pick document gap)))
    (is (= straight (pick document [8 0])))))

(deftest private-reference-stereobonds
  (when-let [source (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (when-let [target (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (cdxml/read (fs/readFileSync source "utf8"))
            native (vec (native-polygons target))
            matches (vec (for [[id bond] (:bonds document)
                          :let [display (:display bond)]
                          :when (#{:wedge :wedge-end :hash :hash-end} display)
                          :let [kind (if (#{:wedge :wedge-end} display) :solid :hashed)
                                labelled? (boolean (some #(seq (drawing/atom-runs document %)) (m/ends bond)))]
                          contour (stereo-matches document id native)]
                           (assoc contour :bond id :kind kind :labelled? labelled?)))]
        (is (= 107 (count matches) (count (distinct (map :path matches)))))
        (doseq [[kind labelled? expected tolerance] [[:solid false 22 0.01] [:hashed false 11 0.01]
                                                    [:solid true 20 0.09] [:hashed true 54 0.08]]]
          (let [group (filter #(and (= kind (:kind %)) (= labelled? (:labelled? %))) matches)
                largest (reduce max 0 (map :error group))]
            (println "Reference stereobond contours" kind (if labelled? "labelled" "unlabelled")
                     (count group) "largest difference" largest "pt")
            (is (= expected (count group)))
            (is (< largest tolerance) (str (filter #(>= (:error %) tolerance) group)))))))))

(defn native-bond-lines [filename] (map :ends (native-bond-strokes filename)))

(defn rendered-strokes [document id]
  (into []
        (keep (fn [[tag {:keys [x1 y1 x2 y2 stroke-width] :as attributes} :as shape]]
                (cond
                  (= tag :line) {:ends [[x1 y1] [x2 y2]] :width stroke-width}
                  (:data-joined-bond attributes)
                  (let [[p q r s] (first (shape-polygons shape))
                        [a b :as ends] [(midpoint p s) (midpoint q r)]
                        [x y] (v/normalize (v/displacement a b) 1)]
                    {:ends ends :width (abs (v/inner-product [(- y) x] (v/displacement p s)))}))))
        (drawing/bond-primitives (drawing/bond document id))))

(defn rendered-lines [document id] (mapv :ends (rendered-strokes document id)))

(deftest hollow-wedges-and-crossed-alkenes-keep-their-stereo-semantics
  (async done
    (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/stereo-bond-displays.cdxml" "utf8"))
          moved (m/transform-selection document #{} #(v/translate % [10 20]))
          native [(-> moved cdxml/write cdxml/read) (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)]
          connection-tables [(molfile/write-v2000 document) (molfile/write-v3000 document)]
          molecules (mapv molfile/read connection-tables)
          reflected (arrange/reflect document (m/all-items document) :x)
          legacy (update-in document [:bonds 13] assoc :display :solid :mol-stereo 3)
          active (editor/begin-bond-edit (editor/create document) 13)
          ordinary (editor/document (editor/apply-bond-edit (editor/preview-bond active :display :solid)))
          [[[ax ay] [bx by]] [[cx cy] [dx dy]] :as strokes] (rendered-lines document 13)]
      (doseq [result (cons document native)]
        (is (= [:hollow :hollow-end :wavy] (mapv #(get-in result [:bonds % :display]) [9 109 13])))
        (is (= [2 102] (mapv #(m/wedged-atom (get-in result [:bonds %])) [9 109])))
        (doseq [[id centre] [[9 2] [109 102]]]
          (is (some #{(get-in result [:nodes centre :pos])} (first (rendered-polygons result id))))
          (is (= "none" (get-in (first (drawing/bond-primitives (drawing/bond result id))) [1 :fill])))))
      (is (neg? (* (- ay cy) (- by dy))) "The two strokes exchange sides along the bond")
      (is (neg? (* (- ax cx) (- bx dx))))
      (doseq [[bond endpoints] [[12 (map first strokes)] [14 (map second strokes)]]]
        (let [[a b] (first (rendered-lines document bond))]
          (is (< (apply min (map #(v/distance-line-section a b %) endpoints)) 1e-7))))
      (is (= (rendered-lines ordinary 13) (rendered-lines legacy 13)))
      (is (= :wavy (get-in active [:bond-edit :fields :display])))
      (is (nil? (get-in ordinary [:bonds 13 :mol-stereo])))
      (is (not (m/crossed-double? (get-in ordinary [:bonds 13]))))
      (is (every? (fn [result] (some #(and (m/crossed-double? %) (= 3 (:mol-stereo %))) (vals (:bonds result)))) molecules))
      (is (some #(str/includes? % "solid wedge") (chemistry/mol-warnings document :mol)))
      (-> (js/Promise.all (into-array (concat (map chemistry/export-smiles (concat [document reflected] native))
                                               (map chemistry/canonical-smiles connection-tables))))
          (.then (fn [smiles]
                   (is (every? #{"CC=CC.C[C@H](Cl)Br.C[C@H](Cl)Br"} (array-seq smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest imported-local-margin-controls-label-clearance
  (let [text (str "<CDXML MarginWidth='1.5'><page id='6'><fragment id='5'>"
                  "<n id='1' p='0 0'/><n id='2' p='30 0' Element='8'/>"
                  "<b id='3' B='1' E='2' MarginWidth='4.5'/></fragment></page></CDXML>")
        document (cdxml/read text)
        fallback (update-in document [:bonds 3 :style] dissoc :margin)
        endpoint-x #(-> (rendered-lines % 3) first second first)]
    (is (< (abs (- (endpoint-x fallback) (endpoint-x document) 3)) 1e-9))
    (is (= (endpoint-x document) (endpoint-x (cdxml/read (cdxml/write document)))))))

(deftest project-a-uniform-label-margin-with-reversible-native-metadata
  (let [base (-> (assoc m/blank
                        :nodes {1 {:pos [40 50]} 2 {:pos [60 50] :elem :O}
                                3 {:pos [40 85]} 4 {:pos [60 85] :elem :O}})
                 (m/connect 1 2 {:order 2 :style {:margin 3.25}})
                 (m/connect 3 4 {:order 2 :style {:margin 3.25}}))
        original (get-in base [:style :margin])
        tree (chemdraw/write-for-transfer base)
        read #(-> % cdx/write cdx/read chemdraw/read)
        local #(mapv (fn [id] (get-in % [:bonds id :style :margin])) [5 6])
        global #(chemdraw/coord-prop % 0x808 -1)
        warn? #(some (fn [text] (str/includes? text "drawing's label margin")) (cdxml/export-warnings %))
        native-tree (letfn [(remove-redundant [{:keys [tag children] :as object}]
                              (cond-> object
                                (= tag 0x8005) (update :properties dissoc 0x808)
                                (seq children) (update :children #(mapv remove-redundant %))))]
                      (remove-redundant tree))
        native-edit (read (assoc-in native-tree [:properties 0x808] (cdx/coordinate 4.5)))
        reopened (cdxml/read (cdxml/write-for-transfer base))
        mixed (assoc-in reopened [:bonds 6 :style :margin] 2.25)
        crossing (-> base (update :nodes merge {10 {:pos [90 40]} 11 {:pos [110 60]}
                                               12 {:pos [90 60]} 13 {:pos [110 40]}})
                     (m/connect 10 11) (m/connect 12 13))]
    (is (= 3.25 (global tree)))
    (is (not (warn? base)))
    (doseq [result [reopened (read tree) (read native-tree)]]
      (is (= original (get-in result [:style :margin])))
      (is (= [3.25 3.25] (local result)))
      (is (= (mapv #(rendered-lines base %) [5 6])
             (mapv #(rendered-lines result %) [5 6]))))
    (is (= 4.5 (get-in native-edit [:style :margin])))
    (is (= [nil nil] (local native-edit)))
    (is (= original (global (chemdraw/write-for-transfer mixed))))
    (is (= [3.25 2.25] (local (cdxml/read (cdxml/write-for-transfer mixed)))))
    (is (warn? mixed))
    (is (= 1 (count (drawing/bond-crossings crossing))))
    (is (= original (global (chemdraw/write-for-transfer crossing))))
    (is (warn? crossing))))

(defn endpoint-error [[a b] [p q]]
  (min (max (v/distance a p) (v/distance b q)) (max (v/distance a q) (v/distance b p))))

(defn closest-stroke [native line]
  (apply min-key #(v/distance (apply midpoint line) (apply midpoint (:ends %))) native))

(deftest hidden-neighbour-retains-the-native-offset-double-cap
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/hidden-branch-double.cdxml" "utf8"))
        filename "test/fixtures/native/hidden-branch-double.svg"
        polygons (vec (native-polygons filename))
        strokes (vec (native-bond-strokes filename))]
    (doseq [doc [document (-> document cdxml/write cdxml/read)
                 (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
            [id hidden x] [[14 15 72] [44 45 192]]]
      (let [[match :as matches] (stereo-matches doc id polygons)
            [main inset] (rendered-lines doc id)]
        (is (= 1 (count matches)))
        (is (< (:error match 1) 0.001))
        (is (< (endpoint-error main (:ends (closest-stroke strokes main))) 0.001))
        (is (< (endpoint-error inset (:ends (closest-stroke strokes inset))) 0.001))
        (is (true? (get-in doc [:bonds hidden :hidden?])))
        (is (nil? (drawing/bond doc hidden)))
        (is (nil? (selection/bond-at doc [(+ x 3.6) 76.235] 0.35)))))))

(deftest hidden-aromatic-branches-match-the-native-joins
  (let [stem "test/fixtures/native/hidden-naphthalene"
        document (cdxml/read (fs/readFileSync (str stem ".cdxml") "utf8"))
        native (vec (native-polygons (str stem ".svg")))
        visible (keep (fn [[id bond]] (when-not (:hidden? bond) id)) (:bonds document))]
    (doseq [doc [document (-> document cdxml/write cdxml/read)
                 (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (let [outlines (mapcat #(rendered-polygons doc %) visible)
            matches (polygon-matches outlines native)]
        (is (= 6 (count outlines) (count (distinct (map :path matches)))))
        (is (= [4 4 5 5 5 5] (sort (map count outlines))))
        (is (every? #(< (:error %) 0.001) matches) (str matches))
        (is (nil? (drawing/bond doc 6121)))
        (is (nil? (selection/bond-at doc [202 91] 0.35)))))))

(deftest batch-weighted-double-strokes-match-the-native-widths-and-gap
  (let [name "selected-bond-weights"
        document (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
        [_ primary secondary] (native-polygons (str "test/fixtures/native/" name ".svg"))
        strokes (drawing/bond-primitives (drawing/bond document 8))
        vertical-bounds (fn [polygon]
                          (let [ys (map second polygon)]
                            [(apply min ys) (apply max ys)]))
        bounds (fn [[tag {:keys [y1 stroke-width]} :as stroke]]
                 (if (= :line tag)
                   [(- y1 (/ stroke-width 2)) (+ y1 (/ stroke-width 2))]
                   (vertical-bounds (first (shape-polygons stroke)))))]
    (doseq [[expected actual] (map vector (map vertical-bounds [primary secondary]) (map bounds strokes))
            [a b] (map vector expected actual)]
      (is (< (abs (- a b)) 0.001)))))

(deftest a-native-margin-resave-restores-the-default-and-the-bond-overrides
  (let [root "test/fixtures/native/uniform-label-margins"
        document (cdxml/read (fs/readFileSync (str root ".cdxml") "utf8"))
        native (native-bond-strokes (str root ".svg"))
        bonds (sort (keys (:bonds document)))]
    (is (= 2 (count bonds)))
    (is (= (:margin m/reference-style) (get-in document [:style :margin])))
    (is (= [3.25 3.25] (mapv #(get-in document [:bonds % :style :margin]) bonds)))
    (doseq [id bonds line (rendered-lines document id)]
      (is (< (endpoint-error line (:ends (closest-stroke native line))) 0.08)))))

(deftest native-carbonyl-junction
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/reference-style-lactic-acid.cdxml" "utf8"))
        target "test/fixtures/native/reference-style-lactic-acid.svg"
        native (native-bond-strokes target)
        corner (nth (first (drop 2 (native-polygons target))) 1)
        join (drawing/outside-bond-join document 4)
        joint-tip (mapv js/parseFloat (str/split (second (str/split (get-in join [1 :points]) #"\s+")) #","))]
    (is (< (v/distance joint-tip corner) 0.001))
    (doseq [[from :as line] (rendered-lines document 10)]
      (let [native-end (apply min-key #(v/distance from %) (:ends (closest-stroke native line)))]
        (is (< (v/distance from native-end) 0.001)
            (str "The centred carbonyl stroke reaches its diagonal bond at " native-end))))))

(deftest native-centred-double-joins-a-solid-wedge
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/stereo-controls.cdxml" "utf8"))
        native (native-bond-strokes "test/fixtures/native/stereo-controls.svg")]
    (doseq [line (rendered-lines document 49)]
      (is (< (endpoint-error line (:ends (closest-stroke native line))) 0.001)))))

(deftest native-bond-contour-geometry
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/bond-contours.cdxml" "utf8"))
        native (native-bond-strokes "test/fixtures/native/bond-contours.svg")
        comparisons (for [[id bond] (:bonds document) :when (#{2 3} (:order bond))
                          [i stroke] (map-indexed vector (rendered-strokes document id))
                          :when (or (= 3 (:order bond)) (= 1 i))
                          :let [line (:ends stroke) match (closest-stroke native line) [a b] (m/ends bond)
                                labelled? (or (seq (drawing/atom-runs document a)) (seq (drawing/atom-runs document b)))]]
                      {:bond id :labelled? (boolean labelled?) :error (endpoint-error line (:ends match))
                       :width-error (abs (- (:width match) (:width stroke)))})]
    (is (= 11 (count comparisons)))
    (doseq [comparison comparisons]
      (is (< (:error comparison) (if (:labelled? comparison) 0.1 0.01)) (str comparison))
      (is (< (:width-error comparison) 0.001) (str comparison)))
    (is (= :dash (get-in document [:bonds 125 :display2])))
    (is (= 1.5 (get-in document [:bonds 125 :order])))))

(deftest native-source-flags-survive-unrelated-edits
  (let [document (-> (fs/readFileSync "test/fixtures/transfer/bond-contours-input.cdx") cdx/read chemdraw/read)]
    (doseq [[id code side] [[101 1 -1] [102 2 1] [103 257 -1] [104 258 1]]]
      (let [edited (assoc-in document [:bonds id :style :line-width] 1.25)
            tree (chemdraw/write edited)
            object (first (filter #(= id (:id %)) (tree-seq #(seq (:children %)) :children tree)))]
        (is (= side (get-in document [:bonds id :double-side])))
        (is (= code (chemdraw/number-prop object 0x603 -1)))
        (is (= 1.25 (chemdraw/coord-prop object 0x807 -1)))))
    (is (= :dash (get-in document [:bonds 125 :display2])))
    (is (= 2 (get-in document [:bonds 125 :order])))
    (is (some #(.includes % "preserve their bond orders") (cdxml/export-warnings document)))))

(deftest dashed-double-transfer-preserves-order-and-respects-native-edits
  (doseq [[primary secondary] [[:solid :dash] [:bold :dash] [:dash nil] [:dash :solid] [:dash :dash]]]
    (let [document (-> m/blank (m/add-atom [40 60]) first (m/add-atom [60 60]) first
                       (m/connect 1 2 (cond-> {:order 2 :display primary} secondary (assoc :display2 secondary))))
          properties #(select-keys (get-in % [:bonds 3]) [:order :display :display2])
          tree (chemdraw/write-for-transfer document)
          restored (chemdraw/read (cdx/read (cdx/write tree)))
          path (get-in restored [:bonds 3 :cdx-path])
          native (get-in tree path)
          changed-in-native (assoc-in tree (into path [:properties 0x600]) (cdx/bytes 128 2))
          cleared (update-in restored [:bonds 3] #(-> % (assoc :display :solid) (dissoc :display2)))]
      (is (bond-display/projected? tree))
      (is (= 2 (chemdraw/number-prop native 0x600 1)))
      (is (not-any? #{1} (map #(chemdraw/number-prop native % 0) [0x601 0x602])))
      (is (= (properties document) (properties restored)
             (properties (cdxml/read (cdxml/write-for-transfer document)))))
      (is (= 1.5 (:order (properties (chemdraw/read changed-in-native)))))
      (is (not-any? #{:dash} (vals (properties (chemdraw/read changed-in-native)))))
      (is (not (bond-display/projected? (chemdraw/write-for-transfer cleared))))
      (is (= {:order 2 :display :solid}
             (properties (cdxml/read (cdxml/write-for-transfer cleared)))))))
  (let [document (-> m/blank (m/add-atom [40 60]) first (m/add-atom [60 60]) first
                     (m/connect 1 2 {:order 1.5 :display2 :dash}))
        tree (chemdraw/write-for-transfer document)]
    (is (not (bond-display/projected? tree)))
    (is (= {:order 1.5 :display2 :dash}
           (select-keys (get-in (chemdraw/read tree) [:bonds 3]) [:order :display2])))))

(deftest stretched-multiple-bond-spacing-survives-chemical-export
  (let [document (-> m/blank (m/add-atom [20 20]) first (m/add-atom [40 20]) first
                     (m/add-atom [20 50]) first (m/add-atom [40 50]) first
                     (m/connect 1 2 {:order 2}) (m/connect 3 4 {:order 3}))
        stretch #(m/transform-selection % #{[:nodes 2] [:nodes 4]} (fn [point] (v/translate point [27 0])))
        stretched (stretch document)
        xml (cdxml/write-for-transfer stretched)
        resaved [(cdxml/read xml) (-> stretched chemdraw/write-binary cdx/read chemdraw/read)
                 (-> document cdxml/write-for-transfer cdxml/read stretch chemdraw/write-binary cdx/read chemdraw/read)]
        native-edit (cdxml/read (str/replace-first xml "BondSpacing=\"7.7\"" "BondSpacing=\"21\""))]
    (doseq [drawing (cons stretched resaved)
            id [5 6]
            :let [bond (get-in drawing [:bonds id])
                  gap (drawing/bond-separation document (get-in document [:bonds id]))]]
      (is (= 47 (m/bond-length drawing bond)))
      (is (= (/ gap 47) (get-in bond [:style :bond-spacing])))
      (is (< (abs (- gap (drawing/bond-separation drawing bond))) 1e-8)))
    (is (str/includes? xml "BondSpacing=\"7.7\""))
    (is (= 0.21 (get-in native-edit [:bonds 5 :style :bond-spacing])))
    (let [cleared (-> (first resaved) (update-in [:bonds 5 :style] dissoc :bond-spacing)
                      cdxml/write-for-transfer cdxml/read)]
      (is (nil? (get-in cleared [:bonds 5 :style :bond-spacing]))))))

(deftest native-re-save-retains-the-precise-percentage-on-a-scaled-reaction
  (let [document (-> (fs/readFileSync "test/fixtures/native/relative-spacing-native-resave.cdx")
                     cdx/read chemdraw/read)
        doubles (filter #(= 2 (:order %)) (vals (:bonds document)))
        captions (filter #(= :text (:kind %)) (vals (:objects document)))]
    (is (= 17 (count (:nodes document)) (count (:bonds document))))
    (is (= 2 (count (mapcat val (:schemes document)))))
    (is (= ["Heat" "Pd/C"] (sort (map :text captions))))
    (is (= 3 (count doubles)))
    (doseq [bond doubles]
      (is (< (abs (- (/ 0.18 1.1) (get-in bond [:style :bond-spacing]))) 1e-12))
      (is (< (abs (- (* 14.3984375 0.18) (drawing/bond-separation document bond))) 0.00001)))))

(deftest native-point-spacing-contours-document-the-transfer-discrepancy
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/bond-style-edits-input.cdxml" "utf8"))
        native (native-bond-strokes "test/fixtures/native/absolute-spacing.svg")
        offsets (fn [strokes]
                  (map (fn [[a b]] (abs (- a b)))
                       (partition 2 1 (sort (map #(second (apply midpoint (:ends %))) strokes)))))]
    (doseq [[id authored width gaps] [[101 2.25 0.75 [1.875]] [103 5.5 1.25 [3.125]]
                                      [124 5.5 1.25 [7.2 7.2]] [125 5.5 1.25 [3.125]]]
            :let [strokes (rendered-strokes input id)
                  matches (map #(closest-stroke native (:ends %)) strokes)
                  measured (offsets matches)]]
      (is (= (count gaps) (count measured)))
      (is (= (count strokes) (count (distinct matches))))
      (is (every? #(< (abs (- width (:width %))) 0.001) matches))
      (is (every? #(< (abs (- authored %)) 0.005) (offsets strokes)))
      (is (every? #(< % 0.005) (map #(abs (- %1 %2)) gaps measured))))))

(deftest browser-point-gap-export-matches-the-native-stroke-contours
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/point-spacing-export.cdxml" "utf8"))
        native (native-bond-strokes "test/fixtures/native/point-spacing-export.svg")]
    (doseq [[id count-strokes width] [[3 2 0.75] [6 2 0.75] [9 2 1.25] [12 3 1.25]]
            :let [strokes (rendered-strokes input id)
                  paired (map #(vector % (closest-stroke native (:ends %))) strokes)]]
      (is (= count-strokes (count strokes) (count (distinct (map second paired)))))
      (doseq [[expected actual] paired]
        (is (< (endpoint-error (:ends expected) (:ends actual)) 0.007))
        (is (< (abs (- (:width actual) width)) 0.001))))))

(deftest native-resaves-retain-the-batch-dimensions-on-a-two-step-route
  (let [root "test/fixtures/native/selected-bond-dimensions"
        xml (cdxml/read (fs/readFileSync (str root ".cdxml") "utf8"))
        cdx (chemdraw/read (cdx/read (fs/readFileSync (str root ".cdx"))))
        polygons (vec (native-polygons (str root ".svg")))
        near? (fn [a b] (< (abs (- a b)) 0.002))
        band (fn [id points]
               (let [[a b] (map #(get-in xml [:nodes % :pos]) (m/ends (get-in xml [:bonds id])))
                     [u v] (v/normalize (v/rotate-degrees (v/displacement a b) 90) 1)
                     values (map (fn [[x y]] (+ (* u x) (* v y))) points)]
                 [(apply min values) (apply max values)]))
        [outer inner single] (map band [7 7 19] (map polygons [0 1 9]))]
    (doseq [document [xml cdx]]
      (is (= 17 (count (:bonds document))))
      (is (= 2 (count (mapcat val (:schemes document)))))
      (doseq [id [7 19]
              :let [style (get-in document [:bonds id :style])]]
        (is (near? 1.45 (:line-width style)))
        (is (near? 2.4 (:bond-spacing-abs style))))
      (is (some #(str/includes? % "point gaps fall outside ChemDraw") (chemdraw/export-warnings document))))
    (doseq [[low high] [outer inner single]]
      (is (near? 1.45 (- high low))))
    ;; ChemDraw enforces a 2.5× line-width minimum on the painted double-bond gap.
    (is (near? 3.625 (* 0.5 (abs (reduce + (map - outer inner))))))))

(deftest native-projected-bold-strokes-keep-their-painted-width
  (let [root "test/fixtures/native/bold-fused-route"
        document (cdxml/read (fs/readFileSync (str root ".cdxml") "utf8"))
        bonds (sort-by (comp :z-order val) (:bonds document))
        polygons (native-polygons (str root ".svg"))]
    (doseq [[[id bond] polygon] (map vector bonds polygons)]
      (let [[a b] (map #(get-in document [:nodes % :pos]) (m/ends bond))
            normal (v/normalize (v/rotate-degrees (v/displacement a b) 90) 1)
            edges (map #(v/inner-product % normal) polygon)
            native (- (apply max edges) (apply min edges))
            [{:keys [width]}] (rendered-strokes document id)]
        (is (< (abs (- native width)) 0.012) (str "Stroke width at bond " id))))))

(deftest private-reference-offset-bonds
  (when-let [source (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (when-let [svg (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (cdxml/read (fs/readFileSync source "utf8")) native (native-bond-strokes svg)
            comparisons (for [[id bond] (:bonds document)
                              :when (and (= 2 (:order bond)) (not (zero? (drawing/double-side document bond)))
                                     (not (and (nil? (:double-side bond)) (drawing/aldehyde-side document (m/ends bond)))))
                              :let [[a b] (m/ends bond) line (second (rendered-lines document id))
                                    labelled? (or (seq (drawing/atom-runs document a)) (seq (drawing/atom-runs document b)))]]
                          {:bond id :labelled? (boolean labelled?) :error (endpoint-error line (:ends (closest-stroke native line)))})
            plain (remove :labelled? comparisons) labelled (filter :labelled? comparisons)]
        (is (= 81 (count plain)))
        (is (= 5 (count labelled)))
        (println "Reference offset doubles:" (count plain) "unlabelled; largest endpoint difference" (reduce max 0 (map :error plain))
                 "pt;" (count labelled) "labelled; largest" (reduce max 0 (map :error labelled)) "pt")
        (is (every? #(< (:error %) 0.01) plain) (str (filter #(>= (:error %) 0.01) plain)))
        (is (every? #(< (:error %) 0.1) labelled) (str labelled))))))

(deftest private-reference-mixed-colour-double-joins
  (when-let [source (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (when-let [svg (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (cdxml/read (fs/readFileSync source "utf8"))
            outlines (for [[id bond] (:bonds document)
                           [_ attributes :as shape] (drawing/bond-primitives (drawing/bond document id))
                           :when (:data-joined-bond attributes)]
                       {:id id :order (:order bond 1) :colour (:fill attributes) :points (first (shape-polygons shape))})
            native (memoize (fn [colour]
                              (vec (native-polygons svg #(= (str/lower-case colour) (str/lower-case (.getAttribute % "fill")))))))
            measured (vec (for [{:keys [id order colour points]} outlines :when (= 2 order)
                                :let [peer (into #{} (comp (remove #(= colour (:colour %))) (mapcat :points)) outlines)
                                      contours (native colour)
                                      {:keys [path]} (first (polygon-matches [points] contours))]
                                corner (filter peer points)]
                            [id (apply min (map #(v/distance corner %) (contours path)))]))
            largest (reduce max 0 (map second measured))]
        (println "Reference mixed-colour double joins:" (count measured) "corners; largest difference" largest "pt")
        (is (= 26 (count measured)))
        (is (= 13 (count (distinct (map first measured)))))
        (is (< largest 0.01) (str (filter #(>= (second %) 0.01) measured)))))))

(deftest acyclic-double-placement-follows-visible-branches
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/branched-double-placement.cdxml" "utf8"))
        side (fn [doc id] (drawing/double-side doc (get-in doc [:bonds id])))
        reversed (update-in document [:bonds 11 :ends] #(vec (reverse %)))
        reflected (m/transform-selection document #{} (fn [[x y]] [x (- 136 y)]))
        explicit (assoc-in document [:bonds 11 :double-side] 0)
        [main short] (rendered-lines document 11)]
    (is (= [1 0 1 1] (mapv #(side document %) [11 111 211 311])))
    (is (= -1 (side reversed 11) (side reflected 11)))
    (is (zero? (side explicit 11)))
    (is (= (mapv #(get-in document [:nodes % :pos]) [1 2]) main))
    (is (every? #(> (second %) (second (first main))) short))
    (is (< (first (first main)) (first (first short)) (first (second short)) (first (second main))))
    (is (< (endpoint-error short (second (rendered-lines reversed 11))) 1e-8))
    (let [[[start end]] (rendered-lines document 211)
          [[p q]] (rendered-lines document 212)
          [[r s]] (rendered-lines document 213)]
      (is (< (v/distance-line-section p q start) 1e-8))
      (is (< (v/distance-line-section r s end) 1e-8)))))

(deftest labelled-acyclic-double-keeps-its-single-unlabelled-junction-connected
  (let [document (-> (assoc m/blank :nodes {1 {:pos [-7 -12]} 2 {:pos [0 0]}
                                           3 {:pos [14 0] :elem :N} 4 {:pos [21 12]}})
                     (m/connect 1 2) (m/connect 2 3 {:order 2}) (m/connect 3 4))
        bond-id 6
        side #(drawing/double-side % (get-in % [:bonds bond-id]))
        without-label (assoc-in document [:nodes 3 :elem] :C)]
    (is (= -1 (side without-label)))
    (is (= -1 (side document)))
    (is (= 1 (side (m/edit-bond document bond-id {:double-side 1}))))
    (let [[[start] [inset]] (rendered-lines document bond-id)]
      (is (= [0 0] start))
      (is (pos? (first inset)))
      (is (neg? (second inset))))
    (let [[upper lower] (rendered-lines (m/edit-bond document bond-id {:double-side 0}) bond-id)]
      (is (< (second (second upper)) 0 (second (second lower))))
      (is (< (abs (+ (second (second upper)) (second (second lower)))) 1e-8)))))

(deftest zigzag-double-keeps-one-continuous-backbone
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/alkyl-chain-double.cdxml" "utf8"))
        document (-> source (construction/change-bond 5 {:order 1}) (construction/change-bond 5 {:order 2}))
        native (native-bond-strokes "test/fixtures/native/alkyl-chain-double.svg")
        reversed (update-in document [:bonds 5 :ends] #(vec (reverse %)))
        [[main-start main-end :as main] secondary] (rendered-lines document 5)
        [[p q]] (rendered-lines document 3)
        [[r s]] (rendered-lines document 7)
        [other-main other-secondary] (rendered-lines reversed 5)
        ;; Exercise the export path of both a new bond and a bond with source metadata.
        ends (get-in document [:bonds 5 :ends])
        fresh (apply m/connect (update document :bonds dissoc 5) (concat ends [{:order 2}]))
        fresh-id (dec (m/next-id fresh))
        edited (construction/change-bond document 5 {:display2 :solid})]
    (is (< (v/distance-line-section p q main-start) 1e-8))
    (is (< (v/distance-line-section r s main-end) 1e-8))
    (is (< (endpoint-error main other-main) 1e-8))
    (is (< (endpoint-error secondary other-secondary) 1e-8))
    (is (< (endpoint-error secondary (:ends (closest-stroke native secondary))) 0.01))
    (doseq [[doc id] [[fresh fresh-id] [edited 5]]
            reopened [(-> doc cdxml/write cdxml/read)
                      (-> doc chemdraw/write cdx/write cdx/read chemdraw/read)]]
      (is (nil? (get-in reopened [:bonds id :double-side])))
      (is (= -1 (drawing/double-side reopened (get-in reopened [:bonds id]))))
      (doseq [[expected actual] (map vector (rendered-lines doc id) (rendered-lines reopened id))]
        (is (< (endpoint-error expected actual) 0.001))))))

(deftest acyclic-doubles-across-branch-counts-and-angles
  (let [angles [-150 -110 -45 0 45 110 150 180]
        branches (concat [[]] (map vector angles)
                         (for [a angles b angles :when (< a b)] [a b]))
        project (fn [from deg] (v/translate from (v/rotate-degrees [12 0] deg)))
        side-of (fn [angle]
                  (cond (= angle 180) 0 (neg? angle) 1 (pos? angle) -1 :else 0))
        a [0 0] b [14.4 0]
        side #(drawing/double-side % (get-in % [:bonds 11]))]
    (doseq [left branches right branches]
      (let [directions (concat (map #(vector 1 a %) left) (map #(vector 2 b %) right))
            nodes (into {1 {:pos a} 2 {:pos b}} (map-indexed (fn [i [_ from angle]] [(+ 3 i) {:pos (project from angle)}]) directions))
            graph (assoc m/blank :nodes nodes :bonds {11 {:nodes #{1 2} :ends [1 2] :order 2}})
            document (reduce (fn [doc [i [end]]] (m/connect doc end (+ 3 i))) graph (map-indexed vector directions))
            placement (side document)
            reversed (update-in document [:bonds 11 :ends] #(vec (reverse %)))
            mirror (m/transform-selection document #{} (fn [[x y]] [x (- y)]))
            [[p q :as main] [r s :as secondary]] (rendered-lines document 11)
            spacing (drawing/bond-separation document (get-in document [:bonds 11]))
            [left-side] (map side-of left)
            [right-side] (map side-of right)
            tie? (:axial-tie? (drawing/automatic-double-placement document (get-in document [:bonds 11])))]
        (is (= placement (- (side reversed))
               (if tie? (side mirror) (- (side mirror)))))
        (is (every? js/Number.isFinite (mapcat identity [p q r s])))
        (is (< (abs (- spacing (abs (- (second p) (second r))))) 1e-7))
        (if (zero? placement)
          (is (< (abs (+ (second p) (second r))) 1e-7))
          (is (= [a b] main)))
        (when (and (= 1 (count left) (count right)) (not (zero? left-side)) (not (zero? right-side)))
          (is (= left-side placement)))
        (is (< (endpoint-error secondary (nth (rendered-lines reversed 11) (if (zero? placement) 0 1))) 1e-7)
            (str "Reversing the drawn bond changes the second stroke at " [left right]))))))

(deftest a-straight-single-stroke-keeps-an-axial-double-stroke
  (let [document (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0.004]}
                                           3 {:pos [28 0.008]} 4 {:pos [42 0.011]}})
                     (m/connect 1 2) (m/connect 2 3 {:order 2}) (m/connect 3 4))
        id 6
        placement (fn [doc] (drawing/automatic-double-placement doc (get-in doc [:bonds id])))
        reversed (assoc-in document [:bonds id :ends] [3 2])
        [main secondary] (rendered-lines document id)
        labelled (-> document (assoc-in [:nodes 2 :label-visibility] :show)
                              (assoc-in [:nodes 3 :label-visibility] :show))
        cumulene (-> document (assoc-in [:bonds 5 :order] 2) (assoc-in [:bonds 7 :order] 2))
        manual (assoc-in document [:bonds id :double-side] 0)]
    (is (= {:side 1 :write-side? true :axial-tie? true} (placement document)))
    (is (= {:side -1 :write-side? true :axial-tie? true} (placement reversed)))
    (is (= [[14 0.004] [28 0.008]] main))
    (is (< (endpoint-error secondary (second (rendered-lines reversed id))) 1e-8))
    (is (= 0 (drawing/double-side labelled (get-in labelled [:bonds id]))))
    (is (= 0 (drawing/double-side cumulene (get-in cumulene [:bonds id]))))
    (is (= 0 (drawing/double-side manual (get-in manual [:bonds id]))))
    (let [reflected (arrange/reflect document (m/all-items document) :y)]
      (is (= -1 (get-in reflected [:bonds id :double-side])))
      (is (< (endpoint-error secondary (second (rendered-lines (arrange/reflect reflected (m/all-items reflected) :y) id))) 1e-8)))))

(deftest terminal-alkene-matches-the-native-chain-junction
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/terminal-alkene.cdxml" "utf8"))
        native (native-bond-strokes "test/fixtures/native/terminal-alkene.svg")
        id 18
        reversed (update-in document [:bonds id :ends] #(vec (reverse %)))
        [axial inset] (rendered-lines document id)
        joined (-> (m/edit-bond document id {:order 1}) (construction/change-bond id {:order 2}))]
    (is (= axial (mapv #(get-in document [:nodes % :pos]) [15 17])))
    (is (= (first axial) (second (first (rendered-lines document 16)))))
    (is (some? (drawing/outside-bond-join document 15)))
    (is (= [axial inset] (rendered-lines joined id)))
    (doseq [[line reverse-line] (map vector [axial inset] (rendered-lines reversed id))]
      (is (< (endpoint-error line reverse-line) 1e-8))
      (is (< (endpoint-error line (:ends (closest-stroke native line))) 0.01)))))

(deftest double-bonds-between-two-forks-match-native-axial-strokes
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/alkene-edit-matrix.cdxml" "utf8"))
        reference "test/fixtures/native/alkene-edit-matrix.svg"
        outlines (native-polygons reference)
        strokes (native-bond-strokes reference)]
    (doseq [id [1190 1290]
            :let [bond (get-in document [:bonds id])
                  [a b] (m/ends bond)
                  [axial inset] (rendered-lines document id)
                  edited (-> (m/edit-bond document id {:order 1}) (construction/change-bond id {:order 2}))]]
      (is (= 3 (count (m/neighbours document a)) (count (m/neighbours document b))))
      (is (= axial (mapv #(get-in document [:nodes % :pos]) (m/ends bond))))
      (is (= -1 (drawing/double-side document bond)))
      (is (= [axial inset] (rendered-lines edited id)))
      ;; ChemDraw bevels both ends of the axial outline at the forks.
      (is (some (fn [outline]
                  (every? (fn [point] (some #(< (v/distance % point) 0.012) outline)) axial))
                outlines))
      (is (< (endpoint-error inset (:ends (closest-stroke strokes inset))) 0.012))
      (doseq [reopened [(-> edited cdxml/write cdxml/read)
                       (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]]
        (is (nil? (get-in reopened [:bonds id :double-side])))
        (doseq [[expected actual] (map vector [axial inset] (rendered-lines reopened id))]
          (is (< (endpoint-error expected actual) 0.001)))))))

(deftest tilted-terminal-double-strokes-clear-their-isotope-label
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/tilted-terminal-doubles.cdxml" "utf8"))
        sheet "test/fixtures/native/tilted-terminal-doubles.svg"
        native (native-bond-strokes sheet)
        svg (xml/parse (fs/readFileSync sheet "utf8"))
        texts (array-seq (.getElementsByTagName svg "text"))
        path (.item (.getElementsByTagName svg "path") 0)
        [tx ty] (take-last 2 (path-numbers (.getAttribute path "transform")))]
    (doseq [[bond-id label-id glyph-index] [[14 12 0] [24 22 2] [34 32 4] [64 62 10]]]
      (let [strokes (rendered-lines document bond-id)
            label (drawing/label-layout document label-id)
            [px py] (take-last 2 (path-numbers (.getAttribute (nth texts glyph-index) "transform")))
            expected-label [(+ px (- tx)) (+ py (- ty))]
            [x y] (:pos label)
            script-y (- y (/ (typography/cap-height (:style label) {:text "H"}) 2))
            ;; ChemDraw enforces a minimum gap on the short control.
            tolerance (if (= 24 bond-id) 0.06 0.016)
            errors (mapv #(endpoint-error % (:ends (closest-stroke native %))) strokes)]
        (is (= 2 (count strokes)) (str bond-id))
        (is (< (v/distance expected-label [x script-y]) tolerance) (str bond-id))
        (is (every? #(< % 0.36) errors) (str bond-id " " errors))))))

(deftest a-terminal-nitrile-label-keeps-all-three-strokes-visible
  (doseq [stroke-style [nil {:bond-spacing-abs 3.2}]]
    (let [document (assoc m/blank
                          :nodes {1 {:pos [100 86]} 2 {:elem :N :pos [114.3984375 86]} 3 {:pos [93 73.5]}}
                          :bonds {4 (cond-> {:nodes #{1 2} :ends [1 2] :order 3}
                                      stroke-style (assoc :style stroke-style))
                                  5 {:nodes #{1 3} :ends [1 3] :order 1}})
          atom (assoc (get-in document [:nodes 2]) :isotope 15)
          unspaced (m/edit-atom document 2 atom)
          drafted (editor/edit-atom-label document 2 atom {:isotope 15})
          spacing #(drawing/bond-separation % (get-in % [:bonds 4]))
          lengths #(map (partial apply v/distance) (rendered-lines % 4))]
      (is (or (< (count (lengths unspaced)) 3) (< (reduce min (lengths unspaced)) (spacing document))))
      (is (= 3 (count (lengths drafted))))
      (is (every? #(>= % 5.4) (lengths drafted)))
      (is (< (abs (- (spacing document) (spacing drafted))) 1e-8))
      (is (= (rendered-lines document 5) (rendered-lines drafted 5)))
      (is (= 86 (get-in drafted [:nodes 2 :pos 1]))))))

(deftest native-straight-alkenes-show-the-same-axial-strokes
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/straight-backbone-doubles.cdxml" "utf8"))
        native (native-bond-strokes "test/fixtures/native/straight-backbone-doubles.svg")
        lines (mapcat #(rendered-lines document %) (keys (:bonds document)))]
    (is (= 9 (count lines) (count native)))
    (doseq [line lines]
      (is (< (endpoint-error line (:ends (closest-stroke native line))) 0.006)))))

(deftest automatic-double-position-retains-the-native-offset-and-the-editor-setting
  (let [document (-> (assoc m/blank :nodes {1 {:pos [50 80]} 2 {:pos [62 87]}
                                           3 {:pos [74 80]} 4 {:pos [86 87]}})
                     (m/connect 1 2) (m/connect 2 3 {:order 2}) (m/connect 3 4))
        target [:bonds 6]
        id (second target)
        side (drawing/double-side document (get-in document target))
        xml (cdxml/write-for-transfer document)
        tree (chemdraw/write-for-transfer document)
        record #(get-in %1 (get-in %2 (conj target :cdx-path)))
        saved-bond (record tree (chemdraw/read tree))
        saved-side #(get-in % (conj target :double-side))
        native-xml (cdxml/read xml)
        binary (fn [doc] (chemdraw/read (cdx/read (chemdraw/write-binary doc))))
        fixed (m/edit-bond native-xml id {:double-side side})
        joined (update native-xml :bonds dissoc 7)
        native-centred (cdxml/read (str/replace xml #"DoublePosition=\"(?:Left|Right)\"" "DoublePosition=\"Center\""))
        native-moved (cdxml/read (str/replace xml #"p=\"50 80\"" "p=\"50 94\""))]
    (is (#{-1 1} side))
    (is (= side (double-position/read-side saved-bond)))
    (is (= 1 (count (filter #(double-position/tag-bytes? (get-in % [:properties 0x8])) (:children saved-bond)))))
    (doseq [reopened [native-xml (binary document) (cdxml/read (cdxml/write-for-transfer native-xml))]]
      (is (nil? (saved-side reopened)))
      (is (= (rendered-lines document id) (rendered-lines reopened id))))
    (is (= side (saved-side (binary fixed))))
    (let [reopened (binary joined)
          source (record (get-in reopened [:cdx-source :tree]) reopened)]
      (is (nil? (double-position/read-side source)))
      (is (not-any? #(double-position/tag-bytes? (get-in % [:properties 0x8])) (:children source))))
    (is (= 0 (saved-side native-centred)))
    (is (= side (saved-side native-moved)))))

(deftest automatic-double-position-survives-both-native-saves
  (let [root "test/fixtures/native/automatic-butene"
        native (native-bond-strokes (str root ".svg"))
        xml (cdxml/read (fs/readFileSync (str root ".cdxml") "utf8"))
        binary (chemdraw/read (cdx/read (fs/readFileSync (str root ".cdx"))))]
    (doseq [document [xml binary]]
      (let [bond (get-in document [:bonds 5])
            lines (mapcat #(rendered-lines document %) (keys (:bonds document)))]
        (is (nil? (:double-side bond)))
        (is (= -1 (drawing/double-side document bond)))
        (is (= 4 (count lines) (count native)))
        (doseq [line lines]
          (is (< (endpoint-error line (:ends (closest-stroke native line))) 0.012)))))))

(deftest private-reference-centred-carbonyls
  (when-let [source (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (when-let [svg (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (cdxml/read (fs/readFileSync source "utf8"))
            native (native-bond-strokes svg)
            centred (for [[id bond] (:bonds document)
                          :let [[a b] (m/ends bond)]
                          :when (and (= 2 (:order bond)) (nil? (:double-side bond))
                                     (or (= :O (get-in document [:nodes a :elem]))
                                         (= :O (get-in document [:nodes b :elem])))
                                     (zero? (drawing/double-side document bond)))]
                      id)
            errors (for [id centred
                         {:keys [ends width]} (rendered-strokes document id)]
                     (reduce min js/Infinity (for [stroke native :when (< (abs (- width (:width stroke))) 0.04)]
                                               (endpoint-error ends (:ends stroke)))))]
        (is (= 36 (count centred)))
        (is (= 72 (count errors)))
        (is (< (reduce max 0 errors) 0.09))))))

(deftest ring-inner-strokes-match-native-endpoints
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/constructed-rings.cdxml" "utf8"))
        native (native-bond-lines "test/fixtures/native/constructed-rings.svg")
        comparisons (for [[id bond] (:bonds document) :when (= 2 (:order bond))
                          :let [line (second (rendered-lines document id))
                                center (apply midpoint line)
                                closest (apply min-key #(v/distance center (apply midpoint %)) native)]]
                      {:bond id :error (endpoint-error line closest)})
        largest (reduce max 0 (map :error comparisons))]
    (is (= 7 (count comparisons)))
    (println "Native ring double bonds:" (count comparisons) "inner strokes; largest endpoint difference" largest "pt")
    (is (< largest 0.01) (str comparisons))))

(deftest shared-double-stroke-stays-inside-the-alternating-ring
  (let [fixture "test/fixtures/native/ring-picker-fusion"
        document (cdxml/read (fs/readFileSync "test/fixtures/transfer/ring-picker-fusion.cdxml" "utf8"))
        xml (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))
        binary (chemdraw/read (cdx/read (fs/readFileSync (str fixture ".cdx"))))
        independent (native-bond-strokes (str fixture ".svg"))
        [_ expected] (rendered-lines document 11)
        native (:ends (closest-stroke independent expected))
        manual (assoc-in document [:bonds 11 :double-side] 1)]
    (doseq [drawing [document xml binary]]
      (let [[axial inner] (rendered-lines drawing 11)
            [incoming outgoing] (first (vals (:schemes drawing)))
            error (endpoint-error native inner)]
        (is (> (second (first inner)) (second (first axial))))
        (is (< error 0.01) (str "Shared stroke endpoint difference: " error "pt"))
        (is (= 25 (count (:bonds drawing))))
        (is (= (:products incoming) (:reactants outgoing)))))
    (let [[axial inner] (rendered-lines manual 11)]
      (is (< (second (first inner)) (second (first axial)))))))

(deftest zoomed-fusion-centred-strokes-match-the-native-save
  (let [xml #(cdxml/read (fs/readFileSync % "utf8"))
        original (xml "test/fixtures/transfer/zoomed-fusion.cdxml")
        saved (xml "test/fixtures/native/zoomed-fusion.cdxml")
        native (native-bond-strokes "test/fixtures/native/zoomed-fusion.svg")]
    (doseq [document [original saved]]
      (is (= 9 (count (:nodes document))))
      (is (= 10 (count (:bonds document))))
      (is (= 0 (get-in document [:bonds 11 :double-side])))
      (let [strokes (rendered-lines document 11)]
        (is (= 2 (count strokes)))
        (doseq [line strokes]
          (let [error (endpoint-error line (:ends (closest-stroke native line)))]
            (is (< error 0.004) (str "Centred fusion endpoint difference: " error "pt"))))))))

(deftest regular-ring-insets-follow-the-interior-angle
  (let [hexagon (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [30 0]} 3 {:pos [45 26]}
                                               4 {:pos [30 52]} 5 {:pos [0 52]} 6 {:pos [-15 26]}}
                       :bonds (into {} (map-indexed (fn [i [a b]] [(inc i) {:nodes #{a b} :ends [a b]}])
                                                  [[1 2] [2 3] [3 4] [4 5] [5 6] [6 1]])))
        [a b] (drawing/offset-bond-insets hexagon (get-in hexagon [:bonds 1]) 3.6 30)]
    (is (< (abs (- 2.0785 a)) 0.003))
    (is (< (abs (- a b)) 1e-8))))

(deftest aldehydes-join-the-adjacent-bond-with-an-axial-stroke
  (let [length (:bond-length m/reference-style)
        carbon [0 0]
        oxygen [length 0]
        branch (v/rotate-degrees oxygen -120)
        document (assoc m/blank :nodes {1 {:pos carbon} 2 {:pos oxygen :elem :O} 3 {:pos branch}}
                                :bonds {4 {:order 2 :nodes #{1 2} :ends [1 2]}
                                        5 {:nodes #{1 3} :ends [1 3]}})
        [[main-start main-end] [[x y] secondary-end]] (rendered-lines document 4)
        reversed (assoc-in document [:bonds 4 :ends] [2 1])
        explicit-centre (assoc-in document [:bonds 4 :double-side] 0)]
    (is (= 1 (drawing/double-side document (get-in document [:bonds 4]))))
    (is (= -1 (drawing/double-side reversed (get-in reversed [:bonds 4]))))
    (is (= 0 (drawing/double-side explicit-centre (get-in explicit-centre [:bonds 4]))))
    (is (= carbon main-start))
    (is (some? (drawing/outside-bond-join document 1)))
    (is (< (abs (- 1.4963 x)) 0.001))
    (is (< (abs (- (* 0.18 length) y)) 1e-9))
    (is (< (abs (- (first main-end) (first secondary-end))) 1e-9))
    (doseq [[a b] (map vector (rendered-lines document 4) (rendered-lines reversed 4))]
      (is (< (endpoint-error a b) 1e-9)))))

(deftest private-reference-aldehyde-strokes
  (when-let [source (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (when-let [target (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (cdxml/read (fs/readFileSync source "utf8"))
            native (vec (native-bond-strokes target))
            errors (vec (for [[id bond] (:bonds document)
                              :when (and (= 2 (:order bond)) (nil? (:double-side bond))
                                         (drawing/aldehyde-side document (m/ends bond)))
                              line (rendered-lines document id)
                              :let [match (closest-stroke native line)]]
                          [id (endpoint-error line (:ends match))]))
            largest (reduce max 0 (map second errors))]
        (is (= 30 (count errors)))
        (println "Reference aldehyde strokes:" (count errors) "largest endpoint difference" largest "pt")
        (is (< largest 0.085) (str (filter #(>= (second %) 0.085) errors)))))))

(deftest native-crossed-bonds-have-transparent-gaps
  (let [input "test/fixtures/transfer/crossing-control.cdxml"
        native (vec (native-polygons "test/fixtures/native/crossing-control.svg"))
        document (cdxml/read (fs/readFileSync input "utf8"))
        shapes (into {} (drawing/bond-artwork document))
        crossed [[110 2] [121 2] [130 4] [140 2]]
        straight [111 120 131 141]
        separated (m/transform-selection document #{[:bonds 111]} #(v/translate % [50 0]))
        packets (records (emf/write document))]
    (doseq [[id expected] crossed]
      (let [matches (polygon-matches (shape-polygons (shapes id)) native)]
        (is (= expected (count matches) (count (distinct (map :path matches)))))
        (is (every? #(< (:error %) 0.0005) matches) (str id ": " matches))))
    (is (every? #(empty? (shape-polygons (shapes %))) straight))
    (is (empty? (shape-polygons (get (into {} (drawing/bond-artwork separated)) 110))))
    (is (= 21 (get-in document [:bonds 120 :z-order])))
    (is (= 20 (get-in document [:bonds 121 :z-order])))
    (is (= 20 (get-in (-> document chemdraw/write cdx/write cdx/read chemdraw/read) [:bonds 121 :z-order])))
    (is (>= (count (filter #(= 62 (first %)) packets)) 10) "The clipped pieces remain filled vector paths.")))

(deftest hidden-native-bonds-keep-their-order-without-painting-or-cutting-a-crossing
  (let [base (-> (assoc m/blank :nodes {1 {:pos [50 50]} 2 {:pos [70 50]}
                                       3 {:pos [60 40]} 4 {:pos [60 60]}})
                 (m/connect 1 2) (m/connect 3 4 {:order 2 :hidden? true}))
        visible (update-in base [:bonds 6] dissoc :hidden?)
        in-xml #(-> % cdxml/write cdxml/read)
        in-binary #(-> % chemdraw/write-binary cdx/read chemdraw/read)]
    (doseq [document [base (in-xml base) (in-binary base)]]
      (is (= 2 (count (:bonds document))))
      (is (= 2 (get-in document [:bonds 6 :order])))
      (is (true? (get-in document [:bonds 6 :hidden?])))
      (is (empty? (drawing/bond-crossings document)))
      (is (= [5] (vec (keys (drawing/bond-artwork document)))))
      (is (nil? (selection/bond-at document [60 45] 0.1)))
      (is (= 5 (selection/bond-at document [60 50] 0.1))))
    (is (= 1 (count (drawing/bond-crossings (in-xml visible)))))
    (is (= 1 (count (drawing/bond-crossings (in-binary visible)))))))

(deftest merged-stereobond-ink-retains-crossing-cuts-and-hash-gaps
  (let [drawing (fn [cross-x]
                  (assoc m/blank
                         :nodes {1 {:pos [32 32]} 2 {:pos [50 32]}
                                 3 {:pos [23 17]} 4 {:pos [23 47]}
                                 5 {:pos [cross-x 26]} 6 {:pos [cross-x 38]}}
                         :bonds {7 {:ends [1 2] :nodes #{1 2}}
                                 8 {:ends [1 3] :nodes #{1 3}}
                                 9 {:ends [1 4] :nodes #{1 4} :display :hash}
                                 10 {:ends [5 6] :nodes #{5 6}}}))
        distant (drawing 45)
        near (drawing 32.28)
        joins (fn [document]
                (for [[tag attrs] (filter vector? (tree-seq coll? seq (drawing/structure document)))
                      :when (and (= :path tag) (:data-stereo-junction attrs))] attrs))
        counts (fn [document] (mapv #(count (re-seq #"M" (:d %))) (joins document)))
        hash-bars (fn [document] (shape-polygons (get (drawing/bond-artwork document) 9)))]
    (doseq [document [distant near]]
      (is (= #{[7 10]} (into #{} (map (juxt :under :over)) (drawing/bond-crossings document))))
      (is (= 8 (count (hash-bars document))))
      (is (nil? (selection/bond-at document [31.35 33.08] 0.01))))
    (is (= [2] (counts distant)) "The adjacent strokes share an outline and the distant cut leaves a separate piece")
    (is (= [2] (counts near)) "Keep the near crossing open")
    (let [joint (first (joins near))]
      (is (not= (:d (first (joins distant))) (:d joint))))))

(defn- junction-paths [document]
  (for [[tag attrs] (filter vector? (tree-seq coll? seq (drawing/structure document)))
        :when (and (= :path tag) (:data-stereo-junction attrs))]
    attrs))

(deftest acute-stereobond-junctions-have-a-finite-continuous-outline
  (doseq [display [:wedge :wedge-end :hash :hash-end]
          rotation [0 47 173]
          :let [centre [32 32]
                point (fn [length angle] (v/translate centre (v/rotate-degrees [length 0] (+ rotation angle))))
                hashed? (#{:hash :hash-end} display)
                document (-> (assoc m/blank :nodes {1 {:pos centre} 2 {:pos (point 8 0)}
                                                    3 {:pos (point 9 (if (= display :wedge) 9 22))}
                                                    4 {:pos (point 12 (if hashed? 180 205))}})
                             (m/connect 1 2)
                             (m/connect 1 3 (if hashed? {} {:display display}))
                             (m/connect 1 4 (if hashed? {:display display} {})))
                [path :as paths] (junction-paths document)
                outline (mapv vec (partition 2 (path-numbers (:d path ""))))]]
    (is (= 1 (count paths)) (str display " at " rotation "°"))
    (is (= 1 (count (re-seq #"M" (:d path "")))) (str display " at " rotation "° " (:d path)))
    (when (seq outline)
      (is (v/inside-polygon? (v/polygon-edges outline) centre))
      (is (< (apply max (map #(v/distance centre %) outline)) 13)))))

(deftest shallow-hashed-branches-leave-daylight-beside-the-joined-strokes
  (doseq [[display angle] [[:hash 18] [:hash-end 35]]
          rotation [0 71 183]
          :let [centre [32 32]
                point #(v/translate centre (v/rotate-degrees [14.4 0] (+ rotation %)))
                document (-> (assoc m/blank :nodes {1 {:pos centre} 2 {:pos (point 0)}
                                                    3 {:pos (point angle)} 4 {:pos (point 205)}})
                             (m/connect 1 2)
                             (m/connect 1 3 {:display display})
                             (m/connect 1 4))
                bars (shape-polygons (get (drawing/bond-artwork document) 6))
                separation (fn [p] (- (second (v/rotate-degrees (v/displacement centre p) (- rotation)))))]]
    (is (= 1 (count (junction-paths document))))
    (is (>= (count bars) 5))
    (is (every? #(< 0.52 (separation %)) (mapcat identity bars)) (str display " at " rotation "°"))))

(deftest a-hashed-wedge-clears-the-painted-edge-of-a-solid-wedge
  (doseq [[wedge hash angle] [[:wedge-end :hash 18] [:wedge :hash-end 35]
                             [:wedge :hash 18] [:wedge-end :hash-end 35]]
          rotation [0 71 183]
          :let [centre [32 32]
                point #(v/translate centre (v/rotate-degrees [14.4 0] (+ rotation %)))
                document (-> (assoc m/blank :nodes {1 {:pos centre} 2 {:pos (point 0)}
                                                    3 {:pos (point angle)} 4 {:pos (point 205)}})
                             (m/connect 1 2 {:display wedge})
                             (m/connect 1 3 {:display hash})
                             (m/connect 1 4))
                neighbours (concat (rendered-polygons document 5) (rendered-polygons document 7))
                bars (rendered-polygons document 6)]]
    (is (>= (count bars) 5))
    (is (not (polygon/padded-overlap? neighbours bars 0.08))
        (str wedge " with " hash " at " angle "°, rotated " rotation "°"))))

(deftest a-hashed-wedge-keeps-separate-bars-beside-multiple-strokes-and-hollow-wedges
  (doseq [neighbor [{:order 2 :double-side 0} {:order 2 :double-side -1}
                    {:order 2 :double-side 1} {:order 3} {:display :hollow-end}]
          hash [:hash :hash-end]
          angle [30 -30 60 -60]
          rotation [0 71 183]
          :let [centre [32 32]
                point (fn [degrees length]
                        (v/translate centre (v/rotate-degrees [length 0] (+ rotation degrees))))
                document (-> (assoc m/blank :nodes {1 {:pos centre} 2 {:pos (point 0 14.4)}
                                                    3 {:pos (point angle 18)} 4 {:pos (point 205 14.4)}})
                             (m/connect 1 2 neighbor)
                             (m/connect 1 3 {:display hash})
                             (m/connect 1 4))
                bars (rendered-polygons document 6)
                outlines (map second (mapcat #(crossings/ink % true)
                                             (drawing/bond-primitives (drawing/bond document 5))))
                description (str neighbor " with " hash " at " angle "°, rotated " rotation "°")]]
    (is (<= 3 (count bars)) description)
    (is (not-any? #(polygon/padded-overlap? [%] bars 0.07) outlines) description)
    (let [pitches (map (fn [[a b]] (v/distance (first a) (first b))) (partition 2 1 bars))]
      (is (every? #(< (abs (- (first pitches) %)) 1e-8) pitches) description))))

(deftest a-native-shallow-junction-reopens-with-distinct-hash-bars
  (let [root "test/fixtures/native/mixed-wedge-hash-junction"
        document (-> (fs/readFileSync (str root ".cdx")) cdx/read chemdraw/read)
        document-ink (group-by (comp :display val) (:bonds document))
        outline (fn [display]
                  (mapcat #(rendered-polygons document (key %)) (document-ink display)))
        neighbours (concat (outline :wedge-end) (outline :solid))
        bars (outline :hash)
        native (vec (native-polygons (str root ".svg")))
        native-neighbours [(first native) (peek native)]
        native-bars (subvec native 1 (dec (count native)))]
    (is (= 9 (count native-bars)))
    (is (= 2 (count (filter #(polygon/areas-overlap? native-neighbours [%]) native-bars))))
    (is (= 7 (count bars)))
    (is (not (polygon/padded-overlap? neighbours bars 0.08)))))

(deftest the-triple-bond-joins-at-its-centre-stroke
  (doseq [wedge [:wedge :wedge-end]
          display [:solid :bold]
          :let [centre [30 30]
                document (-> (assoc m/blank :nodes {1 {:pos [15 30]} 2 {:pos centre} 3 {:pos [44 40]}})
                             (m/connect 1 2 {:display wedge})
                             (m/connect 2 3 {:order 3 :display display}))
                triple #(drawing/bond-primitives (drawing/bond % 5))
                control (assoc-in document [:bonds 4 :display] :solid)
                [first-stroke middle last-stroke :as strokes] (triple document)
                [path :as paths] (junction-paths document)
                outline (mapv vec (partition 2 (path-numbers (:d path ""))))]]
    (is (= [:line :polygon :line] (mapv first strokes)))
    (is (= [first-stroke last-stroke] ((juxt first last) (triple control))))
    (is (= (get-in document [:style :line-width]) (get-in first-stroke [1 :stroke-width])))
    (is (true? (get-in middle [1 :data-joined-bond])))
    (is (= 1 (count paths) (count (re-seq #"M" (:d path "")))))
    (is (v/inside-polygon? (v/polygon-edges outline) centre))))

(deftest alkyne-junction-outlines-match-the-independent-chemdraw-export
  (let [native "test/fixtures/native/wedge-alkyne-junctions"
        source "test/fixtures/transfer/wedge-alkyne-junctions.cdxml"
        original (cdxml/read (fs/readFileSync source "utf8"))
        resaved (chemdraw/read (cdx/read (fs/readFileSync (str native ".cdx"))))
        outlines (polygon/union (native-polygons (str native ".svg")))
        rendered (fn [document]
                   (polygon/union (for [[_ shape] (drawing/bond-artwork document)
                                        primitive (drawing/bond-primitives shape)
                                        [_ outline] (crossings/ink primitive true)]
                                    outline)))
        difference (fn [outline nearby]
                     (apply max (map (fn [point]
                                       (apply min (map (fn [[a b]] (v/distance-line-section a b point))
                                                       (v/polygon-edges nearby))))
                                     outline)))
        distance #(max (difference %1 %2) (difference %2 %1))
        graph #(mapv (fn [[_ bond]] (select-keys bond [:ends :order :display])) (sort-by key (:bonds %)))]
    (is (= (graph original) (graph resaved)))
    (doseq [document [original resaved]
            :let [actual (rendered document)]]
      (is (= 6 (count outlines) (count actual)))
      (doseq [outline actual]
        (is (< (apply min (map (partial distance outline) outlines)) 0.002))))))

(deftest distant-depth-ordered-artwork-keeps-stereobond-junctions-merged
  (doseq [display [:wedge :wedge-end :hash :hash-end]
          :let [document (-> (assoc m/blank :nodes {1 {:pos [32 32]} 2 {:pos [50 32]}
                                                   3 {:pos [23 17]} 4 {:pos [23 47]}})
                             (m/connect 1 2)
                             (m/connect 1 4 {:display display})
                             (m/connect 1 3))
                original (junction-paths document)
                with-frame #(assoc-in document [:objects 8] (assoc %1 :z-order %2))
                crossing (shapes/from-corners :rectangle [39 26] [45 38])]]
    (is (= 1 (count original)))
    (doseq [frame [(shapes/from-corners :rectangle [70 70] [90 90])
                   (shapes/from-corners :rectangle [12 12] [60 54])]
            depth [0 6 15]]
      (is (= original (junction-paths (with-frame frame depth))) (str display " with artwork clear of the ink")))
    (let [overlap (with-frame crossing 6)]
      (is (not= original (junction-paths overlap)) "Respect intervening artwork over a bond away from the join")
      (is (= original (junction-paths (assoc-in overlap [:objects 8 :layer] -1)))))))

(deftest private-reference-crossed-bond-gap
  (when-let [source (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (when-let [target (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (cdxml/read (fs/readFileSync source "utf8"))
            native (vec (native-polygons target))
            shape (get (into {} (drawing/bond-artwork document)) 5310)
            edges (fn [polygon] (filter (fn [[x y]] (and (< 430 x 434) (< 861 y 868))) polygon))
            actual (vec (mapcat edges (shape-polygons shape)))
            expected (vec (distinct (mapcat edges native)))
            error (fn [point] (apply min (map #(v/distance % point) expected)))]
        (is (= 4 (count actual) (count expected)))
        (is (every? #(< (error %) 0.01) actual))))))

(deftest native-resave-of-a-local-crossing-swap-retains-both-gaps
  (let [load #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/crossing-order.cdxml") "utf8"))
        native (vec (native-polygons "test/fixtures/native/crossing-order.svg"))]
    (doseq [document [(load "transfer") (load "native")]]
      (is (= #{[3 6] [9 3]} (into #{} (map (juxt :over :under)) (drawing/bond-crossings document))))
      (doseq [[id site] [[6 [126 92]] [3 [160 92]]]]
        (let [near? #(<= (v/distance site %) 4)
              renderer (filterv near? (mapcat identity (shape-polygons (get (drawing/bond-artwork document) id))))
              exported (vec (distinct (filterv near? (mapcat identity native))))
              ;; The upper bond has no cut edges in this neighbourhood.
              edges (filterv #(> (v/distance site %) 1) exported)]
          (is (= 4 (count renderer) (count edges)))
          (is (< (js/Math.sqrt (polygon-error renderer edges)) 0.02)))))))
