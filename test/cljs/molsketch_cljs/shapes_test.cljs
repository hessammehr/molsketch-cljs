(ns molsketch-cljs.shapes-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.arrows-test :refer [native-cubic-paths path-difference]]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def native-sheet "test/fixtures/native/graphic-controls-native")

(deftest template-placement-uses-the-ink-of-separators-and-brackets
  (let [document (assoc m/blank :objects
                        {1 (m/plus-mark m/blank [40 60])
                         2 {:kind :bracket :bracket-type :square :from [20 50] :to [20 70] :lip [8 0]}})
        fragment (assoc-in m/blank [:objects 3] {:kind :arrow :arrow-type :none :from [0 0] :to [4 0]})
        place #(templates/clear-positioned document fragment % 0)
        contacts (fn [point]
                   (try (place point) nil
                        (catch :default error (get-in (ex-data error) [:ring-collision :overlapping-artwork]))))]
    (is (= #{1} (contacts [40 60])))
    (is (= #{2} (contacts [20 60])))
    (is (= #{2} (contacts [26 50])))
    (is (some? (get-in (place [25 60]) [:objects 3])))))

(deftest round-corners-in-the-rectangles-own-axes
  (let [shape (-> (shapes/from-corners :rectangle [0 0] [40 16])
                  (m/transform-object #(v/rotate-degrees % 27))
                  (assoc :style {:line-width 1}))
        item [:objects 1]
        document (assoc-in m/blank item shape)
        frame (arrange/selection-frame document #{item} 3)
        grip (first (filter #(= "round-corners" (:id %)) (:handles frame)))
        from (:point grip)
        point (fn [step] (v/translate from (v/rotate-degrees [step step] 27)))
        change #(arrange/frame-transform frame grip from (point %1) %2)
        {:keys [value]} (change 4.25 {})
        rounded (arrange/round-shape document item value)
        corner (get-in rounded (conj item :corner-radius))]
    (is (pos? corner))
    (is (< (abs (- value 4.25)) 1e-9))
    (is (= 4 (:value (change 4.25 {:shift true}))))
    (is (zero? (:value (change -10 {}))))
    (is (< (abs (- (:value (change 20 {})) 8)) 1e-9))
    (is (= shape (dissoc (get-in rounded item) :corner-radius)))
    (is (= shape (get-in (arrange/round-shape rounded item 0) item)))
    (is (= 8 (count (shapes/path (get-in rounded item) (drawing/style rounded shape)))))
    (doseq [reopened [(-> rounded cdxml/write cdxml/read)
                      (-> rounded chemdraw/write-binary cdx/read chemdraw/read)]]
      (is (= corner (get-in reopened (conj item :corner-radius)))))
    (is (not-any? #(= "round-corners" (:id %)) (:handles (arrange/selection-frame document #{item} 1))))))

(deftest an-unlayered-shape-keeps-the-existing-bond-paint-order
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}
                                        3 {:pos [0 10]} 4 {:pos [14 10]}})
                 (m/connect 1 2)
                 (m/connect 3 4)
                 (assoc-in [:bonds 5 :z-order] 2)
                 (assoc-in [:bonds 6 :z-order] 1))
        frame (shapes/from-corners :rectangle [-4 -4] [18 15])
        order (fn [document]
                (into [] (keep #(get-in % [1 :data-bond])) (nth (drawing/structure document) 2)))]
    (is (= [5 6] (order base) (order (assoc-in base [:objects 7] frame))))
    (is (= [6 5] (order (assoc-in base [:objects 7] (assoc frame :z-order 0)))))))

(deftest native-graphic-contours-match-the-editable-artwork
  (let [document (cdxml/read (fs/readFileSync (str native-sheet ".cdxml") "utf8"))
        outlines (native-cubic-paths (str native-sheet ".svg"))
        vector-paths (array-seq (.getElementsByTagName (xml/parse (fs/readFileSync (str native-sheet ".svg") "utf8")) "path"))
        object #((:objects document) %)
        outline #(shapes/path (object %) (drawing/style document (object %)))]
    (is (= 7 (count (:objects document))))
    (doseq [[id index] [[501 11] [502 12] [503 13] [506 16] [507 17]]]
      (is (< (path-difference (outline id) (outlines index)) 0.008) (str "Contour of graphic " id)))
    (doseq [[id index] [[504 14] [505 15]]]
      (let [target (.getAttribute (nth vector-paths index) "d")
            radius (* 0.05 (js/parseFloat (second (re-find #"A ([0-9.]+)" target))))
            center (:center (object id))
            radial-error #(abs (- radius (v/distance center %)))]
        (is (< (apply max (map radial-error (curves/samples (outline id)))) 0.03))))
    (let [[_ attrs] (drawing/object document 502)
          native (nth vector-paths 12)]
      (is (= (.getAttribute native "stroke") (:stroke attrs)))
      (is (= (.getAttribute (nth vector-paths 17) "fill") (get-in (drawing/object document 507) [1 :fill])))
      (is (= 1.25 (:stroke-width attrs)))
      (is (= 7 (:corner-radius (object 503))))
      (is (:dashed? (object 502))))
    (is (= [0 502] (selection/object-hit document [238.5 28] 2)))
    (is (= [2 nil] (selection/object-hit document [238.5 64] 2)))
    (is (= [0 507] (selection/object-hit document [420 62] 2)))
    (doseq [object (vals (:objects document))]
      (is (= :shape (:kind object))))
    (let [roundtrip (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
      (is (= (update-vals (:objects document) #(dissoc % :cdx-path))
             (update-vals (:objects roundtrip) #(dissoc % :cdx-path)))))
    (is (some #(re-find #"editable ChemDraw curves" %) (chemdraw/export-warnings document)))
    (is (some #(re-find #"editable ChemDraw curves" %) (cdxml/export-warnings document)))
    (is (not-any? #(re-find #"editable ChemDraw curves" %)
                  (chemdraw/export-warnings (update document :objects dissoc 504))))))

(deftest picking-follows-graphic-layers-and-group-painting
  (let [shape (assoc (shapes/from-corners :rectangle [0 0] [20 20]) :filled? true)
        base (assoc m/blank :objects {1 shape 2 shape 3 shape})
        layered (assoc-in base [:objects 1 :z-order] 8)
        grouped (assoc base :groups {10 #{[:objects 1] [:objects 3]}})
        nested (assoc base :groups {10 #{[:objects 1] [:groups 11]} 11 #{[:objects 3]}})
        order #(mapv second (selection/object-hits % [10 10] 1))]
    (doseq [[document expected] [[base [3 2 1]] [layered [1 3 2]] [grouped [2 3 1]] [nested [2 3 1]]]]
      (is (= expected (order document)))
      (is (= [0 (first expected)] (selection/object-hit document [10 10] 1))))))

(deftest transparent-svg-areas-leave-chemistry-available-to-clicks-and-sweeps
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='100pt' height='80pt' viewBox='0 0 100 80'>"
                    "<defs><clipPath id='panel'><rect x='70' y='27' width='18' height='26'/></clipPath></defs>"
                    "<rect width='100' height='80' fill='none' stroke='black' stroke-width='2'/>"
                    "<rect width='100' height='80' fill='transparent'/>"
                    "<path fill-rule='evenodd' d='M10 10H60V70H10Z M22 24H52V56H22Z'/>"
                    "<rect x='65' y='20' width='32' height='40' clip-path='url(#panel)'/></svg>")
        [artwork] (svg-artwork/from-source source)
        drawing (assoc m/blank :nodes {1 {:pos [34 40] :elem :O} 2 {:pos [17 40] :elem :O}}
                       :objects {3 artwork})
        ink #(selection/object-ink-hit drawing % 1e-8)
        sweep (selection/sweep-visibility drawing [-1 40] [101 40])
        exposed? (fn [from to] (sweep [:nodes 1] (mapv #(/ (inc %) 102) [from to])))
        charge (editor/arm-annotation (editor/create drawing) :circle-plus)
        pointed (fn [site] (editor/document (editor/pointer-down charge site {})))
        obstruction (fn [a b radius] (drawing/foreground-artwork-across drawing [[a b]] radius))
        outline (first (drawing/object-ink-regions drawing 3))]
    (is (= [0 3] (ink [0.5 40]) (ink [17 40]) (ink [82 40])))
    (is (= [1e-8 nil] (ink [34 40]) (ink [94 40])))
    (is (= [0 3] (selection/object-hit drawing [34 40] 1)))
    (is (= [:nodes 1] (editor/hit drawing [34 40] 4)))
    (is (= [:objects 3] (editor/hit drawing [17 40] 4)))
    (is (= 1 (get-in (pointed [34 40]) [:nodes 1 :charge])))
    (is (= drawing (pointed [17 40])))
    (is (false? (exposed? 14 19)))
    (is (exposed? 32 37))
    (is (false? (exposed? 80 86)))
    (is (exposed? 92 97))
    (is (= #{} (obstruction [30 30] [40 46] 0.2)))
    (is (= #{3} (obstruction [67 40] [92 40] 0.2)))
    (is (= #{} (obstruction [22.25 30] [22.25 50] 0.2)))
    (is (= #{3} (obstruction [22.25 30] [22.25 50] 0.3)))
    (is (= #{} (obstruction [95 60] [95 64] 0.2)))
    (is (not (drawing/ink-contact? {:box [28 30 44 48]} outline)))
    (is (drawing/ink-contact? {:box [19 31 26 43]} outline))
    (is (drawing/ink-contact? {:box [65 24 91 55]} outline))
    (doseq [[from to contact?] [[[28 30] [44 48] false]       ; Inside a transparent hole
                                [[13 33] [18 48] true]       ; Inside the SVG ink
                                [[65 24] [91 55] true]       ; Encloses an isolated contour
                                [[4 37] [65 43] true]]]      ; Crosses the rim without enclosing a contour
      (let [patch (assoc (shapes/from-corners :rectangle from to) :filled? true)
            [region] (drawing/shape-paint-regions drawing patch)]
        (is (= contact? (boolean (drawing/ink-contact? region outline))))
        (is (= contact? (boolean (drawing/ink-contact? outline region)))))))
  (let [[object] (svg-artwork/from-source
                  (str "<svg xmlns='http://www.w3.org/2000/svg' width='100pt' height='80pt' "
                       "viewBox='0 0 100 80' overflow='visible'>"
                       "<rect x='110' y='38' width='10' height='10'/></svg>"))
        doc (assoc m/blank :objects {1 object})]
    (is (= [0 1] (selection/object-ink-hit doc [113 41] 1e-8)))
    (is (= [1e-8 nil] (selection/object-ink-hit doc [104 41] 1e-8)))))

(deftest shape-dashes-and-filled-contours-agree-with-picking-and-clearance
  (let [frame (assoc (shapes/from-corners :rectangle [0 0] [24 20])
                     :dashed? true :style {:hash-spacing 4})
        document (-> (assoc m/blank :nodes {1 {:pos [18 13]} 2 {:pos [18 27]}
                                            3 {:pos [22 13]} 4 {:pos [22 27]}})
                     (m/connect 1 2) (m/connect 3 4)
                     (assoc-in [:objects 7] frame))
        gap [22 20]
        dash [18 20]
        visible? (selection/sweep-visibility document [16 20] [24 20])
        crossing (fn [doc x] (drawing/foreground-artwork-across doc [[[x 17] [x 23]]] 0.2))]
    (is (= [:bonds 6] (editor/hit document gap 2)))
    (is (= [:objects 7] (editor/hit document dash 2)))
    (is (visible? [:bonds 6] [0.75 0.75]))
    (is (not (visible? [:bonds 5] [0.25 0.25])))
    (is (= #{} (crossing document 22)))
    (is (= #{7} (crossing document 18)))
    (is (= #{7} (crossing (assoc-in document [:objects 7 :filled?] true) 22))))
  (let [oval (assoc (shapes/from-corners :oval [0 0] [20 20]) :filled? true)
        document (assoc-in m/blank [:objects 1] oval)
        contact #(drawing/foreground-artwork-across document [%] 0.2)]
    (is (= #{} (contact [[1 1] [3 1]])))
    (is (= #{1} (contact [[8 1] [12 1]])))))

(deftest rear-artwork-sits-behind-native-ring-fills-through-interchange
  (let [shape (assoc (shapes/from-corners :rectangle [-8 -8] [28 28])
                     :filled? true :style {:color "#DAC5A0"})
        ring (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [20 0]} 3 {:pos [20 20]} 4 {:pos [0 20]}})
        ring (-> ring (m/connect 1 2) (m/connect 2 3) (m/connect 3 4) (m/connect 4 1)
                 (ring-fills/set-fill [1 2 3 4] "#E1ECF3"))
        base (assoc ring :objects {9 shape 10 {:kind :text :pos [25 24] :text "Control"}}
                         :groups {11 #{[:objects 9] [:objects 10]}})
        picked #{[:objects 9]}
        back (arrange/layer-artwork base picked :back)
        front (arrange/layer-artwork back picked :front)]
    (is (= [9 10] (drawing/object-paint-order back) (drawing/object-paint-order front)))
    (is (= (:nodes base) (:nodes back) (:nodes front)))
    (is (= (:bonds base) (:bonds back) (:bonds front)))
    (is (identical? back (arrange/layer-artwork back picked :back)))
    (doseq [restored [back
                      (-> back cdxml/write-for-transfer cdxml/read)
                      (-> back chemdraw/write-binary cdx/read chemdraw/read)]]
      (let [artwork (drawing/structure restored)
            [background fill] (nth artwork 2)]
        (is (= [9 10] (drawing/object-paint-order restored)))
        (is (= {9 -2 10 -1} (m/artwork-layers restored)))
        (is (= 11 (get-in background [1 :data-group-id])))
        (is (get-in fill [1 :data-ring-fill]))
        (is (= {[1 2 3 4] "#E1ECF3"} (update-vals (:ring-fills restored) str/upper-case)))))))

(defn- source-record [document id]
  (first (filter #(= id (:id %)) (source/objects (get-in document [:cdx-source :tree])))))

(deftest native-closed-shapes-retain-independent-fill-and-outline-options
  (let [input (fs/readFileSync "test/fixtures/transfer/closed-shape-styles.cdxml" "utf8")
        document (cdxml/read input)
        native-file "test/fixtures/native/closed-shape-styles.svg"
        outlines (native-cubic-paths native-file)
        native-paths (vec (array-seq (.getElementsByTagName (xml/parse (fs/readFileSync native-file "utf8")) "path")))
        stroke-width (fn [path] (* 0.05 (js/Number (.getAttribute path "stroke-width"))))
        artwork #(second (drawing/object %1 %2))
        id 4
        target [:objects id]]
    (is (= #{2 3 4} (set (keys (:objects document)))))
    (doseq [[id index] [[2 3] [3 5] [4 7]]
            :let [object (get-in document [:objects id])
                  native-stroke (native-paths index)
                  native-dash (.getAttribute native-stroke "stroke-dasharray")
                  attrs (artwork document id)]]
      (is (= :closed-curve (:shape object)))
      (is (:filled? object))
      (is (= (.getAttribute (native-paths (dec index)) "fill") (:fill attrs)))
      (is (= (.getAttribute native-stroke "stroke") (:stroke attrs)))
      (is (= (stroke-width native-stroke) (:stroke-width attrs)))
      (is (= (when native-dash (str (* 0.05 (js/Number native-dash)) " " (* 0.05 (js/Number native-dash))))
             (:stroke-dasharray attrs)))
      (is (< (path-difference (:beziers object) (outlines index)) 0.001)))
    (let [initial (editor/create document)
          toggled (editor/set-shape-style initial [target] :dashed? false)
          unfilled (editor/set-shape-style toggled [target] :filled? false)
          regular (editor/set-shape-style unfilled [target] :bold? false)
          edited (editor/document regular)
          reopens (fn [doc] [(-> doc cdxml/write-for-transfer cdxml/read)
                             (-> doc chemdraw/write-binary cdx/read chemdraw/read)])]
      (is (= [0 id] (selection/object-hit document [275 44] 2)))
      (is (= [2 nil] (selection/object-hit edited [275 44] 2)))
      (is (= (editor/document unfilled) (editor/document (editor/undo regular))))
      (doseq [restored (reopens edited)]
        (is (= (:bonds edited) (:bonds restored)))
        (is (= (artwork edited id) (artwork restored id)))
        (is (nil? (get-in (source-record restored id) [:properties 0xa01]))))
      (doseq [restored (reopens (editor/document toggled))]
        (is (= (artwork (editor/document toggled) id) (artwork restored id)))))
    (let [doubled (cdxml/read (str/replace input "CurveType=\"135\"" "CurveType=\"513\""))]
      (is (= :shape (get-in doubled (conj target :kind))))
      (is (true? (get-in doubled (conj target :doubled?))))
      (is (= [1 2] (get-in (source-record doubled id) [:properties 0xa08])))
      (is (seq (drawing/artwork-warnings doubled)))
      (is (str/includes? (cdxml/write doubled) "CurveType=\"513\"")))
    (let [unknown (cdxml/read (str/replace input "CurveType=\"135\"" "CurveType=\"1025\""))]
      (is (= :arrow (get-in unknown (conj target :kind))))
      (is (= :unsupported-curve-style (:kind (first (:warnings unknown))))))))

(deftest doubled-closed-curves-preserve-both-meanings-of-the-spacing-tag
  (let [input (fs/readFileSync "test/fixtures/transfer/doubled-closed-curve.cdxml" "utf8")
        document (cdxml/read input)
        moved (m/transform-selection document #{[:objects 2]} #(v/translate % [0 6]))
        binary (-> moved chemdraw/write-binary cdx/read chemdraw/read)
        xml (cdxml/write-for-transfer binary)
        roundtrip (cdxml/read xml)
        settings (juxt :kind :doubled? :native-curve-spacing)]
    (is (= input (cdxml/write document)))
    (is (str/includes? xml "CurveSpacing=\"275\""))
    (doseq [drawing [document moved binary roundtrip]]
      (is (= [:shape true 275] (settings (get-in drawing [:objects 2]))))
      (is (= [1 2] (get-in (source-record drawing 2) [:properties 0xa08])))
      (is (= [19 1] (get-in (source-record drawing 2) [:properties 0xa38])))
      (is (some #(str/includes? % "transparent gap") (drawing/artwork-warnings drawing))))))

(deftest doubled-curve-ink-agrees-with-native-stroke-widths
  (doseq [variation ["regular" "heavy" "flags"]]
    (let [source (str "test/fixtures/native/curve-spacing-" variation)
          filename (str source ".svg")
          document (cdxml/read (fs/readFileSync (str source ".cdxml") "utf8"))
          native (xml/parse (fs/readFileSync filename "utf8"))
          direct-path? #(identical? (.-parentNode %) (.-documentElement native))
          all-paths (array-seq (.getElementsByTagName native "path"))
          paths (filter direct-path? all-paths)
          strokes (partition 2 paths)
          axes (take-nth 2 (keep (fn [[element axis]] (when (direct-path? element) axis))
                                (map vector all-paths (native-cubic-paths filename))))
          width #(* 0.05 (js/Number (.getAttribute % "stroke-width")))]
      (is (= 9 (count (:objects document)) (count strokes) (count axes)))
      (doseq [[[id shape] [outer gap] axis] (map vector (sort-by key (:objects document)) strokes axes)]
        (let [style (drawing/style document shape)
              contours (shapes/contours shape style)
              [_ attrs] (shapes/artwork shape style)
              stroke (/ (- (width outer) (width gap)) 2)
              separation (+ (width gap) stroke)
              segments (partition 2 1 (map #(curves/point axis (/ % 160)) (range 161)))
              error (reduce max 0
                            (for [path contours, point (take-nth 8 (curves/samples path))]
                              (abs (- (/ separation 2)
                                      (reduce min (map (fn [[a b]] (v/distance-line-section a b point)) segments))))))]
          (is (< error 0.035) (str variation " curve " id " centre error " error " pt"))
          (is (< (abs (- stroke (:stroke-width attrs))) 0.001))
          (is (= "none" (:fill attrs)))
          (is (nil? (:stroke-dasharray attrs)))
          (is (= [0 id] (selection/object-ink-hit document (ffirst (first contours)) 0.001)))
          (is (= [0 id] (selection/object-ink-hit document (ffirst (second contours)) 0.001)))
          (is (= [0.001 nil] (selection/object-ink-hit document (ffirst axis) 0.001)))
          (when (= :shaded (:fill-effect shape))
            (let [object (drawing/object document id)
                  [left top right bottom] (v/points-box (curves/bounds-points axis))
                  center [(/ (+ left right) 2) (/ (+ top bottom) 2)]]
              (is (get-in object [1 :data-curve-shade]))
              (is (= [0 id] (selection/object-ink-hit document center 0.001))))))))))

(deftest shaded-curves-follow-the-native-highlight-contours
  (let [source "test/fixtures/native/shaded-closed-curve"
        document (cdxml/read (fs/readFileSync (str source ".cdxml") "utf8"))
        native (xml/parse (fs/readFileSync (str source ".svg") "utf8"))
        native-bands (array-seq (.getElementsByTagName (.item (.getElementsByTagName native "g") 0) "path"))
        [_ _ _ [_ _ & bands] [_ outline]] (drawing/object document 10)
        object (get-in document [:objects 10])
        vertices (curves/bounds-points (shapes/path object (drawing/style document object)))]
    (is (= 32 (count bands) (count native-bands)))
    (is (= 0.05 (:stroke-width outline)))
    (is (= "none" (:fill outline)))
    (doseq [[[tag attrs] expected] (map vector bands native-bands)]
      (let [[scale _ _ _ x y] (map js/parseFloat (re-seq #"[\d.\-]+" (:transform attrs)))
            painted (map #(v/translate (v/scale % scale) [x y]) vertices)
            native-points (partition 2 (map #(* 0.05 (js/parseFloat %))
                                            (re-seq #"[\d.\-]+" (.getAttribute expected "d"))))]
        (is (= :path tag))
        (is (= (.getAttribute expected "fill") (:fill attrs)))
        ;; ChemDraw flattens the shaded silhouettes. Compare their bounds with the cubic curves.
        (is (every? #(< (abs %) 0.02)
                    (map - (v/points-box painted) (v/points-box native-points))))))
    (is (empty? (drawing/artwork-warnings document)))))

(deftest native-curve-fills-survive-shape-edits
  (let [input (fs/readFileSync "test/fixtures/transfer/closed-curve-fills.cdxml" "utf8")
        document (cdxml/read input)
        picks (into #{} (map #(vector :objects %)) [2 3 4])
        shifted (m/transform-selection document picks #(v/translate % [12 7]))
        edited (editor/document (editor/set-shape-style (editor/create shifted) [[:objects 2]] :bold? true))
        reopens (fn [doc] [(-> doc cdxml/write-for-transfer cdxml/read)
                           (-> doc chemdraw/write-binary cdx/read chemdraw/read)])
        fill-fields (fn [doc id] (get-in (source-record doc id) [:properties 0xa37]))]
    (is (= input (cdxml/write document)))
    (is (= [nil [4 0] [3 0]] (mapv (partial fill-fields document) [2 3 4])))
    (is (empty? (:warnings document)))
    (doseq [warnings [chemdraw/export-warnings cdxml/export-warnings]]
      (is (some #(str/includes? % "hatched curves as outlines") (warnings document))))
    (doseq [restored (reopens edited)]
      (is (= 1 (count (drawing/artwork-warnings restored))))
      (is (= [nil [4 0] [3 0]] (mapv (partial fill-fields restored) [2 3 4])))
      (is (= [5 1] (get-in (source-record restored 2) [:properties 0xa08])))
      (is (= [1 0] (get-in (source-record restored 3) [:properties 0xa08])))
      (is (= (:bonds document) (:bonds restored)))
      (doseq [[id effect] [[2 :shaded] [3 :hatched] [4 :shaded]]]
        (let [object (get-in restored [:objects id])]
          (is (= [:shape :closed-curve true effect] ((juxt :kind :shape :filled? :fill-effect) object)))
          (is (< (path-difference (get-in edited [:objects id :beziers]) (:beziers object)) 0.001)))))
    (let [without-fill (editor/set-shape-style (editor/create document) picks :filled? false)
          solid (editor/document (editor/set-shape-style without-fill [[:objects 2]] :filled? true))]
      (doseq [restored (reopens solid)]
        (is (empty? (drawing/artwork-warnings restored)))
        (is (= [2 0] (fill-fields restored 2)))
        (is (= [129 0] (get-in (source-record restored 2) [:properties 0xa08])))
        (is (false? (boolean (get-in restored [:objects 3 :filled?]))))))))

(deftest page-sized-hatching-keeps-its-vector-fills
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/closed-curve-fills.cdxml" "utf8"))
        enlarged (m/transform-selection document #{[:objects 3]} #(v/scale % 6))
        {:keys [warnings bytes]} (emf/export enlarged)]
    (is (empty? warnings))
    (is (> (.-length bytes) 1200))))

(deftest transfer-keeps-nearby-free-ovals-out-of-the-connection-table
  (let [xml (fs/readFileSync "test/fixtures/transfer/circle-near-molecule.cdxml" "utf8")
        document (cdxml/read xml)
        native (cdxml/read (fs/readFileSync "test/fixtures/native/closed-circle-near-molecule.cdxml" "utf8"))
        native-binary (-> (fs/readFileSync "test/fixtures/native/closed-circle-near-molecule.cdx")
                          cdx/read chemdraw/read)
        outline (fn [doc id] (let [object (get-in doc [:objects id])]
                              (shapes/path object (drawing/style doc object))))
        original (outline document 504)
        roundtrips [(-> document chemdraw/write-binary cdx/read chemdraw/read)
                    (-> document cdxml/write-for-transfer cdxml/read)]]
    (is (= xml (cdxml/write document)))
    (is (= 0x8007 (:tag (source-record document 504))))
    (doseq [input [document native]
            :let [binary (-> input chemdraw/write-binary cdx/read chemdraw/read)
                  properties (:properties (source-record binary 504))]]
      (is (= [1 0] (properties 0xa08)))
      (is (nil? (properties 0xa38))))
    (doseq [restored (conj roundtrips native native-binary)]
      (is (= 11 (count (:bonds restored))))
      (is (every? #(= 1 (:order % 1)) (vals (:bonds restored))))
      (is (= [:shape :oval] ((juxt :kind :shape) (get-in restored [:objects 504]))))
      (is (= 0x8008 (:tag (source-record restored 504))))
      (is (= [1 0] (get-in (source-record restored 504) [:properties 0xa08])))
      (is (= 0x8007 (:tag (source-record restored 505))))
      (is (< (path-difference original (outline restored 504)) 0.012)))
    (let [selected #{[:objects 504]}
          shifted (-> (first roundtrips)
                      (m/transform-selection selected #(v/translate % [40 -12]))
                      (m/style-items selected {:color "#3B7E88"}))
          saved (-> shifted cdxml/write-for-transfer cdxml/read)]
      (is (= :oval (get-in saved [:objects 504 :shape])))
      (is (= 0x8008 (:tag (source-record saved 504))))
      (is (= "#3b7e88" (get-in saved [:objects 504 :style :color])))
      (is (< (path-difference (outline shifted 504) (outline saved 504)) 0.001)))
    (let [edited (update-in native [:objects 504 :beziers 0 1] v/translate [0 12])
          saved (-> edited cdxml/write-for-transfer cdxml/read)]
      (is (= :closed-curve (get-in saved [:objects 504 :shape])))
      (is (< (path-difference (outline edited 504) (outline saved 504)) 0.001)))))

(deftest legacy-and-opaque-graphic-records
  (let [source (str "<CDXML><page id='10'>"
                    "<graphic id='1' BoundingBox='20 40 10 30' GraphicType='Rectangle' RectangleType='Bold Dashed'/>"
                    "<graphic id='2' BoundingBox='70 70 80 70' GraphicType='Oval'/>"
                    "<graphic id='3' BoundingBox='85 85 95 95' GraphicType='Rectangle' RectangleType='Shadow'/>"
                    "<graphic id='4' BoundingBox='120 130 100 100' GraphicType='Rectangle' Visible='no'/>"
                    "</page></CDXML>")
        document (cdxml/read source)
        rect (get-in document [:objects 1])
        circle (get-in document [:objects 2])]
    (is (= #{1 2} (set (keys (:objects document)))))
    (is (= [[15 35] [20 35] [15 40]] ((juxt :center :major :minor) rect)))
    (is (and (:bold? rect) (:dashed? rect)))
    (is (= [[80 70] [70 70] [80 60]] ((juxt :center :major :minor) circle)))
    (is (some #(= :unsupported-graphic (:kind %)) (:warnings document)))
    (is (seq (drawing/artwork-warnings document)))
    (is (= source (cdxml/write document)))))
