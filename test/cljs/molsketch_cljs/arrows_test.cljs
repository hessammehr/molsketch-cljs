(ns molsketch-cljs.arrows-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn near? [a b] (< (abs (- a b)) 0.001))
(defn near-point? [a b] (< (v/distance a b) 0.001))

(deftest cubic-geometry-and-bounds
  (let [arch [[0 0] [0 10] [10 10] [10 0]]
        [a b] (curves/split arch 0.3)
        points (curves/bounds-points [arch])]
    (is (near-point? [5 7.5] (curves/at arch 0.5)))
    (is (near-point? (curves/at arch 0.15) (curves/at a 0.5)))
    (is (near-point? (curves/at arch 0.65) (curves/at b 0.5)))
    (is (near? 7.5 (apply max (map second points))))))

(deftest curved-arrow-hit-testing-follows-the-curve
  (let [object {:kind :arrow :from [0 0] :control [40 80] :to [80 0]}
        document (assoc m/blank :objects {1 object})]
    (is (= [:objects 1] (editor/hit document [40 40] 2)))
    (is (nil? (editor/hit document [40 0] 2)))
    (is (> (nth (drawing/bounds document) 3) 39))))

(deftest arrowheads-and-equilibrium-shafts-have-real-bounds
  (let [object {:kind :arrow :from [0 0] :to [50 0] :arrow-type :equilibrium
                :head :half-left :tail :half-left :shaft-spacing 3 :equilibrium-ratio 3}
        {:keys [shafts heads]} (arrows/layout object m/default-style)
        points (arrows/bounds-points object m/default-style)]
    (is (= 2 (count shafts)))
    (is (= 2 (count heads)))
    (is (< (curves/length (:path (second shafts))) (* 0.34 (curves/length (:path (first shafts))))))
    (is (< (apply min (map second points)) -3))
    (is (> (apply max (map second points)) 3))))

(deftest arc-transforms-and-interchange
  (let [object {:kind :arrow :from [0 20] :to [20 0] :head :full :tail :none
                :arc {:center [0 0] :major [20 0] :minor [0 20] :angle 90}}
        document (assoc m/blank :objects {1 object})
        moved (m/transform-selection document #{[:objects 1]} #(v/translate (v/rotate-degrees % 30) [70 40]))
        restored (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)
        reflected (m/transform-object object (fn [[x y]] [(- x) y]))]
    (is (near-point? (get-in moved [:objects 1 :arc :center]) (get-in restored [:objects 1 :arc :center])))
    (is (near? 90 (get-in restored [:objects 1 :arc :angle])))
    (is (= -90 (get-in reflected [:arc :angle])))
    (is (near-point? [-14.1421356 14.1421356] (curves/point (arrows/path reflected) 0.5)))))

(deftest bezier-arrow-cdx-roundtrip
  (let [object {:kind :arrow :from [20 30] :control [50 90] :to [90 40]
                :head :half-right :tail :full :head-type :solid}
        document (assoc m/blank :objects {1 object})
        restored (-> document chemdraw/write cdx/write cdx/read chemdraw/read)
        arrow (get-in restored [:objects 1])]
    (is (not-any? #(= 0x8003 (:tag %)) (tree-seq #(seq (:children %)) :children (chemdraw/write document))))
    (is (= :half-right (:head arrow)))
    (is (= :full (:tail arrow)))
    (is (near-point? (curves/point (arrows/path object) 0.4) (curves/point (arrows/path arrow) 0.4)))
    (is (not (get-in arrow [:arc])))))

(deftest collapsed-arrows-stay-finite
  (doseq [type [:normal :both :equilibrium]]
    (let [object {:kind :arrow :from [0 0] :to [0 0] :arrow-type type}
          points (arrows/bounds-points object m/default-style)]
      (is (every? js/Number.isFinite (flatten points)))
      (is (not (js/Number.isNaN (arrows/distance object m/default-style [1 1])))))))

(deftest circular-arrows-have-undoable-bend-handles
  (let [drawn (-> (editor/create m/blank) (assoc :tool :curve)
                  (editor/pointer-down [0 0] {}) (editor/pointer-up [80 0] {}))
        document (editor/document drawn)
        object (get-in document [:objects 1])
        bend (curves/point (arrows/path object) 0.5)
        selected (assoc drawn :tool :select :selection #{[:objects 1]})
        preview (-> selected (editor/pointer-down bend {}) (editor/pointer-move [40 30] {}))
        committed (editor/pointer-up preview [40 30] {})]
    (is (:arc object))
    (is (empty? (chemdraw/export-warnings document)))
    (is (= :arrow-handle (get-in preview [:gesture :mode])))
    (is (near-point? [40 30] (curves/point (arrows/path (get-in (editor/document preview) [:objects 1])) 0.5)))
    (is (= document (editor/document (editor/cancel preview))))
    (is (= document (editor/document (editor/undo committed))))
    (is (= 2 (count (get-in committed [:history :past]))))))

(deftest bezier-native-profile-differences-are-explicit
  (let [object {:kind :arrow :from [0 0] :control [30 40] :to [60 0]}]
    (is (seq (chemdraw/export-warnings (assoc m/blank :objects {1 object}))))
    (is (empty? (chemdraw/export-warnings (assoc m/blank :objects {1 (assoc object :head :none)}))))))

(deftest measured-native-wave-period-and-direction
  (let [style (assoc m/default-style :bold-width 2)
        wave (arrows/wavy-path [(curves/line [20 135] [90 135])] style)
        odd-wave (arrows/wavy-path [(curves/line [0 0] [108.12 0])] (assoc style :bold-width 4))]
    (is (= 70 (count wave)))
    (is (= 55 (count odd-wave)))
    (is (near-point? [90 135] (ffirst wave)))
    (is (near-point? [89 134] (peek (first wave))))
    (is (near-point? [20 135] (peek (peek wave))))))

(defn native-head-paths [text]
  (let [document (xml/parse text) paths (.getElementsByTagName document "path")]
    (vec (for [i (range (.-length paths)) :let [node (.item paths i) d (.getAttribute node "d")]
               :when (and (not= "transparent" (.getAttribute node "fill")) (str/includes? d "C"))
               :let [numbers (mapv js/Number (re-seq #"-?[0-9]+(?:\.[0-9]+)?" d))
                     points (mapv #(v/scale (vec %) 0.05) (partition 2 numbers))]]
           ;; Native SVG stores these paths at 20 units per source point.
           (mapv vec (partition 4 3 points))))))

(defn path-difference [a b]
  (let [distance (fn [point path]
                   (reduce min js/Infinity
                           (for [[from to] (partition 2 1 (curves/samples path))]
                             (v/distance-line-section from to point))))]
    (reduce max 0 (concat (map #(distance % b) (curves/samples a))
                          (map #(distance % a) (curves/samples b))))))

(defn native-cubic-paths [filename]
  (let [paths (.getElementsByTagName (xml/parse (fs/readFileSync filename "utf8")) "path")]
    (mapv (fn [element]
            (let [data (.getAttribute element "d")]
              (when (re-matches #"M[C\s.,0-9+-]+" data)
                (let [points (mapv (fn [pair] (v/scale (vec pair) 0.05))
                                   (partition 2 (map js/Number (re-seq #"-?\d+(?:\.\d+)?" data))))]
                  (mapv vec (partition 4 3 points))))))
          (array-seq paths))))

(defn arc-comparisons [document native specs]
  (mapv (fn [[id shaft-index & head-indexes]]
          (let [object (get-in document [:objects id])
                {:keys [shafts heads]} (arrows/layout object (drawing/style document object))
                actual (:path (first shafts)) expected (get native shaft-index)]
            {:id id :segments (count actual) :native-segments (count expected)
             :shaft (path-difference expected actual)
             :heads (mapv #(path-difference (get native %1) (:contour %2)) head-indexes heads)
             :head-count (count heads) :native-head-count (count head-indexes)})) specs))

(defn verify-arc-comparisons [comparisons shaft-tolerance head-tolerance]
  (doseq [{:keys [segments native-segments head-count native-head-count shaft heads] :as comparison} comparisons]
    (is (= native-segments segments) (str comparison))
    (is (= native-head-count head-count) (str comparison))
    (is (< shaft shaft-tolerance) (str comparison))
    (is (every? #(< % head-tolerance) heads) (str comparison))))

(deftest independent-native-arc-shafts-and-heads
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/arc-controls.cdxml" "utf8"))
        native (native-cubic-paths "test/fixtures/native/arc-controls.svg")
        specs [[1 0] [2 1] [3 2] [4 3] [5 4] [6 5]
               [7 6 7] [8 9 10] [9 12 13] [10 15 16] [11 18 19] [12 21 22]
               [13 24 25] [14 27 28] [15 30 31 33] [16 35] [17 36 37] [18 39]]
        comparisons (arc-comparisons document native specs)]
    (is (= 18 (count (filter :arc (vals (:objects document)))) (count comparisons)))
    (verify-arc-comparisons comparisons 0.003 0.04)))

(deftest native-reference-arc-shafts-and-heads
  (when-let [source (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (when-let [target (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (-> (fs/readFileSync source) cdx/read chemdraw/read)
            comparisons (arc-comparisons document (native-cubic-paths target) [[5863 145 146] [5864 177 178]])]
        (is (= 2 (count (filter :arc (vals (:objects document)))) (count comparisons)))
        (println "Native reference arcs: largest shaft difference" (apply max (map :shaft comparisons))
                 "pt; largest head difference" (apply max (mapcat :heads comparisons)) "pt")
        (verify-arc-comparisons comparisons 0.001 0.04)))))

(deftest native-reference-straight-arrowheads
  (when-let [cdx-path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (when-let [svg-path (.-MOLSKETCH_REFERENCE_SVG js/process.env)]
      (let [document (-> (fs/readFileSync cdx-path) cdx/read chemdraw/read)
            native (native-head-paths (fs/readFileSync svg-path "utf8"))
            errors (for [[id object] (:objects document)
                         :when (and (= :arrow (:kind object)) (= :full (:head object)) (nil? (:arc object)))
                         :let [expected (first (filter #(near-point? (:to object) (ffirst %)) native))
                               actual (get-in (arrows/layout object (drawing/style document object)) [:heads 0 :contour])]]
                     {:id id :error (if expected (path-difference expected actual) js/Infinity)})
            worst (apply max-key :error errors)]
        (is (= 8 (count errors)))
        (println "Native arrow-head comparison:" (count errors) "heads; largest contour difference" (:error worst) "pt")
        (is (< (:error worst) 0.04) (str worst))))))

(deftest reference-arrow-semantics
  (when-let [path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [document (-> (fs/readFileSync path) cdx/read chemdraw/read)
          objects (:objects document)
          first-arrow (get objects 5860)
          curved (get objects 5863)
          equilibrium (get objects 5866)
          moved (m/transform-selection document #{[:objects 5863]} #(v/translate % [10 7]))
          restored (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)]
      (is (= :cross (:no-go first-arrow)))
      (is (near? 5.4968683 (get-in first-arrow [:style :head-length])))
      (is (= :none (get-in objects [5862 :head])))
      (is (= :wavy (get-in objects [5862 :line-type])))
      (is (near? 62.1 (get-in curved [:arc :angle])))
      (is (= :equilibrium (:arrow-type equilibrium)))
      (is (= 3 (:equilibrium-ratio equilibrium)))
      (is (near-point? (get-in moved [:objects 5863 :arc :center]) (get-in restored [:objects 5863 :arc :center])))
      (is (= (get-in curved [:style :head-width]) (get-in restored [:objects 5863 :style :head-width]))))))
