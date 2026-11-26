(ns molsketch-cljs.cdx-ring-fills-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as fills]
            [molsketch-cljs.ring-fills-test :refer [blue square-with-branch]]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn binary-reopen [document]
  (-> document chemdraw/write cdx/write cdx/read chemdraw/read))

(defn xml-reopen [document]
  (-> document cdxml/write cdxml/read))

(defn fill-curves [document]
  (filter #(= [129 0] (get-in % [:properties 0xa08])) (source/objects (chemdraw/write document))))

(defn depth [object]
  (some-> (get-in object [:properties 0xa]) (cdx/integer true)))

(deftest fills-survive-condensation-and-native-expansion
  (let [native-condensed (-> (fs/readFileSync "test/fixtures/native/condensed-ring-fills.cdx")
                             cdx/read chemdraw/read)
        native-expanded (cdxml/read (fs/readFileSync "test/fixtures/native/expanded-ring-fills.cdxml" "utf8"))
        source (cdxml/read (fs/readFileSync "test/fixtures/transfer/expanded-ring-fills.cdxml" "utf8"))
        expected (into {} (map (juxt (comp count :face) (comp str/lower-case :colour))) (fills/layers native-expanded))
        inner-atoms (into #{} cat (keys (:ring-fills source)))
        [condensed] (abbreviations/condense source (m/molecular-items source inner-atoms) "Ind" nil)]
    (is (= {6 "#e1ecf3" 5 "#f5edd6"} expected))
    (doseq [drawing [condensed (native/read (native/write condensed))
                     (binary-reopen condensed) (xml-reopen condensed) native-condensed]]
      (let [root (ffirst (filter (comp :abbreviation val) (:nodes drawing)))
            expanded (abbreviations/expand drawing root)
            actual (into {} (map (juxt (comp count :face) (comp str/lower-case :colour))) (fills/layers expanded))]
        (is (empty? (:ring-fills drawing)))
        (is (= 1 (count (:bonds drawing))))
        (is (= 11 (count (:bonds expanded))))
        (is (= expected actual))
        (is (empty? (:objects expanded)))))))

(deftest authored-fills-survive-cdx-and-cdxml-edits
  (let [face [1 2 3 4]
        blue "#e1ecf3" pink "#f4e4e8"
        original (fills/set-fill square-with-branch face "#E1ECF3")]
    (doseq [reopen [binary-reopen xml-reopen]]
      (let [opened (reopen original)
            graphic (get-in opened [:cdx-source :ring-fill-graphics face])
            moved (m/transform-selection opened #{} #(v/translate % [80 35]))
            recoloured (fills/set-fill moved face "#F4E4E8")
            readback (reopen recoloured)
            selected (m/selected-document readback #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]})
            selected (native/read (native/write selected))
            [repeated _ ids] (m/append-document readback selected [25 5])
            duplicate-face (mapv #(ids [:nodes %]) face)
            copied (reopen repeated)
            cleared (reopen (fills/set-fill readback face nil))
            broken (reopen (m/delete-selection readback #{[:bonds 6]}))
            patch-layer (first (fill-curves recoloured))]
        (is (= {face blue} (:ring-fills opened)))
        (is (pos? graphic))
        (is (empty? (:objects opened)))
        (is (= (count (:bonds original)) (count (:bonds opened))))
        (is (= {face pink} (:ring-fills readback)))
        (is (= (fills/points moved face) (fills/points readback face)))
        (is (= [graphic 0x8008 1] [(:id patch-layer) (:tag patch-layer) (depth patch-layer)]))
        (is (= {face pink duplicate-face pink} (:ring-fills copied)))
        (is (= 2 (count (fill-curves copied))))
        (is (every? empty? [(:ring-fills cleared) (:ring-fills broken) (fill-curves cleared) (fill-curves broken)]))))))

(deftest filled-pages-explicitly-layer-bonds-and-labels-above-the-curves
  (let [document (-> square-with-branch
                     (assoc-in [:nodes 2 :elem] :O)
                     (assoc-in [:bonds 6 :z-order] 120)
                     (assoc-in [:bonds 9 :z-order] 3)
                     (fills/set-fill [1 2 3 4] blue))]
    (doseq [reopen [binary-reopen xml-reopen]
            :let [reopened (reopen document)
                  objects (source/objects (chemdraw/write reopened))
                  indexed (into {} (map (juxt :id identity)) objects)]]
      (let [fill (first (fill-curves reopened))]
        (is (= 1 (depth fill)))
        (is (not (contains? (:properties fill) 0xa38))))
      (is (every? #(> (depth %) 1) (filter #(#{0x8003 0x8004 0x8005 0x8006} (:tag %)) objects)))
      (is (< (depth (indexed 9)) (depth (indexed 8)) (depth (indexed 6)))))))

(deftest old-generated-fill-depth-is-repaired-even-on-an-unchanged-reopen
  (let [document (fills/set-fill square-with-branch [1 2 3 4] blue)
        old-file (-> (cdxml/write document)
                     (str/replace-first "Z=\"1\"" "Z=\"-32768\" Closed=\"yes\""))
        loaded (cdxml/read old-file)
        reopened (xml-reopen loaded)]
    (is (str/includes? old-file "Z=\"-32768\""))
    (is (= 1 (depth (first (fill-curves loaded))) (depth (first (fill-curves reopened)))))
    (is (not (contains? (:properties (first (fill-curves loaded))) 0xa38)))
    (is (= (:ring-fills loaded) (:ring-fills reopened)))))

(deftest filled-curve-is-matched-to-the-ring-on-its-page
  (let [source (fs/readFileSync "test/fixtures/transfer/closed-ring-curves.cdxml" "utf8")
        document (cdxml/read source)
        result (binary-reopen document)
        patterned (cdxml/read (str/replace source "FillType=\"Solid\"" "FillType=\"Hatched\""))
        off-ring (cdxml/read (str/replace source "CurvePoints=\"36 36 40.8" "CurvePoints=\"33 36 40.8"))]
    (is (= {[4 5 6 7] "#e1ecf3"} (:ring-fills document) (:ring-fills result)))
    (is (= {[4 5 6 7] 2} (get-in document [:cdx-source :ring-fill-graphics])))
    (is (= source (cdxml/write document)))
    (is (empty? (:objects document)))
    (is (every? #(and (empty? (:ring-fills %)) (= 1 (count (:objects %)))) [patterned off-ring]))))

(deftest fills-stay-on-their-own-pages-without-page-identifiers
  (let [page (fn [offset]
               (str "<page><fragment>"
                    (apply str (map-indexed
                                (fn [i [x y]] (str "<n id=\"" (+ offset i) "\" p=\"" x " " y "\"/>"))
                                [[40 40] [54 40] [54 54] [40 54]]))
                    (apply str (map-indexed
                                (fn [i [a b]] (str "<b id=\"" (+ offset 4 i) "\" B=\"" (+ offset a)
                                                   "\" E=\"" (+ offset b) "\"/>"))
                                [[0 1] [1 2] [2 3] [3 0]]))
                    "</fragment></page>"))
        document (cdxml/read (str "<CDXML>" (page 1) (page 11) "</CDXML>"))
        document (-> document (fills/set-fill [1 2 3 4] blue) (fills/set-fill [11 12 13 14] "#EAE5F2"))
        tree (chemdraw/write document)
        fill? #(= 0x8008 (:tag %))
        pages (filter #(= 0x8001 (:tag %)) (:children tree))]
    (is (not-any? fill? (:children tree)))
    (is (= [1 1] (mapv #(count (filter fill? (:children %))) pages)))
    (is (= {[1 2 3 4] "#e1ecf3" [11 12 13 14] "#eae5f2"}
           (:ring-fills (xml-reopen document))))))
