(ns molsketch-cljs.cdx-ring-fills-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as fills]
            [molsketch-cljs.ring-fills-test :refer [square-with-branch]]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(defn binary-reopen [document]
  (-> document chemdraw/write cdx/write cdx/read chemdraw/read))

(defn xml-reopen [document]
  (-> document cdxml/write cdxml/read))

(defn fill-curves [document]
  (filter #(= [129 0] (get-in % [:properties 0xa08])) (source/objects (chemdraw/write document))))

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
        (is (= [graphic 0x8008 -32768]
               [(:id patch-layer) (:tag patch-layer) (cdx/integer (get-in patch-layer [:properties 0xa]) true)]))
        (is (= {face pink duplicate-face pink} (:ring-fills copied)))
        (is (= 2 (count (fill-curves copied))))
        (is (every? empty? [(:ring-fills cleared) (:ring-fills broken) (fill-curves cleared) (fill-curves broken)]))))))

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
