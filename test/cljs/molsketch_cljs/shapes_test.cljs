(ns molsketch-cljs.shapes-test
  (:require [cljs.test :refer-macros [deftest is]]
            [molsketch-cljs.arrows-test :refer [native-cubic-paths path-difference]]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def native-sheet "test/fixtures/native/graphic-controls-native")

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
    (is (some #(re-find #"graphic circle overlaps" %) (chemdraw/export-warnings document)))
    (is (some #(re-find #"graphic circle overlaps" %) (cdxml/export-warnings document)))
    (is (not-any? #(re-find #"graphic circle overlaps" %)
                  (chemdraw/export-warnings (update document :objects dissoc 504))))))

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
