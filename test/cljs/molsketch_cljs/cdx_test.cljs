(ns molsketch-cljs.cdx-test
  (:require [cljs.test :refer-macros [deftest is]]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.model-test :refer [ethanol]]
            ["fs" :as fs]))

(deftest lossless-binary-tree
  (let [tree {:tag 0x8000 :id 0 :properties {0x4001 [1 2 3 4]}
              :children [{:tag 0x8003 :id 100 :properties {0x204 (vec (range 16))} :children []}]}
        encoded (cdx/write tree)
        parsed (cdx/read encoded)]
    (is (= tree (dissoc parsed :header :trailer)))
    (is (= (vec encoded) (vec (cdx/write parsed))))
    (is (thrown? js/Error (cdx/read (.slice encoded 0 30))))))

(deftest molecule-roundtrip
  (let [restored (-> ethanol chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= 3 (count (:nodes restored))))
    (is (= #{1 2} (get-in restored [:bonds 4 :nodes])))
    (is (= :O (get-in restored [:nodes 3 :elem])))
    (is (= [24 0] (get-in restored [:nodes 3 :pos])))))

(deftest edited-document-roundtrip
  (let [document (-> ethanol chemdraw/write cdx/write cdx/read chemdraw/read)
        moved (m/transform-selection document #{[:nodes 3]} #(v/translate % [7 9]))
        result (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)
        selected (-> document (m/selected-document #{[:nodes 2] [:nodes 3]})
                     chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= [31 9] (get-in result [:nodes 3 :pos])))
    (is (= 2 (count (:bonds result))))
    (is (= 2 (count (:nodes selected))))
    (is (= 1 (count (:bonds selected))))))

(deftest declared-character-sets-and-styled-unicode
  (is (= "…" (text/decode [201] 10000)))
  (is (= "É" (text/decode [201] 1252)))
  (let [runs [{:text "αβ…" :font "Arial" :face 1 :size 12 :color "#e54438"}
              {:text "−2" :font "Helvetica" :face 64 :size 10 :color "#21773f"}]
        document (assoc ethanol :objects {20 {:kind :text :pos [40 30] :text "αβ…−2" :runs runs}})
        restored (-> document chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= "αβ…−2" (get-in restored [:objects 20 :text])))
    (is (= runs (mapv #(select-keys % [:text :font :face :size :color]) (get-in restored [:objects 20 :runs]))))))

(deftest local-reference
  (when-let [path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [tree (cdx/read (fs/readFileSync path))
          restored (cdx/read (cdx/write tree))
          document (chemdraw/read tree)
          graphic (svg/write document)
          id (first (sort (keys (:nodes document))))
          moved (m/transform-selection document #{[:nodes id]} #(v/translate % [5 2]))
          moved-tree (chemdraw/write moved)
          moved-back (-> moved-tree cdx/write cdx/read chemdraw/read)]
      (is (= tree restored))
      (is (= tree (chemdraw/write document)))
      (is (> (count (:nodes document)) 400))
      (is (> (count (:bonds document)) 400))
      (is (= 13 (count (filter #(= :arrow (:kind %)) (vals (:objects document))))))
      (is (= "Helvetica" (get-in document [:style :font])))
      (is (= 10 (get-in document [:style :font-size])))
      (is (= "…" (get-in document [:objects 192 :text])))
      (is (= 0.907073974609375 (get-in document [:style :line-width])))
      (is (= (:style m/blank) (:style document)) "New drawings must use the user's actual reference settings")
      (is (every? #(= (get-in m/blank [:style :font-size]) (:size %)) (mapcat :label-runs (vals (:nodes document)))))
      (is (< (abs (- (get-in m/blank [:style :bond-length]) (m/median-bond-length document))) 0.01))
      (is (= (count (:nodes document)) (count (:nodes moved-back))))
      (is (= (get-in moved [:nodes id :pos]) (get-in moved-back [:nodes id :pos])))
      (is (= (:properties tree) (:properties moved-tree)))
      (is (not (.includes graphic "NaN"))))))

(deftest local-reference-typography
  (when-let [path (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [document (-> (fs/readFileSync path) cdx/read chemdraw/read)
          differences
          (for [[id node] (:nodes document) :when (:label-box node)
                :let [expected (flatten (:label-box node))
                      computed (flatten (:box (drawing/label-layout (update-in document [:nodes id] dissoc :label-box) id)))
                      error (reduce max 0 (map #(abs (- %1 %2)) expected computed))]]
            {:atom id :label (:label node) :error error})
          worst (take 5 (sort-by :error > differences))]
      (is (> (count differences) 100))
      (println "Reference typography:" (count differences) "labels; largest bound difference" (:error (first worst)) "pt")
      (is (< (:error (first worst)) 0.025) (str "Largest label-bound errors: " worst)))))
