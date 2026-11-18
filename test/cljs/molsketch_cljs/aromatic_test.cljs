(ns molsketch-cljs.aromatic-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.emf-test :refer [records]]))

(deftest benzene-switches-appearance-while-keeping-its-chemical-graph
  (async done
    (-> (chemistry/read-smiles "c1ccccc1")
        (.then (fn [benzene]
                 (-> (chemistry/aromatic-depiction benzene #{} :circle)
                     (.then (fn [{:keys [document]}]
                              (let [system (-> document m/current-aromatic first :systems first)
                                    [tag attrs] (drawing/delocalized-shape document system)
                                    broken (assoc-in document [:bonds (first (sort (:bonds system))) :order] 3)
                                    copied (first (m/append-document document document [50 0]))]
                                (is (= :circle tag))
                                (is (= (get-in document [:style :line-width]) (:stroke-width attrs)))
                                (is (< (abs (- 6.858 (:r attrs))) 0.003))
                                (is (= (:bonds benzene) (:bonds document)))
                                (is (= 2 (count (m/current-aromatic copied))))
                                (is (empty? (m/current-aromatic broken)))
                                (is (= document (svg/read (svg/write document))))
                                (is (some #(str/includes? % "SVG or EMF") (chemdraw/bond-warnings document)))
                                (is (= 1 (count (filter (fn [[tag]] (= 42 tag)) (records (emf/write document))))))
                              (js/Promise.all #js [(chemistry/write-smiles document)
                                                   (chemistry/aromatic-depiction document #{} :bonds)
                                                   (js/Promise.resolve benzene)])))))))
        (.then (fn [results]
                 (is (= "c1ccccc1" (aget results 0)))
                 (is (= (aget results 2) (:document (aget results 1)))) (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest ring-perception-distinguishes-fused-aromatic-and-localized-edges
  (async done
    (let [inputs ["c1ccc2ccccc2c1" "c1ccc2[nH]ccc2c1" "C1=CC=CC=CC=C1" "c1ccc2c(c1)CCC2" "Cn1c(=O)c2c(ncn2C)n(C)c1=O"]]
      (-> (js/Promise.all (into-array (map chemistry/read-smiles inputs)))
          (.then (fn [molecules]
                   (js/Promise.all (into-array (map #(chemistry/aromatic-depiction % #{} :circle) (array-seq molecules))))))
          (.then (fn [results]
                   (let [documents (mapv :document (array-seq results))
                         systems (mapv #(mapcat :systems (m/current-aromatic %)) documents)
                         [naphthalene indole nonaromatic indane caffeine] (mapv first systems)
                         contours (mapv #(drawing/delocalized-shape %1 %2) (take 2 documents) [naphthalene indole])]
                     (is (= [10 9 nil 6] (mapv #(when % (count (:boundary %))) [naphthalene indole nonaromatic indane])))
                     (is (= [2 2] (mapv #(count (:seams %)) [naphthalene indole])))
                     (is (= [2 2] (mapv #(count (nth % 2)) contours)))
                     (is (not (:fused? indane)))
                     (is (:fused? caffeine))
                     (is (nil? (drawing/delocalized-shape (peek documents) caffeine)))
                     (is (some #(= 5 (first %)) (records (emf/write (first documents))))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
