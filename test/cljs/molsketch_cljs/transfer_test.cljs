(ns molsketch-cljs.transfer-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.printing :as printing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.cdxml-test :refer [source]]))

(deftest cdxml-file-and-text-share-the-import-path
  (async done
    (-> (transfer/read-text source)
        (.then (fn [document]
                 (is (= source (cdxml/write document)) "Text detection keeps trailing whitespace")
                 (transfer/read-file #js {:name "drawing.CDXML" :text (fn [] (js/Promise.resolve source))})))
        (.then (fn [document]
                 (is (= 2 (count (:nodes document))))
                 (is (= source (cdxml/write document)))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest svg-clipboard-url-retains-editable-data-and-unicode
  (async done
    (let [document (assoc-in (cdxml/read source) [:objects 99]
                             {:kind :text :pos [40 20] :text "ΔG° & λ — 𝛼"})
          text (svg/write document)
          clipboard-text (svg/data-url text)]
      (is (svg/data-url? clipboard-text))
      (-> (transfer/read-text (str " " clipboard-text "\n"))
          (.then (fn [restored]
                   (is (= document restored))
                   (is (= text (svg/write restored)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest print-page-uses-selection-artwork-at-its-vector-size
  (let [document (assoc m/blank :objects {1 {:kind :text :pos [18 23] :text "H⁺ & ΔG°"}
                                         2 {:kind :text :pos [65 90] :text "Omit this caption"}})
        selected (m/selected-document document #{[:objects 1]})
        {:keys [width height] :as frame} (drawing/export-frame selected)
        page (printing/page selected)]
    (is (str/includes? page (xml/hiccup (svg/artwork selected frame))))
    (is (str/includes? page (str "@page{size:" (max 36 (js/Math.ceil width)) "pt "
                                 (max 36 (js/Math.ceil height)) "pt;margin:0}")))
    (is (str/includes? page "H⁺ &amp; ΔG°"))
    (is (not (str/includes? page "Omit this caption")))
    (is (not (str/includes? page "<metadata")))))
