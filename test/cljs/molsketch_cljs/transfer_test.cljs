(ns molsketch-cljs.transfer-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.svg :as svg]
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
