(ns molsketch-cljs.ket-test
  (:require [cljs.test :refer [deftest is]]
            [molsketch-cljs.formats.ket :as ket]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.model :as m]
            ["fs" :as fs]))

(defn source [node molecule]
  (.stringify js/JSON (clj->js {:root {:nodes (into [{:$ref "mol0"}] node)} :mol0 molecule})))

(def molecule {:type "molecule"
               :atoms [{:label "C" :location [0 0 0]}
                       {:label "O" :location [1 0 0] :isotope 18 :charge -1 :mapping 1}
                       {:label "N" :location [1 1 0]}]
               :bonds [{:type 1 :atoms [0 1] :stereo 6} {:type 2 :atoms [1 2]}]})

(deftest ket-keeps-the-drawing-editable
  (let [text (.stringify js/JSON (clj->js {:blocks [{:type "unstyled" :text "H2O"
                                                    :inlineStyleRanges [{:offset 1 :length 1 :style "SUBSCRIPT"}]}
                                                   {:type "unstyled" :text "Na+"
                                                    :inlineStyleRanges [{:offset 0 :length 2 :style "CUSTOM_FONT_SIZE_20px"}
                                                                        {:offset 2 :length 1 :style "SUPERSCRIPT"}]}]}))
        document (ket/read (source [{:type "arrow" :data {:mode "open-angle" :pos [[2 0 0] [4 0 0]]}}
                                    {:type "plus" :location [1.5 0 0]}
                                    {:type "text" :data {:position {:x 3 :y 1 :z 0} :content text}}]
                                   molecule))
        length (get-in m/blank [:style :bond-length])
        [arrow plus caption] (map val (sort-by key (:objects document)))]
    (is (= {:elem :O :pos [length 0] :isotope 18 :charge -1 :atom-map 1} (get-in document [:nodes 2])))
    (is (= [length (- length)] (get-in document [:nodes 3 :pos])))
    (is (= {:nodes #{1 2} :ends [1 2] :order 1 :display :hash :mol-stereo 6} (get-in document [:bonds 4])))
    (is (= :open (:head-type arrow)))
    (is (= [(* length 4) 0] (:to arrow)))
    (is (= :plus (:kind plus)))
    (is (= "H2O\nNa+" (:text caption)))
    (is (= {:text "2" :face 32} (second (:runs caption))))
    (is (= {:text "+" :face 64} (last (:runs caption))))
    (let [[h two _ sodium charge] (:runs (typography/layout (merge m/reference-style (:style caption)) (:runs caption)))]
      (is (= (get-in m/blank [:style :font-size]) (:size h)))
      (is (= (* (get-in m/blank [:style :font-size]) (/ 20 14)) (:size sodium)))
      (is (> (:y two) (:y h)))
      (is (< (:y charge) (:y sodium))))
    (is (= document (svg/read (svg/write document))))))

(deftest ket-centres-the-first-caption-line-on-the-source-anchor
  (let [document (ket/read (fs/readFileSync "test/fixtures/transfer/ketcher-conditions.ket" "utf8"))
        {:keys [style objects]} document
        [_ arrow above below] (map val (sort-by key objects))
        y (get-in arrow [:to 1])
        line-bounds (fn [caption line]
                      (let [layout (typography/layout (merge style (:style caption)) (:runs caption))]
                        (typography/placed-bounds (update layout :runs #(filter (fn [run] (= line (:line run))) %))
                                                  "start" (:pos caption))))
        [[_ upper-top] [_ upper-bottom]] (line-bounds above 0)
        [[_ lower-top] [_ lower-bottom]] (line-bounds below 0)
        [[_ next-top]] (line-bounds below 1)
        source-centre (* 0.63 (:bond-length style))]
    (is (= :open (:head-type arrow)))
    (is (< upper-top (* -0.6 (:bond-length style)) upper-bottom (- y (:line-width style))))
    (is (< (+ y (:line-width style)) lower-top source-centre lower-bottom))
    (is (< (- source-centre 2) (/ (+ lower-top lower-bottom) 2) (+ source-centre 2)))
    (is (< (+ lower-bottom 1) next-top))
    (is (= document (svg/read (svg/write document))))))

(deftest ket-rejects-unrepresented-data
  (is (thrown-with-msg? js/Error #"Unsupported drawing object" (ket/read (source [{:type "image"}] molecule))))
  (is (thrown-with-msg? js/Error #"Unsupported atom fields" (ket/read (source [] (assoc-in molecule [:atoms 0 :alias] "R")))))
  (is (thrown-with-msg? js/Error #"Invalid bond endpoints" (ket/read (source [] (assoc-in molecule [:bonds 0 :atoms] [0 3]))))))
