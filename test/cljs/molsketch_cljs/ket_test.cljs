(ns molsketch-cljs.ket-test
  (:require [cljs.test :refer [deftest is]]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.ket :as ket]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]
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

(deftest ket-keeps-a-measured-caption-width-and-its-relative-formatting
  (let [file (fs/readFileSync "test/fixtures/transfer/ketcher-caption-box.ket" "utf8")
        document (ket/read file)
        [[_ annotation] [_ condition] [_ workup]] (sort-by key (:objects document))
        style #(merge (:style document) (:style %))
        layout #(typography/layout (style %) (:runs % [{:text (:text %)}]))
        length (get-in document [:style :bond-length])
        [h two o reflux] (:runs (layout condition))
        source (ket/parse-json file)
        anchored (ket/caption length (get-in source [:root :nodes 1 :data]))
        contacts #(drawing/atom-label-contact document [{:box (v/points-box (drawing/caption-corners document %))}] #{})
        unmeasured (-> source
                       (assoc-in [:root :nodes 1 :data :pos 2 :x] 3)
                       clj->js js/JSON.stringify ket/read)
        fallback (val (first (sort-by key (:objects unmeasured))))]
    (is (< (abs (- (* 1.5 length) (:width (layout annotation)))) 1e-8))
    (is (< (abs (- (* 1.12 length) (:width (layout condition)))) 1e-8))
    (is (= 32 (get-in two [:run :face])))
    (is (= (:size h) (:size o)))
    (is (< (abs (- (/ (:size h) (:size reflux)) (/ 20 14))) 1e-8))
    (is (seq (contacts anchored)))
    (is (empty? (contacts annotation)))
    (is (= (first (:pos anchored)) (first (:pos annotation))))
    (is (< 0 (- (second (:pos annotation)) (second (:pos anchored))) (* 0.3 length)))
    (is (= 10 (:font-size (style workup)) (:font-size (style fallback))))
    (is (= document (svg/read (svg/write document))))))

(deftest ket-imports-editable-shapes-and-arrow-styles
  (let [objects [{:type "simpleObject" :data {:mode "rectangle" :pos [[-1 1] [2 -2]]}}
                 {:type "simpleObject" :data {:mode "ellipse" :pos [[4 3] [2 -1]]}}
                 {:type "simpleObject" :data {:mode "line" :pos [[1 -3] [4 -2]]}}]
        modes {"filled-bow" [:normal :full :none :solid :solid]
               "dashed-open-angle" [:normal :full :none :open :dash]
               "failed" [:no-go :full :none :solid :solid]
               "retrosynthetic" [:retrosynthetic :full :none :open :solid]
               "both-ends-filled-triangle" [:both :full :full :solid :solid]
               "equilibrium-filled-triangle" [:equilibrium :full :full :solid :solid]
               "equilibrium-filled-half-bow" [:equilibrium :half-left :half-left :solid :solid]
               "equilibrium-open-angle" [:equilibrium :half-left :half-left :open :solid]}
        arrow #(hash-map :type "arrow" :data {:mode % :pos [[0 0] [4 0]]})
        document (ket/read (source (into objects (map arrow (keys modes))) molecule))
        length (get-in document [:style :bond-length])
        [rect oval line & typed] (map val (sort-by key (:objects document)))]
    (is (= [:rectangle :oval] (mapv :shape [rect oval])))
    (is (= [[(* 0.5 length) (* 0.5 length)] [(* 3 length) (- length)]] (mapv :center [rect oval])))
    (is (= [:none [length (* 3 length)] [(* 4 length) (* 2 length)]]
           ((juxt :arrow-type :from :to) line)))
    (doseq [[[mode expected] object] (map vector modes typed)]
      (is (= expected [(:arrow-type object :normal) (arrows/head-shape object) (arrows/tail-shape object)
                       (:head-type object :solid) (:line-type object :solid)]) mode))
    (is (= :cross (:no-go (first (filter #(= :no-go (:arrow-type %)) typed)))))
    (is (= document (svg/read (svg/write document))))))

(deftest ket-preserves-the-side-and-rise-of-elliptical-arrows
  (let [arrow (fn [height]
                (-> (source [{:type "arrow" :data {:mode "elliptical-arc-arrow-open-half-angle"
                                                   :pos [[1 2] [5 -1]] :height height}}] molecule)
                    ket/read :objects vals first))
        length (get-in m/blank [:style :bond-length])]
    (doseq [[height shape] [[1.4 :half-left] [-0.75 :half-right]]]
      (let [{:keys [from to] :as object} (arrow height)
            center (v/translate from (v/scale (v/displacement from to) 0.5))
            midpoint (curves/point (arrows/path object) 0.5)
            across (arrows/normal (v/normalize (v/displacement from to) 1))]
        (is (= :open (:head-type object)))
        (is (= shape (arrows/head-shape object)))
        (is (< (abs (+ (* height length) (v/inner-product (v/displacement center midpoint) across))) 1e-8))))
    (is (nil? (:arc (arrow 0))))
    (is (thrown-with-msg? js/Error #"Invalid elliptical arrow height" (arrow "1")))))

(deftest ket-queries-survive-compatible-editable-formats
  (let [document (ket/read (fs/readFileSync "test/fixtures/transfer/ketcher-query.ket" "utf8"))
        atom-queries (fn [document]
                       (mapv (fn [[_ node]]
                               (cond-> (select-keys node [:element-list :ring-bond-count :substitution-count])
                                 (:element-list node) (update :element-list dissoc :nickname?)))
                             (sort-by key (:nodes document))))
        bond-queries #(mapv (fn [[_ bond]] (select-keys bond [:query-order :topology]))
                            (sort-by key (:bonds %)))]
    (is (= [{:element-list {:elements [:N :O] :exclude? false}}
            {:ring-bond-count :none :substitution-count {:exact 2}}
            {:element-list {:elements [:F :Cl] :exclude? true}}
            {:element-list {:elements [] :generic-names ["A"] :exclude? false}}]
           (atom-queries document)))
    (is (= [{:query-order :single-or-double :topology :chain}
            {:query-order :any}
            {:query-order :double-or-aromatic}]
           (bond-queries document)))
    (doseq [reopened [(-> document svg/write svg/read)
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)
                      (-> document cdxml/write cdxml/read)
                      (-> document molfile/write-v3000 molfile/read)]]
      (is (= (atom-queries document) (atom-queries reopened)))
      (is (= (bond-queries document) (bond-queries reopened))))))

(deftest ket-distinguishes-hydrogen-queries-from-written-isotopes
  (let [molecule {:type "molecule"
                  :atoms [{:label "N" :location [0 0 0] :hCount 2 :unsaturatedAtom true}
                          {:label "D" :location [1 0 0] :isotope 0}
                          {:label "C" :location [0 1 0] :hCount 1 :ringBondCount -2 :substitutionCount -2}]
                  :bonds [{:type 1 :atoms [0 1]} {:type 6 :atoms [0 2] :topology 1}]}
        document (ket/read (source [] molecule))
        reopened (-> document molfile/write-v3000 molfile/read)]
    (doseq [drawing [document reopened]]
      (is (= [1 0] (mapv #(get-in drawing [:nodes % :hydrogen-query]) [1 3])))
      (is (= :unsaturated (get-in drawing [:nodes 1 :unsaturation])))
      (is (= [:H 2] ((juxt :elem :isotope) (get-in drawing [:nodes 2]))))
      (is (= :as-drawn (get-in drawing [:nodes 3 :ring-bond-count])))
      (is (= {:as-drawn true} (get-in drawing [:nodes 3 :substitution-count])))
      (is (= {:query-order :single-or-aromatic :topology :ring}
             (select-keys (get-in drawing [:bonds 5]) [:query-order :topology]))))
    (is (thrown-with-msg? js/Error #"only support H0" (cdxml/write document)))
    (is (thrown-with-msg? js/Error #"Exact implicit hydrogen queries"
          (ket/read (source [] (assoc-in molecule [:atoms 0 :implicitHCount] 2)))))))

(deftest ket-rejects-unrepresented-data
  (is (thrown-with-msg? js/Error #"Unsupported drawing object" (ket/read (source [{:type "image"}] molecule))))
  (is (thrown-with-msg? js/Error #"Unsupported shape polyline"
        (ket/read (source [{:type "simpleObject" :data {:mode "polyline" :pos [[0 0] [1 1] [2 0]]}}] molecule))))
  (is (thrown-with-msg? js/Error #"Degenerate rectangle"
        (ket/read (source [{:type "simpleObject" :data {:mode "rectangle" :pos [[0 0] [0 1]]}}] molecule))))
  (is (thrown-with-msg? js/Error #"Unsupported arrow style multitail"
        (ket/read (source [{:type "arrow" :data {:mode "multitail" :pos [[0 0] [1 0]]}}] molecule))))
  (is (thrown-with-msg? js/Error #"Unsupported atom fields" (ket/read (source [] (assoc-in molecule [:atoms 0 :alias] "R")))))
  (is (thrown-with-msg? js/Error #"Unsupported exact ring-bond count 4"
        (ket/read (source [] (assoc-in molecule [:atoms 0 :ringBondCount] 4)))))
  (is (thrown-with-msg? js/Error #"Invalid or unsupported element list"
        (ket/read (source [] (assoc-in molecule [:atoms 0]
                                     {:type "atom-list" :elements ["Q" "N"] :location [0 0 0]})))))
  (is (thrown-with-msg? js/Error #"Invalid bond endpoints" (ket/read (source [] (assoc-in molecule [:bonds 0 :atoms] [0 3]))))))
