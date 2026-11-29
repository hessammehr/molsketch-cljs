(ns molsketch-cljs.crossing-order-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.selection :as selection]
            ["fs" :as fs]))

(defn- layout [specs]
  (reduce (fn [document [i [id start end properties]]]
            (let [a (inc (* 2 i)) b (inc a)]
              (-> document
                  (assoc-in [:nodes a] {:pos start})
                  (assoc-in [:nodes b] {:pos end})
                  (assoc-in [:bonds id] (merge {:nodes #{a b} :ends [a b] :order 1 :display :solid} properties)))))
          m/blank (map-indexed vector specs)))

(defn- layers [document]
  (into #{} (map (juxt :over :under)) (drawing/bond-crossings document)))

(def crossing-stack
  (layout [[101 [40 70] [150 70] {:order 2 :double-side 0}]
           [102 [70 43] [70 97] {:display :wedge}]
           [103 [120 48] [120 94] {:display :bold}]
           [104 [178 70] [198 70] {:display :dash}]]))

(deftest overlapping-paint-bands-do-not-cut-gaps-in-each-other
  (let [document (-> crossing-stack
                     (assoc-in [:nodes 1 :paint-band] 0)
                     (assoc-in [:nodes 3 :paint-band] 0)
                     (assoc-in [:nodes 5 :paint-band] 1))]
    (is (= #{[102 101]} (layers document)))
    (is (= 1 (get (m/paint-bands document) [:bonds 103])))
    (is (= (layers document) (layers (-> document svg/write svg/read))))
    (let [overlaid (-> document
                       (assoc-in [:nodes 1 :paint-band] 2)
                       (assoc-in [:bonds 101 :order] 1))]
      (is (= 101 (selection/bond-at overlaid [120 70] 2))
          "Visible paint order wins where both bonds touch the pointer"))))

(deftest move-one-crossing-without-editing-any-chemistry-or-other-crossings
  (let [original crossing-stack
        start (editor/create original)
        swapped (editor/set-crossing-order start 101 102)
        document (editor/document swapped)
        artwork (drawing/bond-artwork document)
        unlayered #(update % :bonds update-vals (fn [bond] (dissoc bond :z-order)))]
    (is (= #{[102 101] [103 101]} (layers original)))
    (is (= #{[101 102] [103 101]} (layers document)))
    (is (= (unlayered original) (unlayered document)))
    (is (identical? (get-in original [:bonds 104]) (get-in document [:bonds 104])))
    (is (some #(= :polygon (first %)) (nth (artwork 102) 2)))
    (is (= original (editor/document (editor/undo swapped))))
    (is (= document (editor/document (editor/redo (editor/undo swapped)))))
    (is (identical? document (drawing/set-crossing-order document 101 102)))
    (doseq [reopened [(-> document svg/write svg/read)
                      (-> document cdxml/write cdxml/read)
                      (-> document chemdraw/write-binary cdx/read chemdraw/read)]]
      (is (= (layers document) (layers reopened)))
      (is (= (select-keys (:bonds (unlayered document)) [101 102 103])
             (update-vals (select-keys (:bonds (unlayered reopened)) [101 102 103])
                          #(select-keys % [:nodes :ends :order :display :double-side])))))))

(deftest reject-a-stack-that-would-reverse-another-crossing
  (let [base (layout [[101 [40 70] [142 70] {}]
                      [102 [66 45] [121 100] {}]
                      [103 [50 95] [140 35] {}]])
        state (editor/create base)
        rejected (editor/set-crossing-order state 101 103)]
    (is (= #{[103 102] [103 101] [102 101]} (layers base)))
    (is (= "This swap would reverse another crossing" (:message rejected)))
    (is (= (:history state) (:history rejected)))
    (is (= #{[103 101] [103 102] [101 102]} (layers (drawing/set-crossing-order base 101 102))))
    (is (thrown-with-msg? js/Error #"Choose two bonds that cross" (drawing/set-crossing-order base 101 101)))))

(deftest crossing-order-handles-shared-and-out-of-range-layer-values
  (doseq [values [[-32768 -32768 -32768] [32767 32767 32767] [70000 70001 70002]]]
    (let [original (reduce (fn [doc [id z]] (assoc-in doc [:bonds id :z-order] z))
                           crossing-stack (map vector [101 102 103] values))
          edited (drawing/set-crossing-order original 101 102)]
      (is (= #{[101 102] [103 101]} (layers edited)))
      (is (every? #(<= -32768 % 32767) (map #(get-in edited [:bonds % :z-order]) [101 102 103])))
      (is (= (layers edited) (layers (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)))))))

(deftest reorder-the-reference-vancomycin-crossing
  (when-let [filename (.-MOLSKETCH_REFERENCE_CDXML js/process.env)]
    (let [original (cdxml/read (fs/readFileSync filename "utf8"))
          before (layers original)
          edited (drawing/set-crossing-order original 5310 5332)
          expected (conj (disj before [5332 5310]) [5310 5332])]
      (is (before [5332 5310]))
      ;; The source lists 5307 as well, but its wedge ends above this stroke.
      (is (not (before [5332 5307])))
      (is (= expected (layers edited)))
      (is (identical? (:nodes original) (:nodes edited)))
      (is (identical? (:objects original) (:objects edited)))
      (doseq [reopened [(-> edited cdxml/write cdxml/read)
                        (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]]
        (is (= expected (layers reopened)))
        (is (= (set (keys (:nodes original))) (set (keys (:nodes reopened)))))
        (is (= (update-vals (:bonds original) #(select-keys % [:ends :order :display :double-side]))
               (update-vals (:bonds reopened) #(select-keys % [:ends :order :display :double-side]))))
        (is (= (:schemes original) (:schemes reopened)))))))

(deftest crossing-order-command-uses-the-same-bonds-as-the-snapshot
  (async done
    (let [document crossing-stack
          {:keys [crossings revision]} (agent/inspect document #{})]
      (is (= #{[102 101] [103 101]} (into #{} (map (juxt :over :under)) crossings)))
      (is (= #{[70 70] [120 70]} (set (map :at crossings))))
      (-> (agent/apply-plan document #{} {:version 1 :base revision
                                         :commands [{:op "crossing-order" :over 101 :under 102}]})
          (.then (fn [result]
                   (is (= #{[101 102] [103 101]} (layers (:document result))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))
