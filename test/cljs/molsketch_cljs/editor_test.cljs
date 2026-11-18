(ns molsketch-cljs.editor-test
  (:require [cljs.test :refer-macros [deftest is]]
            [molsketch-cljs.editor :as e]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.model-test :refer [ethanol]]))

(deftest drag-is-one-transaction
  (let [state (-> (e/create ethanol)
                  (e/pointer-down [0 0] {})
                  (e/pointer-move [1 1] {})
                  (e/pointer-move [2 2] {}))]
    (is (empty? (get-in state [:history :past])))
    (is (= [2 2] (get-in (e/document state) [:nodes 1 :pos])))
    (is (= ethanol (e/document (e/cancel state))))
    (let [committed (e/pointer-up state [5 5] {})]
      (is (= 1 (count (get-in committed [:history :past]))))
      (is (= ethanol (e/document (e/undo committed)))))))

(deftest drawing-and-joining
  (let [state (-> (e/create m/blank) (assoc :tool :bond)
                  (e/pointer-down [0 0] {}) (e/pointer-up [14 0] {}))
        doc (e/document state)]
    (is (= 2 (count (:nodes doc))))
    (is (= 1 (count (:bonds doc))))
    (is (= 1 (count (get-in state [:history :past])))))
  (let [doc (:document (construction/ring m/blank {:at [0 0] :size 6 :alternating? true}))
        bond-id (first (keys (:bonds doc)))
        fused (:document (construction/ring doc {:bond bond-id :size 6}))]
    (is (= 6 (count (:nodes doc))))
    (is (= 3 (count (filter #(= 2 (:order %)) (vals (:bonds doc))))))
    (is (= 10 (count (:nodes fused))))
    (is (= 11 (count (:bonds fused))))))

(deftest deleted-items-leave-the-selection
  (let [state (assoc (e/create ethanol) :selection #{[:nodes 2]} :hover [:bonds 4])
        result (e/commit state (m/delete-selection ethanol #{[:nodes 2]}))]
    (is (empty? (:selection result)))
    (is (nil? (:hover result)))))

(deftest panning-uses-screen-movement
  (let [state (-> (e/create ethanol)
                  (e/pointer-down [0 0] {:pan true :client [100 100]})
                  (e/pointer-move [10 10] {:client [125 125]})
                  (e/pointer-move [10 10] {:client [150 150]}))]
    (is (= -40 (get-in state [:view :x])))
    (is (= -40 (get-in state [:view :y])))
    (is (empty? (get-in state [:history :past])))))

(deftest fitted-view-centres-the-drawing-in-the-real-viewport
  (let [{:keys [x y zoom]} (e/fitted-view [10 20 610 1020] [900 740])]
    (is (= 0.66 zoom))
    (is (< (abs (- 310 (+ x (/ 900 (* 2 zoom))))) 1e-8))
    (is (< (abs (- 520 (+ y (/ 740 (* 2 zoom))))) 1e-8)))
  (is (pos? (:zoom (e/fitted-view [0 0 0 0] [30 30])))))
