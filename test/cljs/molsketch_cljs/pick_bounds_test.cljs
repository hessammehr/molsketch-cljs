(ns molsketch-cljs.pick-bounds-test
  (:require [cljs.test :refer-macros [deftest is]]
            [molsketch-cljs.pick-bounds :as pick-bounds]
            [molsketch-cljs.util :as v]))

(deftest bounds-queries-preserve-paint-order
  (let [entries (into [{:id :long :box [-200 0 140 0]}]
                      (for [id (range 45)
                            :let [x (- (mod (* id 17) 90) 45)
                                  y (- (mod (* id 7) 50) 25)]]
                        {:id id :box [x y (+ x 5) (+ y 3)]}))
        entries (conj entries {:id :front :box [-1 -1 1 1]} {:id :undrawn})
        tree (pick-bounds/index :box entries)]
    (doseq [point [[-201 0] [-200 0] [-40 -23] [-12 2] [-1 0] [0 0] [1 1] [12 -7] [140 0] [200 0]]
            radius [0 1 5 100]]
      (let [query (v/segment-box [point point] radius)
            expected (filter (fn [{:keys [box]}] (and box (v/boxes-intersect? query box))) entries)]
        (is (= expected (pick-bounds/nearby tree point radius)))))
    (is (empty? (pick-bounds/nearby (pick-bounds/index :box []) [0 0] 10)))))
