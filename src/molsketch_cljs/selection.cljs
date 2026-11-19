(ns molsketch-cljs.selection
  (:require [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]))

(defn inside-box? [[left top right bottom] [x y]]
  (and (<= left x right) (<= top y bottom)))

(defn inside-polygon? [polygon [x y :as point]]
  (when (>= (count polygon) 3)
    (let [edges (map vector polygon (concat (rest polygon) [(first polygon)]))]
      (or (some (fn [[a b]] (< (if (< (v/distance a b) 1e-9) (v/distance a point)
                                   (v/distance-line-section a b point)) 1e-8)) edges)
          (odd? (count (filter (fn [[[ax ay] [bx by]]]
                                 (and (not= (> ay y) (> by y))
                                      (< x (+ ax (* (- bx ax) (/ (- y ay) (- by ay))))))) edges)))))))

(defn object-box [document id]
  (drawing/bounds document [] [id]))

(defn box-corners [[l t r b]] [[l t] [r t] [r b] [l b]])

(defn enclosed-items [document inside?]
  (set (concat (for [[id node] (:nodes document) :when (inside? (:pos node))] [:nodes id])
               (for [[id object] (:objects document)
                     :when (and (not (:bracket-members object)) (every? inside? (box-corners (object-box document id))))]
                 [:objects id]))))

(defn rectangle [document [x1 y1] [x2 y2]]
  (enclosed-items document #(inside-box? [(min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)] %)))

(defn lasso [document polygon] (enclosed-items document #(inside-polygon? polygon %)))
