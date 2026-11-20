(ns molsketch-cljs.brackets
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def shapes #{:square :round :curly})

(defn pair [shape [ax ay] [bx by]]
  (let [left (min ax bx) right (max ax bx) top (min ay by) bottom (max ay by)
        lip (/ (- bottom top) (if (= shape :square) 12 6))
        base {:kind :bracket :bracket-type shape}]
    [(assoc base :from [left bottom] :to [left top] :lip [lip 0])
     (assoc base :from [right top] :to [right bottom] :lip [(- lip) 0])]))

(defn add-pair [document shape from to style]
  (when (and (shapes shape) (every? #(> (abs %) 1e-6) (v/displacement from to)))
    (let [id (m/next-id document)
          ids [id (inc id)]
          items (set (map #(vector :objects %) ids))
          marks (map #(cond-> % (seq style) (assoc :style style)) (pair shape from to))]
      (m/group-items (update document :objects into (map vector ids marks)) items))))

(defn geometry [{:keys [from to bracket-type lip]}]
  (let [axis (v/displacement from to)
        point (fn [along across] (v/translate from (v/translate (v/scale axis along) (v/scale lip across))))
        a (point 0 1)
        b (point 1 1)]
    (case bracket-type
      :square {:polyline [a from to b]}
      :round {:curves [[a (point 0.24 -0.34) (point 0.76 -0.34) b]]}
      :curly {:curves [[a (point 0 0.50) (point 0.12 0.50) (point 0.25 0.50)]
                        [(point 0.25 0.50) (point 0.38 0.50) (point 0.49 0.50) (point 0.5 0)]
                        [(point 0.5 0) (point 0.51 0.50) (point 0.62 0.50) (point 0.75 0.50)]
                        [(point 0.75 0.50) (point 0.88 0.50) (point 1 0.50) b]]})))

(defn outline [{:keys [polyline curves]}]
  (or polyline (curves/bounds-points curves)))

(defn label-position [{:keys [from to lip]}]
  (let [[x y] (last (sort-by (juxt second first) [from to]))
        clearance (max 1.5 (* 0.55 (v/len lip)))]
    [(+ x clearance (max 0 (first lip))) (+ y clearance)]))
