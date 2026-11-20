(ns molsketch-cljs.shapes
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

(defn from-corners [shape [x1 y1 :as from] [x2 y2 :as to]]
  (let [[x y :as center] (curves/interpolate from to 0.5)
        rx (/ (abs (- x2 x1)) 2)
        ry (/ (abs (- y2 y1)) 2)]
    (when (> (* rx ry) 1e-10)
      (let [[major minor] (if (and (= shape :oval) (> ry rx))
                            [[x (+ y ry)] [(- x rx) y]]
                            [[(+ x rx) y] [x (+ y ry)]])]
        {:kind :shape :shape shape :center center :major major :minor minor}))))

(defn stroke-width [shape style]
  (if (:bold? shape) (:bold-width style) (:line-width style)))

(defn corners [{:keys [center major minor]}]
  (let [u (v/displacement center major)
        w (v/displacement center minor)]
    [(v/translate center (v/translate u w))
     (v/translate center (v/displacement w u))
     (v/displacement (v/translate u w) center)
     (v/translate center (v/displacement u w))]))

(defn- rectangle-path [vertices radius]
  (let [previous (cons (peek vertices) vertices)
        following (conj (subvec vertices 1) (first vertices))]
    (if (pos? radius)
      (let [round (fn [corner adjacent]
                    (curves/interpolate corner adjacent (min 0.5 (/ radius (v/distance corner adjacent)))))
            k (* (/ 4 3) (js/Math.tan (/ js/Math.PI 8)))
            arcs (mapv (fn [before corner after]
                         (let [a (round corner before) b (round corner after)]
                           [a (curves/interpolate a corner k) (curves/interpolate b corner k) b]))
                       previous vertices following)]
        (into [] cat (map (fn [prev arc] [(curves/line (peek prev) (first arc)) arc])
                          (cons (peek arcs) arcs) arcs)))
      (mapv curves/line vertices following))))

(defn path [{:keys [shape major corner-radius beziers] :or {corner-radius 0} :as object} style]
  (if (seq beziers)
    (let [start (ffirst beziers) end (peek (peek beziers))]
      (cond-> beziers (not= start end) (conj (curves/line end start))))
    (case shape
      :rectangle (rectangle-path (corners object) (* 0.01 corner-radius (:line-width style)))
      :oval (curves/ellipse major major (assoc object :angle 360)))))

(defn bounds-points [object style]
  (let [outline (curves/bounds-points (path object style))
        r (if (:filled? object) 0 (/ (stroke-width object style) 2))]
    (mapcat #(map (partial v/translate %) [[(- r) (- r)] [r r]]) outline)))

(defn artwork [object {:keys [color hash-spacing] :as style}]
  [:path (cond-> {:d (str (curves/data (path object style)) " Z")
                  :fill (if (:filled? object) color "none")
                  :stroke (if (:filled? object) "none" color)
                  :stroke-width (stroke-width object style)}
           (:dashed? object) (assoc :stroke-dasharray (str hash-spacing " " hash-spacing)))])
