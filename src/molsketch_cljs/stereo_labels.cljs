(ns molsketch-cljs.stereo-labels
  "Position upright stereo labels beside their atoms, clear of existing ink."
  (:require [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn ink-box [points]
  (let [xs (map first points) ys (map second points)]
    [[(apply min xs) (apply min ys)] [(apply max xs) (apply max ys)]]))

(defn overlaps? [[[l t] [r b]] [[x y] [u v]]]
  (and (< l u) (< x r) (< t v) (< y b)))

(defn polygon-overlaps? [[[l t] [r b] :as box] {:keys [points extent]}]
  (and (overlaps? box extent)
       (reduce (fn [polygon plane] (when polygon (crossings/clip-half-plane polygon plane)))
               points
               [(fn [[x _]] (- x l)) (fn [[x _]] (- r x))
                (fn [[_ y]] (- y t)) (fn [[_ y]] (- b y))])))

(defn clear? [[[l t] [r b]] margin boxes polygons]
  (let [padded [[(- l margin) (- t margin)] [(+ r margin) (+ b margin)]]]
    (and (not-any? #(overlaps? padded %) boxes)
         (not-any? #(polygon-overlaps? padded %) polygons))))

(defn directions [origin neighbours]
  (let [angles (sort (map #(mod (v/angle (v/displacement origin %)) 360) neighbours))
        gaps (when (seq angles)
               (for [[a b] (partition 2 1 (concat angles [(+ 360 (first angles))]))]
                 {:width (- b a) :angle (/ (+ a b) 2)}))]
    (map #(v/rotate-degrees [1 0] %)
         (distinct (concat (map :angle (sort-by (comp - :width) gaps)) (range 270 -90 -30))))))

(defn place [origin neighbours {:keys [style run offset preferred-direction]} boxes polygons]
  (let [runs [run]
        box (typography/bounds style {} runs [0 0])
        centre (v/scale (apply v/translate box) 0.5)
        size (or (:size run) (:font-size style))
        positioned (fn [baseline] {:pos baseline :box (typography/translate-box box baseline)
                                    :style style :runs runs})
        cached (when offset (positioned (v/translate origin offset)))]
    (if (and cached (clear? (:box cached) 0 boxes polygons)) cached
      (let [directions (vec (directions origin neighbours))
            radii (iterate #(+ % (* size 0.18)) (* size 0.85))
            positions (concat (when preferred-direction
                                (map #(vector % preferred-direction) (take 2 radii)))
                              (for [radius radii direction directions] [radius direction]))]
        (first (for [[radius direction] positions
                     :let [point (v/translate origin (v/scale direction radius))
                           label (positioned (v/displacement centre point))]
                     :when (clear? (:box label) (* size 0.14) boxes polygons)]
                 label))))))
