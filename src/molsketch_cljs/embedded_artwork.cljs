(ns molsketch-cljs.embedded-artwork
  (:require [clojure.string :as str]
            [molsketch-cljs.util :as v]))

(defn embedded? [object]
  (contains? #{:svg-artwork :raster-artwork :math-formula} (:kind object)))

(defn frame [[width height]]
  (let [[w h] (v/scale [width height] 0.75)]
    (when-not (> (* w h) 4e-10)
      (throw (ex-info "The artwork is too small to place." {})))
    {:center [(/ w 2) (/ h 2)] :major [w (/ h 2)] :minor [(/ w 2) h]}))

(defn validate-frame [{:keys [center major minor]}]
  (when-not (every? #(and (vector? %) (= 2 (count %)) (every? js/Number.isFinite %))
                    [center major minor])
    (throw (ex-info "The drawing contains invalid embedded artwork geometry." {}))))

(defn transform [{:keys [center major minor]} [w h]]
  (let [horizontal (v/displacement center major)
        vertical (v/displacement center minor)
        origin (v/displacement (v/translate horizontal vertical) center)
        matrix (concat (v/scale horizontal (/ 2 w)) (v/scale vertical (/ 2 h)) origin)]
    (str "matrix(" (str/join " " matrix) ")")))
