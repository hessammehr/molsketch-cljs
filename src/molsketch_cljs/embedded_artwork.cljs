(ns molsketch-cljs.embedded-artwork
  (:require [clojure.string :as str]
            [molsketch-cljs.util :as v]))

(defn graphic? [object]
  (contains? #{:svg-artwork :raster-artwork} (:kind object)))

(defn embedded? [object]
  (or (graphic? object) (= :math-formula (:kind object))))

(defn frame [[width height]]
  (let [[w h] (v/scale [width height] 0.75)]
    (when-not (> (* w h) 4e-10)
      (throw (ex-info "The artwork is too small to place." {})))
    {:center [(/ w 2) (/ h 2)] :major [w (/ h 2)] :minor [(/ w 2) h]}))

(defn validate-frame [{:keys [center major minor]}]
  (when-not (every? #(and (vector? %) (= 2 (count %)) (every? js/Number.isFinite %))
                    [center major minor])
    (throw (ex-info "The drawing contains invalid embedded artwork geometry." {}))))

(defn dimensions [{:keys [center major minor]}]
  (mapv (fn [end] (let [[dx dy] (v/displacement center end)] (* 2 (js/Math.hypot dx dy))))
        [major minor]))

(defn resize [{:keys [center] :as artwork} size]
  (let [original (dimensions artwork)
        usable? #(and (js/Number.isFinite %) (pos? %))]
    (when-not (every? usable? (concat original size))
      (throw (ex-info "Artwork dimensions must be positive and finite." {})))
    (let [resized (reduce (fn [frame [axis old new]]
                            (if (= old new) frame
                              (let [half (/ new 2)
                                    direction (mapv #(/ % (/ old 2)) (v/displacement center (axis frame)))]
                                (assoc frame axis (v/translate center (v/scale direction half))))))
                          artwork (map vector [:major :minor] original size))]
      (validate-frame resized)
      (when-not (every? usable? (dimensions resized))
        (throw (ex-info "The size exceeds the drawing’s coordinate range." {})))
      resized)))

(defn transform [{:keys [center major minor]} [w h]]
  (let [horizontal (v/displacement center major)
        vertical (v/displacement center minor)
        origin (v/displacement (v/translate horizontal vertical) center)
        matrix (concat (v/scale horizontal (/ 2 w)) (v/scale vertical (/ 2 h)) origin)]
    (str "matrix(" (str/join " " matrix) ")")))
