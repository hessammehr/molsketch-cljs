(ns molsketch-cljs.formats.cdx-shapes
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]))

(defn- point3 [data]
  (when (= 12 (count data))
    [(cdx/read-coordinate (subvec data 0 4)) (cdx/read-coordinate (subvec data 4 8))]))

(defn- legacy-axes [shape box]
  (when (= 16 (count box))
    (let [[a b] (mapv #(cdx/read-point (vec %)) (partition 8 box))]
      (case shape
        :rectangle (let [[cx cy :as center] (curves/interpolate a b 0.5)]
                     {:center center :major [(first a) cy] :minor [cx (second a)]})
        :oval (let [[x y] (v/displacement b a)]
                {:center b :major a :minor (v/translate b [(- y) x])})))))

(defn- axes [shape properties]
  (let [positions (mapv #(point3 (properties %)) [0x20d 0x20e 0x20f])
        axes (if (every? some? positions) (zipmap [:center :major :minor] positions)
                 (legacy-axes shape (properties 0x204)))]
    (when (and axes (curves/ellipse-basis axes)) axes)))

(defn read-shape [shape properties]
  (let [rectangle? (= shape :rectangle)
        [filled dashed bold] (if rectangle? [8 16 32] [4 8 16])
        flags (cdx/integer (get properties (if rectangle? 0xa03 0xa04) [0]) false)
        supported-mask (bit-or 1 filled dashed bold)]
    (when (zero? (bit-and flags (bit-not supported-mask)))
      (when-let [axes (axes shape properties)]
        (cond-> (assoc axes :kind :shape :shape shape)
          (pos? (bit-and flags filled)) (assoc :filled? true)
          (pos? (bit-and flags dashed)) (assoc :dashed? true)
          (pos? (bit-and flags bold)) (assoc :bold? true)
          (and rectangle? (odd? flags))
          (assoc :corner-radius (max 0 (cdx/integer (get properties 0xa3c [100 0]) true))))))))

(defn properties [{:keys [shape center major minor corner-radius filled? dashed? bold?] :as object} color-id]
  (let [rectangle? (= shape :rectangle)
        [filled dashed bold] (if rectangle? [8 16 32] [4 8 16])
        flags (bit-or (if (if rectangle? (some? corner-radius) (:circular? (curves/ellipse-basis object))) 1 0)
                      (if filled? filled 0) (if dashed? dashed 0) (if bold? bold 0))
        corners (when rectangle? (shapes/corners object))
        box (if rectangle? [(first corners) (nth corners 2)] [major center])
        encode (fn [[x y]] (vec (mapcat cdx/coordinate [x y 0])))]
    (cond-> {0xa00 (cdx/bytes (if rectangle? 3 4) 2)
             (if rectangle? 0xa03 0xa04) (cdx/bytes flags 2)
             0x204 (into [] (mapcat cdx/point) box)
             0x20d (encode center) 0x20e (encode major) 0x20f (encode minor)
             0x301 (cdx/bytes color-id 2)}
      (some? corner-radius) (assoc 0xa3c (cdx/bytes corner-radius 2)))))
