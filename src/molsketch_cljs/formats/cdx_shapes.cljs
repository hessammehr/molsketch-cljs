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

(defn- oval-from-cubics [segments]
  (when (= 4 (count segments))
    (let [[major side opposite minor] (mapv first segments)
          center (curves/interpolate (curves/interpolate major opposite 0.5)
                                     (curves/interpolate side minor 0.5) 0.5)
          axes {:center center :major major :minor minor}]
      (when-let [{:keys [orientation]} (curves/ellipse-basis axes)]
        (let [expected (curves/ellipse major major (assoc axes :angle (* 360 orientation)))]
          ;; Native CDXML can round both the axes and the handles to hundredths of a point.
          (when (every? #(< % 0.02) (map v/distance (mapcat identity segments) (mapcat identity expected)))
            axes))))))

(defn closed-outline? [properties {:keys [head tail]}]
  (and (= head tail :none)
       (or (odd? (cdx/integer (get properties 0xa08 [0]) false))
           (= [1] (properties 0xa38)))))

(defn read-closed-curve [properties {:keys [beziers outer-controls line-type]}]
  (let [field #(cdx/integer (get properties % [0]) false)
        flags (field 0xa08)
        fill (field 0xa37)
        effect (case fill
                 4 :hatched
                 3 :shaded
                 (when (pos? (bit-and flags 256)) :shaded))
        filled? (or effect (= fill 2) (pos? (bit-and flags 128)))
        doubled? (pos? (bit-and flags 512))
        spacing (properties 0xa38)]
    (when (and (seq beziers)
               (<= fill 4) (zero? (bit-and flags (bit-not 0x387)))
               (#{0 1 2} (field 0xa01)))
      (let [axes (oval-from-cubics beziers)]
        (cond-> (merge axes {:kind :shape :shape (if axes :oval :closed-curve)
                             :beziers beziers :outer-controls outer-controls})
          filled? (assoc :filled? true)
          effect (assoc :fill-effect effect)
          doubled? (assoc :doubled? true)
          (and doubled? (= 2 (count spacing))) (assoc :native-curve-spacing (cdx/integer spacing false))
          (or (= line-type :dash) (pos? (bit-and flags 2))) (assoc :dashed? true)
          (or (= line-type :bold) (pos? (bit-and flags 4))) (assoc :bold? true))))))

(defn curve-properties [{:keys [beziers outer-controls filled? fill-effect dashed? bold? doubled? native-curve-spacing]
                         :as object} style color-id]
  (let [path (or beziers (shapes/path object style))
        start (ffirst path) end (peek (peek path))
        points (concat [(:from outer-controls start) start]
                       (mapcat rest path) [(:to outer-controls end)])
        fill-flag (when filled? (case fill-effect :shaded 256 :hatched 0 128))
        flags (bit-or 1 (or fill-flag 0) (if dashed? 2 0) (if bold? 4 0) (if doubled? 512 0))]
    (cond-> {0xa08 (cdx/bytes flags 2)
             0xa23 (into (cdx/bytes (count points) 2) (mapcat cdx/point) points)
             0x301 (cdx/bytes color-id 2)}
      ;; ChemDraw uses the foreground colour for both paint operations.
      filled? (assoc 0xa37 [(case fill-effect :shaded 3 :hatched 4 2) 0])
      (and doubled? (some? native-curve-spacing)) (assoc 0xa38 (cdx/bytes native-curve-spacing 2)))))

(defn preserve-curve-fill [properties source]
  ;; Preserve the fill bits and optional FillType independently.
  (let [flags (cdx/integer (get properties 0xa08 [0]) false)
        source-flags (cdx/integer (get source 0xa08 [0]) false)
        fill-mask (bit-or 128 256)]
    (-> properties
        (assoc 0xa08 (cdx/bytes (bit-or (bit-and-not flags fill-mask) (bit-and source-flags fill-mask)) 2))
        (dissoc 0xa37)
        (merge (select-keys source [0xa37])))))

(defn binary-closure [properties]
  ;; CDXML's Closed attribute shares a tag with binary CurveSpacing.
  (-> properties (dissoc 0xa38)
      (update 0xa08 #(cdx/bytes (bit-or 1 (cdx/integer (or % [0]) false)) 2))))

(defn oval-as-curve [source object style color-id]
  (-> source
      (assoc :tag 0x8008)
      (update :properties #(merge (dissoc % 0x204 0x205 0x20d 0x20e 0x20f 0xa00 0xa01 0xa04 0xa3d 0x302)
                                   (curve-properties object style color-id)))))
