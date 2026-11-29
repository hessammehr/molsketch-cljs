(ns molsketch-cljs.polygon-clip
  "Integer polygon operations shared by vector export and artwork clearance."
  (:require ["clipper-lib" :as clipper]
            [molsketch-cljs.util :as v]))

(def precision 8192)

(defn integer-path [points]
  (into-array
   (map (fn [[x y]]
          (let [x (js/Math.round (* precision x)) y (js/Math.round (* precision y))]
            (when-not (and (< (abs x) 4e15) (< (abs y) 4e15))
              (throw (ex-info "SVG clipping coordinates outside the supported range" {})))
            #js {:X x :Y y}))
        points)))

(defn point [^js coordinate]
  [(/ (.-X coordinate) precision) (/ (.-Y coordinate) precision)])

(defn- fill-type [rule]
  (if (= "evenodd" rule) (.. clipper -PolyFillType -pftEvenOdd) (.. clipper -PolyFillType -pftNonZero)))

(defn combine
  ([operation subject clip rule] (combine operation subject clip rule nil))
  ([operation subject clip rule clip-rule]
   (let [engine (clipper/Clipper.)
         result #js []]
     (.AddPaths engine subject (.. clipper -PolyType -ptSubject) true)
     (when (seq clip) (.AddPaths engine clip (.. clipper -PolyType -ptClip) true))
     (.Execute engine operation result (fill-type rule) (fill-type clip-rule))
     result)))

(defn intersection [subject clip rule]
  (combine (.. clipper -ClipType -ctIntersection) subject clip rule))

(defn areas-overlap? [subject clip]
  (let [paths #(into-array (map integer-path %))]
    (pos? (alength (intersection (paths subject) (paths clip) nil)))))

(defn union [contours]
  (let [paths (into-array (map integer-path contours))]
    (mapv #(mapv point (array-seq %))
          (array-seq (combine (.. clipper -ClipType -ctUnion) paths nil nil)))))

(defn lasso-coverage [points]
  ;; Most marks are classified by their bounds. Prepare the clip path only
  ;; when the trace reaches painted ink, then share it across all such marks.
  (let [path (delay #js [(integer-path points)])]
    (fn [contours]
      (empty? (combine (.. clipper -ClipType -ctDifference)
                       (into-array (map integer-path contours)) @path nil "evenodd")))))

(defn- swept-box [corners [a b]]
  (let [[start end] (if (<= (first a) (first b)) [a b] [b a])
        [tl tr br bl] (map #(v/translate start %) corners)
        [end-tl end-tr end-br end-bl] (map #(v/translate end %) corners)]
    (integer-path (if (<= (second start) (second end))
                    [tl tr end-tr end-br end-bl bl]
                    [tl end-tl end-tr end-br br bl]))))

(defn- expanded-contours [[contours box]]
  ;; One translated fill preserves the original winding. Solid sweeps of
  ;; its edges grow the paint and shrink transparent holes.
  (let [contours (union contours)
        corners (v/box-corners box)
        translated (map #(integer-path (map (partial v/translate (first corners)) %)) contours)
        boundaries (mapcat v/polygon-edges contours)
        sweeps (map (partial swept-box corners) boundaries)]
    (array-seq (combine (.. clipper -ClipType -ctUnion) (into-array (concat translated sweeps)) nil nil))))

(defn- clearance-box [padding] [(- padding) (- padding) padding padding])

(defn padded-overlap? [contours other padding]
  (let [expanded (into-array (expanded-contours [contours (clearance-box padding)]))]
    (pos? (alength (intersection expanded (into-array (map integer-path other)) nil)))))

(defn- edge-sum [[a b] [c d]]
  (let [[x y] (v/displacement a b)
        [u w] (v/displacement c d)
        area (- (* x w) (* y u))]
    (when (not (zero? area))
      (let [points [(v/translate a c) (v/translate b c) (v/translate b d) (v/translate a d)]]
        (integer-path (if (pos? area) points (rseq points)))))))

(defn- translated-paths [contours positions]
  (for [position positions contour contours]
    (integer-path (map #(v/translate % position) contour))))

(defn- outline-offsets [[stationary reflected padding]]
  (let [a (union stationary)
        b (mapv #(mapv point (array-seq %)) (expanded-contours [reflected (clearance-box padding)]))]
    ;; At a blocked offset, two boundaries meet or one outline contains a
    ;; vertex of the other. Sweeps and translated fills cover those cases.
    (concat (translated-paths a (mapcat identity b))
            (translated-paths b (mapcat identity a))
            (for [edge (mapcat v/polygon-edges a) other (mapcat v/polygon-edges b)
                  :let [path (edge-sum edge other)] :when path]
              path))))

(defn offset-ranges-along
  "Find the occupied intervals along a unit direction after expanding painted contours by a box."
  [contours box origin [dx dy :as direction]]
  (let [project (fn [coordinate]
                  (let [offset (v/displacement origin (point coordinate))]
                    [(v/inner-product [(- dy) dx] offset) (v/inner-product direction offset)]))
        cuts (for [contour (expanded-contours [contours box])
                   [[ax ay] [bx by]] (v/polygon-edges (mapv project (array-seq contour)))
                   :when (not= (pos? ax) (pos? bx))]
               (+ ay (* (- by ay) (/ (- ax) (- bx ax)))))]
    (partition 2 (sort cuts))))

(defn nearest-clear-offset
  "Find the shortest offset outside the regions occupied by the moving artwork."
  [rectangles outlines & [outline-pairs]]
  (let [regions (concat (map (comp integer-path v/box-corners) rectangles)
                        (mapcat expanded-contours outlines)
                        (mapcat outline-offsets outline-pairs))
        polygons (combine (.. clipper -ClipType -ctUnion) (into-array regions) nil nil)
        edges (into [] (mapcat (comp v/polygon-edges #(mapv point (array-seq %)))) (array-seq polygons))
        origin [0 0]]
    (if (v/inside-polygon? edges origin)
      (transduce (map #(v/closest-point-on-edge origin %)) (completing (partial min-key v/len-squared))
                 [js/Infinity 0] edges)
      origin)))
