(ns molsketch-cljs.arrows
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.util :as v]))

(defn normal [[x y]] [(- y) x])

(defn head-style [style]
  (let [width (:line-width style)]
    (merge {:head-length (* 5.63 width) :head-center (* 4.93 width) :head-width (* 2.84 width)} style)))

(defn head-shape [object]
  (or (:head object) (case (:arrow-type object) :fishhook :half-left :none :none :full)))

(defn tail-shape [object]
  (or (:tail object) (if (= :both (:arrow-type object)) :full :none)))

(defn path [{:keys [from to control control2 arc beziers]}]
  (cond
    (seq beziers) beziers
    arc (curves/ellipse from to arc)
    control2 [[from control control2 to]]
    control [[from (curves/interpolate from control (/ 2 3)) (curves/interpolate to control (/ 2 3)) to]]
    :else [(curves/line from to)]))

(defn arc-through [from bend to]
  (let [[ax ay] from [bx by] bend [cx cy] to
        determinant (* 2 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by))))]
    (when (> (abs determinant) 1e-8)
      (let [aa (+ (* ax ax) (* ay ay)) bb (+ (* bx bx) (* by by)) cc (+ (* cx cx) (* cy cy))
            center [(/ (+ (* aa (- by cy)) (* bb (- cy ay)) (* cc (- ay by))) determinant)
                    (/ (+ (* aa (- cx bx)) (* bb (- ax cx)) (* cc (- bx ax))) determinant)]
            radius (v/distance center from)
            angle (fn [[x y]] (js/Math.atan2 (- y (second center)) (- x (first center))))
            positive #(mod % (* 2 js/Math.PI))
            sweep (positive (- (angle to) (angle from)))
            bend-sweep (positive (- (angle bend) (angle from)))
            sweep (if (< bend-sweep sweep) sweep (- sweep (* 2 js/Math.PI)))]
        {:center center :major (v/translate center [radius 0]) :minor (v/translate center [0 radius])
         :angle (- (v/radian-to-degree sweep))}))))

(defn handles [object]
  (vec (concat [{:key :from :point (:from object)} {:key :to :point (:to object)}]
               (cond
                 (:beziers object) (for [[i segment] (map-indexed vector (:beziers object)) j [1 2]]
                                      {:key [:beziers i j] :point (nth segment j)})
                 (:control object) (keep (fn [key] (when-let [p (get object key)] {:key key :point p})) [:control :control2])
                 (not= :equilibrium (:arrow-type object)) [{:key :bend :point (curves/point (path object) 0.5)}]))))

(defn set-handle [object key point]
  (cond
    (vector? key) (assoc-in object key point)
    (#{:from :to :bend} key)
    (let [bend (if (= key :bend) point (curves/point (path object) 0.5))
          changed (if (= key :bend) object (assoc object key point))
          changed (if (and (#{:from :to} key) (:beziers object))
                    (let [index (if (= key :from) 0 (dec (count (:beziers object))))
                          anchor (if (= key :from) 0 3) control (if (= key :from) 1 2)
                          delta (v/displacement (get object key) point)]
                      (-> changed (assoc-in [:beziers index anchor] point)
                          (update-in [:beziers index control] #(v/translate % delta)))) changed)]
      (if (or (:arc object) (= key :bend))
        (if-let [arc (arc-through (:from changed) bend (:to changed))]
          (assoc (dissoc changed :control :control2 :beziers) :arc arc)
          (dissoc changed :arc :control :control2 :beziers)) changed))
    :else (assoc object key point)))

(defn head-contour [tip rear shape style]
  (let [direction (v/normalize (v/displacement rear tip) 1)
        n (normal direction)
        p (fn [x y] (v/translate tip (v/translate (v/scale direction x) (v/scale n y))))
        length (:head-length style) center (:head-center style) nominal-width (:head-width style)
        ;; The native solid-head contour includes a small outline allowance.
        width (+ nominal-width 0.075) control-width (+ nominal-width 0.025)
        half? (#{:half-left :half-right} shape)
        side (if (= shape :half-right) 1 -1)
        k 0.4477152501692066
        wing #(p (- length) %)
        back (p (- center) 0)]
    (if half?
      (let [edge (/ (:line-width style) -2)
            tip (p 0 (* side edge)) back (p (- center) (* side edge))
            wing (wing (* side width))]
        [(curves/line tip wing)
         [wing wing (p (- center) (* side control-width k)) back]
         (curves/line back tip)])
      (let [left (wing width) right (wing (- width))]
        [(curves/line tip left)
         [left left (p (- center) (* control-width k)) back]
         [back (p (- center) (* (- control-width) k)) right right]
         (curves/line right tip)]))))

(defn fit-heads [style length head tail]
  (let [head-count (count (remove #{:none} [head tail]))
        factor (min 1 (/ length (max 1e-10 (* (max 1 head-count) (:head-length style)))))]
    (reduce #(update %1 %2 * factor) style [:head-length :head-center :head-width])))

(defn spline-layout [object style]
  (let [path (path object) length (curves/length path) head (head-shape object) tail (tail-shape object)
        style (fit-heads style length head tail)
        head-end (if (= head :none) 1 (curves/inset-parameter path (:head-center style)))
        tail-end (if (= tail :none) 0 (- 1 (curves/inset-parameter (curves/reverse-path path) (:head-center style))))
        heads (when (> length 1e-8)
                (concat (when-not (= head :none)
                          [{:contour (head-contour (curves/point path 1) (curves/point path head-end) head style)
                            :type (:head-type object :solid)}])
                        (when-not (= tail :none)
                          [{:contour (head-contour (curves/point path 0) (curves/point path tail-end) tail style)
                            :type (:head-type object :solid)}])))]
    {:shafts [{:path (curves/trim-path path tail-end head-end) :line-type (:line-type object :solid)}]
     :heads (vec heads)}))

(defn partial-arc-coefficient [angle]
  ;; Fit to measured native cubic handles for partial quadrants in radians.
  (let [square (* angle angle)]
    (+ (/ angle 3) (* angle square square (- 0.000603 (* 0.0000176 square))))))

(defn arc-shaft [{:keys [position tangent]} start end from to]
  (let [span (abs (- end start)) direction (js/Math.sign (- end start)) quarter (/ js/Math.PI 2)
        segments (js/Math.ceil (/ (- span 1e-8) quarter))]
    (if (< span 1e-8) []
      (mapv (fn [i]
              (let [last? (= i (dec segments)) offset (* i quarter)
                    step (if last? (- span offset) quarter)
                    a (+ start (* direction offset)) b (+ a (* direction step))
                    p (if (zero? i) from (position a)) q (if last? to (position b))
                    coefficient (if last? (partial-arc-coefficient step) 0.55197)]
                (curves/ellipse-segment tangent a b p q (* direction coefficient))))
            (range segments)))))

(defn arc-inset [position theta sweep tip backward depth rounded?]
  (let [delta (fn [t] (v/displacement tip (position (- theta (* sweep (- 1 t))))))
        measure (if rounded? #(v/inner-product (delta %) backward) #(v/len (delta %)))
        parameter (curves/point-inset measure depth 64)]
    (if rounded?
      ;; Native clockwise arcs quantize the tangent-based cutoff to half degrees.
      (let [degrees (v/radian-to-degree (abs sweep))
            inset (/ (js/Math.round (* 2 degrees (- 1 parameter))) 2)]
        (min 1 (/ inset degrees)))
      (- 1 parameter))))

(defn arc-head [tip rear backward angle shape style]
  ;; Native arc heads have a slightly smaller outline allowance than straight heads.
  (let [[_ left right :as full] (head-contour tip rear :full (update style :head-width - 0.009))]
    (case shape
      (:half-left :half-right)
      (let [right? (= shape :half-right)
            inward? (= right? (neg? angle))
            shift (v/scale backward (* (if inward? 1 -1) (+ (/ (:line-width style) 2) 0.006)))
            tip (v/translate tip shift) rear (v/translate rear shift)
            wing (if right? (first left) (peek right))
            control (if right? (v/translate (nth left 2) shift) (second right))]
        [(curves/line tip wing) [wing wing control rear] (curves/line rear tip)])
      full)))

(defn arc-layout [{:keys [from to arc line-type head-type] :as object} style]
  (when-let [{:keys [start sweep position tangent] :as frame} (curves/ellipse-frame from arc)]
    (when (> (abs sweep) 1e-8)
      (let [head (head-shape object) tail (tail-shape object)
            style (fit-heads style (curves/length (path object)) head tail)
            rounded? (neg? (:angle arc))
            end (fn [tip theta travel angle shape]
                  (if (= shape :none) {:angle theta :point tip}
                    (let [backward (fn [t] (v/normalize (tangent t) (- (js/Math.sign travel))))
                          inset (arc-inset position theta travel tip (backward theta) (:head-center style) rounded?)
                          trim (- theta (* travel inset)) rear (position trim)
                          scale (/ (v/distance tip rear) (max 1e-10 (:head-center style)))
                          dimensions (reduce #(update %1 %2 * scale) style [:head-length :head-center :head-width])]
                      {:angle trim :point rear
                       :head {:type (or head-type :solid)
                              :contour (arc-head tip rear (backward theta) angle shape dimensions)}})))
            a (end from start (- sweep) (- (:angle arc)) tail)
            b (end to (+ start sweep) sweep (:angle arc) head)
            shaft (when (pos? (* sweep (- (:angle b) (:angle a))))
                    (if rounded?
                      (curves/reverse-path (arc-shaft frame (:angle b) (:angle a) (:point b) (:point a)))
                      (arc-shaft frame (:angle a) (:angle b) (:point a) (:point b))))]
        {:shafts [{:path shaft :line-type (or line-type :solid)}]
         :heads (vec (keep :head [b a]))}))))

(defn single-layout [object style]
  (or (when (:arc object) (arc-layout object style))
      (spline-layout object style)))

(defn equilibrium-layout [object style]
  (let [{:keys [from to]} object
        direction (v/normalize (v/displacement from to) 1) n (normal direction)
        length (v/distance from to) center (curves/interpolate from to 0.5)
        spacing (:shaft-spacing object (* 3 (:line-width style)))
        ratio (max 0.01 (:equilibrium-ratio object 1))
        inset (min length (:head-center style))
        shorter (+ inset (/ (- length inset) ratio))
        object (dissoc object :arc :control :control2 :beziers)
        top (assoc object :from (v/translate from (v/scale n (/ spacing -2)))
                          :to (v/translate to (v/scale n (/ spacing -2))) :tail :none)
        bottom (assoc object :from (v/translate center (v/translate (v/scale direction (/ shorter 2)) (v/scale n (/ spacing 2))))
                             :to (v/translate center (v/translate (v/scale direction (/ shorter -2)) (v/scale n (/ spacing 2))))
                             :head (tail-shape object) :tail :none)
        a (single-layout top style) b (single-layout bottom style)]
    {:shafts (into (:shafts a) (:shafts b)) :heads (into (:heads a) (:heads b))}))

(defn wavy-path [path style]
  (let [path (curves/reverse-path path)
        length (curves/length path) amplitude (/ (:bold-width style) 2)
        quarters (max 1 (js/Math.ceil (/ length (max 1e-8 amplitude))))
        k 0.5522847498307934
        point (fn [t offset]
                (let [center (curves/point path t)
                      nearby (curves/point path (if (= t 1) (- t 1e-5) (+ t 1e-5)))
                      tangent (if (= t 1) (v/displacement nearby center) (v/displacement center nearby))]
                  (v/translate center (v/normalize (normal tangent) offset))))]
    (mapv (fn [i]
            (let [a (/ i quarters) b (/ (inc i) quarters)
                  height (* (if (< (mod i 4) 2) 1 -1) amplitude)]
              (if (even? i)
                [(point a 0) (point a (* height k)) (point (+ a (* (- b a) (- 1 k))) height) (point b height)]
                [(point a height) (point (+ a (* (- b a) k)) height) (point b (* height k)) (point b 0)])))
          (range quarters))))

(defn layout [object style]
  (let [style (head-style style)
        geometry (if (= :equilibrium (:arrow-type object))
                   (equilibrium-layout object style) (single-layout object style))
        geometry (update geometry :shafts #(mapv (fn [shaft]
                                                  (cond-> shaft (= :wavy (:line-type shaft))
                                                    (update :path wavy-path style))) %))
        decoration (when (= :cross (:no-go object))
                     (let [[x y] (curves/point (path object) 0.5)
                           r (/ (:no-go-size object (* 4 (:head-width style))) 2)]
                       [[(curves/line [(- x r) (- y r)] [(+ x r) (+ y r)])]
                        [(curves/line [(- x r) (+ y r)] [(+ x r) (- y r)])]]))]
    (assoc geometry :decoration decoration)))

(defn bounds-points [object style]
  (let [{:keys [shafts heads decoration]} (layout object style)]
    (mapcat curves/bounds-points (concat (map :path shafts) (map :contour heads) decoration))))

(defn distance [object style point]
  (let [{:keys [shafts heads decoration]} (layout object style)
        paths (concat (map :path shafts) (map :contour heads) decoration)]
    (reduce min js/Infinity
            (for [path paths [a b] (partition 2 1 (curves/samples path))]
              (v/distance-line-section a b point)))))

(defn render [object style]
  (let [{:keys [shafts heads decoration]} (layout object style)
        attrs {:fill "none" :stroke (:color style) :stroke-width (:line-width style)
               :stroke-linecap "butt" :stroke-linejoin "miter"}]
    [:g
     (for [[i {:keys [path line-type]}] (map-indexed vector shafts)]
       ^{:key (str "s" i)} [:path (cond-> (assoc attrs :d (curves/data path))
                                  (= line-type :dash) (assoc :stroke-dasharray (str (:hash-spacing style) " " (:hash-spacing style))))])
     (for [[i {:keys [contour type]}] (map-indexed vector heads)]
       ^{:key (str "h" i)} [:path (merge attrs {:d (str (curves/data contour) " Z")
                                               :fill (case type :hollow "white" :open "none" (:color style))
                                               :stroke-width (if (#{:hollow :open} type) (:line-width style) 0.05)})])
     (for [[i path] (map-indexed vector decoration)]
       ^{:key (str "d" i)} [:path (assoc attrs :d (curves/data path))])]))
