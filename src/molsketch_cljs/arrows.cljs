(ns molsketch-cljs.arrows
  (:require [molsketch-cljs.curves :as curves]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn normal [[x y]] [(- y) x])

(def angle-step 15)

(defn snap-direction [offset]
  (let [angle (* angle-step (js/Math.round (/ (v/angle offset) angle-step)))]
    (v/rotate-degrees [(v/len offset) 0] angle)))

(defn head-style [style]
  (let [width (:line-width style)]
    (merge {:head-length (* 5.63 width) :head-center (* 4.93 width) :head-width (* 2.84 width)} style)))

(defn head-shape [object]
  (or (:head object) (case (:arrow-type object) (:fishhook :equilibrium) :half-left :none :none :full)))

(defn tail-shape [object]
  (or (:tail object) (case (:arrow-type object) :both :full :equilibrium :half-left :none)))

(defn mixed-equilibrium-barbs? [arrow]
  (let [heads [(head-shape arrow) (tail-shape arrow)]]
    (and (= :equilibrium (:arrow-type arrow))
         (every? #{:half-left :half-right} heads) (some #{:half-right} heads))))

(defn- native-straight-barbs? [arrow]
  (and (= :native (:equilibrium-head-profile arrow))
       (= :solid (:head-type arrow :solid))
       (not (or (:arc arrow) (:control arrow) (seq (:beziers arrow))))
       (mixed-equilibrium-barbs? arrow)))

(defn custom-equilibrium-heads? [arrow]
  (and (= :equilibrium (:arrow-type arrow))
       (not= [:half-left :half-left] [(head-shape arrow) (tail-shape arrow)])
       (not (native-straight-barbs? arrow))))

(defn dash-starts [object]
  ;; Each value is relative to the direction of its shaft, including the
  ;; return shaft of an equilibrium arrow.
  (or (:dash-starts object)
      (let [at-head #(if (= :none %) :start :end)]
        (case (:arrow-type object)
          :equilibrium [(at-head (head-shape object)) (at-head (tail-shape object))]
          :retrosynthetic [:end :end]
          [(if (:outer-controls object) :start (at-head (head-shape object)))]))))

(def arrow-types #{:normal :equilibrium :both :retrosynthetic :none :wavy :no-go :fishhook})

(defn with-type [object type]
  (if (= type (:arrow-type object))
    object
    (cond-> (-> object
                (dissoc :head :tail :head-type :no-go :no-go-size :shaft-spacing :equilibrium-ratio
                        :equilibrium-head-profile :dash-starts)
                (assoc :arrow-type type)
                (merge (case type
                         :equilibrium {:head :half-left :tail :half-left}
                         :retrosynthetic {:head :full :tail :none :head-type :open}
                         :fishhook {:head :half-left}
                         :wavy {:head :none :line-type :wavy}
                         :no-go {:head :full :no-go :cross}
                         {})))
      (and (= :wavy (:arrow-type object)) (not= :wavy type)) (dissoc :line-type)
      (not (#{:normal :both :fishhook} type)) (dissoc :outer-controls))))

(defn path [{:keys [from to control control2 arc beziers]}]
  (cond
    (seq beziers) beziers
    arc (curves/ellipse from to arc)
    control2 [[from control control2 to]]
    control [[from (curves/interpolate from control (/ 2 3)) (curves/interpolate to control (/ 2 3)) to]]
    :else [(curves/line from to)]))

(defn editable-bezier [{:keys [from to] :as object} chemdraw-heads?]
  (cond-> (assoc (dissoc object :arc :control :control2) :beziers (path object))
    chemdraw-heads? (assoc :outer-controls {:from from :to to})))

(defn reverse-direction [{:keys [from to control control2] :as object}]
  (cond-> (assoc object :from to :to from)
    control2 (assoc :control control2 :control2 control)
    (:arc object) (update-in [:arc :angle] -)
    (:beziers object) (update :beziers curves/reverse-path)
    (:anchors object) (update :anchors (fn [anchors]
                                        (into {} (map (fn [[end anchor]] [(if (= end :from) :to :from) anchor])) anchors)))
    (:outer-controls object) (update :outer-controls (fn [{:keys [from to]}] {:from to :to from}))))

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

(defn- elliptical-basis [arc]
  (when-let [basis (when arc (curves/ellipse-basis arc))]
    (when-not (:circular? basis) basis)))

(defn- fit-arc [{:keys [from to arc]} make-arc]
  (let [{:keys [to-local to-world orientation] :or {to-local identity to-world identity orientation 1}}
        (elliptical-basis arc)]
    (when-let [result (make-arc (to-local from) (to-local to) to-local orientation)]
      (-> (reduce #(update %1 %2 to-world) result [:center :major :minor])
          (update :angle * orientation)))))

(defn bend-point [{:keys [from to arc]} rise]
  (let [midpoint (curves/interpolate from to 0.5)
        across (v/normalize (normal (v/displacement from to)) 1)]
    (v/translate midpoint
                 (if-let [{[u w] :axes :keys [to-local]} (elliptical-basis arc)]
                   ;; The ellipse's bisector can be oblique to the chord in screen coordinates.
                   (let [[x y] (normal (v/displacement (to-local from) (to-local to)))
                         axis (v/translate (v/scale u x) (v/scale w y))
                         projection (v/inner-product across axis)]
                     (if (> (abs projection) 1e-10) (v/scale axis (/ rise projection)) [0 0]))
                   (v/scale across rise)))))

(defn fit-arc-sweep [object angle]
  (fit-arc object (fn [from to _ orientation]
                    (let [chord (v/displacement from to)
                          rise (* 0.5 (v/len chord) (js/Math.tan (v/degree-to-radian (/ (* orientation angle) 4))))
                          bend (v/translate (curves/interpolate from to 0.5) (v/normalize (normal chord) rise))]
                      (arc-through from bend to)))))

(defn handles [object]
  (vec (concat [{:key :from :point (:from object)} {:key :to :point (:to object)}]
               (cond
                 (:beziers object) (for [[i segment] (map-indexed vector (:beziers object)) j [1 2]]
                                      {:key [:beziers i j] :point (nth segment j)})
                 (:control object) (keep (fn [key] (when-let [p (get object key)] {:key key :point p})) [:control :control2])
                 :else [{:key :bend :point (curves/point (path object) 0.5)}])
               (for [end [:from :to]
                     :let [point (get-in object [:outer-controls end])]
                     :when (and point (> (v/distance (object end) point) 1e-8))]
                 {:key [:outer-controls end] :point point}))))

(defn handle-radius [key]
  (if (#{:from :to} key) 4 5))

(defn- set-endpoint [object end point]
  (if (= point (object end))
    object
    (let [{:keys [from to] :as changed} (assoc object end point)
          changed (cond
                    (:arc object) (m/fit-arrow-ends object [from to])
                    (:beziers object)
                    (let [tail? (= end :from)
                          index (if tail? 0 (dec (count (:beziers object))))
                          endpoint (if tail? 0 3)
                          control (if tail? 1 2)
                          move #(v/translate % (v/displacement (object end) point))]
                      (cond-> (-> changed (assoc-in [:beziers index endpoint] point)
                                  (update-in [:beziers index control] move))
                        (get-in object [:outer-controls end]) (update-in [:outer-controls end] move)))
                    :else changed)]
      (if (get-in object [:anchors end])
        (m/with-arrow-anchors changed (dissoc (:anchors object) end))
        changed))))

(defn set-handle [object key point]
  (cond
    (vector? key) (assoc-in object key point)
    (#{:from :to} key) (set-endpoint object key point)
    (= :bend key) (let [changed (dissoc object :arc :control :control2 :beziers :outer-controls)]
                    (if-let [arc (fit-arc object (fn [from to local _] (arc-through from (local point) to)))]
                      (assoc changed :arc arc)
                      changed))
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
            wing (wing (* side (+ nominal-width (:half-wing-allowance style 0.075))))]
        [(curves/line tip wing)
         [wing wing (p (- center) (* side (- (* control-width k) (:half-rear-inset style 0)))) back]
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
        shaft-end (if (and (not= head :none) (:head-overlap style))
                    (curves/inset-parameter path (max 0 (- (:head-center style) (:head-overlap style)))) head-end)
        tail-end (if (= tail :none) 0 (- 1 (curves/inset-parameter (curves/reverse-path path) (:head-center style))))
        heads (when (> length 1e-8)
                (concat (when-not (= head :none)
                          [{:contour (head-contour (curves/point path 1) (curves/point path head-end) head style)
                            :type (:head-type object :solid)}])
                        (when-not (= tail :none)
                          [{:contour (head-contour (curves/point path 0) (curves/point path tail-end) tail style)
                            :type (:head-type object :solid)}])))]
    {:shafts [{:path (curves/trim-path path tail-end shaft-end) :line-type (:line-type object :solid)}]
     :heads (vec heads)}))

(defn legacy-curve-head [path outer shape width]
  (when-not (= :none shape)
    (let [anchor (ffirst path)
          offsets (map #(v/displacement % anchor) (rest (mapcat identity path)))
          candidates (if outer (cons (v/displacement anchor outer) offsets) offsets)]
      (when-let [axis (first (filter #(> (v/len-squared %) 1e-12) candidates))]
        (let [direction (v/normalize axis width)
              side (normal direction)
              point (fn [along across]
                      (v/translate anchor (v/translate (v/scale direction along) (v/scale side across))))
              ;; Measured against the native solid curve heads in both SVG controls.
              tip 6.75 rear -1.25 wing 2.5
              half-side (if (= shape :half-right) 1 -1)
              edge (* half-side (/ -5 12))
              vertices (if (= shape :full)
                         [(point rear wing) anchor (point rear (- wing)) (point tip 0)]
                         [(point 0 edge) (point rear (* half-side wing)) (point tip edge)])]
          (mapv curves/line vertices (concat (rest vertices) [(first vertices)])))))))

(defn legacy-curve-layout [object style]
  (let [path (path object)
        controls (:outer-controls object)
        width (:line-width style)
        head (legacy-curve-head (curves/reverse-path path) (:to controls) (head-shape object) width)
        tail (legacy-curve-head path (:from controls) (tail-shape object) width)]
    {:shafts [{:path path :line-type (:line-type object :solid)}]
     :heads (mapv #(hash-map :contour % :type (:head-type object :solid)) (keep identity [head tail]))}))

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
        fraction (- 1 (curves/point-inset measure depth 64))]
    (if rounded?
      (let [degrees (v/radian-to-degree (abs sweep))
            exact (* fraction degrees)
            rounded (/ (js/Math.round (* 2 exact)) 2)
            ;; A half-degree step can be larger than the whole head on a shallow
            ;; arc. Keep its measured depth there and ease into native rounding.
            blend (min 1 (max 0 (- exact 1)))
            weight (* blend blend (- 3 (* 2 blend)))]
        (min 1 (/ (+ exact (* weight (- rounded exact))) degrees)))
      fraction)))

(defn arc-head [tip rear backward angle shape style & [reverse-offset control-scale]]
  ;; Native arc heads have a slightly smaller outline allowance than straight heads.
  (let [[_ left right :as full] (head-contour tip rear :full (update style :head-width - 0.009))]
    (case shape
      (:half-left :half-right)
      (let [right? (= shape :half-right)
            inward? (= right? (neg? angle))
            shift (or reverse-offset
                      (v/scale backward (* (if inward? 1 -1) (+ (/ (:line-width style) 2) 0.006))))
            wing (if right? (first left) (peek right))
            control (if right? (nth left 2) (second right))
            control (cond
                      reverse-offset (v/translate rear (v/translate (v/scale shift 2)
                                                        (v/scale (v/displacement rear control) control-scale)))
                      right? (v/translate control shift)
                      :else control)
            tip (v/translate tip shift) rear (v/translate rear shift)]
        [(curves/line tip wing) [wing wing control rear] (curves/line rear tip)])
      full)))

(defn arc-layout [{:keys [from to arc line-type head-type] :as object} style
                  & [{:keys [rounded-cutoff? reverse-head-offset]}]]
  (when-let [{:keys [start sweep position tangent] :as frame} (curves/ellipse-frame from arc)]
    (when (> (abs sweep) 1e-8)
      (let [head (head-shape object) tail (tail-shape object)
            style (fit-heads style (curves/length (path object)) head tail)
            rounded? (neg? (:angle arc))
            rounded-cutoff? (if (some? rounded-cutoff?) rounded-cutoff? rounded?)
            head-span (/ 0.9 (max 1 (count (remove #{:none} [head tail]))))
            end (fn [tip theta travel angle shape]
                  (if (= shape :none) {:angle theta :point tip}
                    (let [backward (fn [t] (v/normalize (tangent t) (- (js/Math.sign travel))))
                          inset (arc-inset position theta travel tip (backward theta) (:head-center style) rounded-cutoff?)
                          ;; A tight native arc uses a shorter head when the requested inset cannot fit.
                          inset (if (<= inset head-span) inset
                                  (min head-span (/ (v/degree-to-radian 61) (abs travel))))
                          trim (- theta (* travel inset)) rear (position trim)
                          scale (/ (v/distance tip rear) (max 1e-10 (:head-center style)))
                          dimensions (reduce #(update %1 %2 * scale) style [:head-length :head-center :head-width])
                          type (or head-type :solid)
                          contour (arc-head tip rear (backward theta) angle shape dimensions reverse-head-offset scale)]
                      {:angle trim :point rear
                       :head {:type type :contour contour}})))
            a (end from start (- sweep) (- (:angle arc)) tail)
            b (end to (+ start sweep) sweep (:angle arc) head)
            shaft (when (pos? (* sweep (- (:angle b) (:angle a))))
                    (if rounded?
                      (curves/reverse-path (arc-shaft frame (:angle b) (:angle a) (:point b) (:point a)))
                      (arc-shaft frame (:angle a) (:angle b) (:point a) (:point b))))]
        {:shafts [{:path shaft :line-type (or line-type :solid)}]
         :heads (vec (keep :head [b a]))}))))

(defn- half-head-overlap [[leading rear] origin tangent side width]
  (let [toward-wing (v/scale (normal tangent) side)
        depth #(v/inner-product tangent (v/displacement origin %))
        height #(v/inner-product toward-wing (v/displacement origin %))
        tip (first leading)
        wing (peek leading)
        wing-height (height wing)
        overlap (min (* 0.06 width) (* 0.2 (depth tip)))]
    (if (> wing-height width)
      (let [cut (curves/point-inset #(height (curves/at rear %)) width 1)
            base (second (curves/split rear cut))
            back (reduce max 0 (map first (curves/bounds-points [(mapv (juxt depth height) base)])))
            front (min (depth tip) (depth (curves/interpolate tip wing (/ width wing-height))))]
        ;; Keep the butt cap inside the fill across the entire painted shaft.
        (max overlap (min (+ back overlap) (- front overlap))))
      overlap)))

(defn- fit-half-head-join [path {:keys [contour] :as head} width tail?]
  (let [shaft (if tail? (curves/reverse-path path) path)
        segment (peek shaft)
        tip (ffirst contour)
        wing (peek (first contour))
        back (peek (second contour))
        edge (v/displacement back tip)
        tangent (when segment (v/normalize (curves/direction segment 1) 1))]
    (if (and tangent (> (v/len-squared tangent) 1e-12) (> (v/len-squared edge) 1e-12))
      (let [cap (peek segment)
            side (js/Math.sign (v/inner-product (normal edge) (v/displacement back wing)))
            flush (v/translate cap (v/scale (normal tangent) (* -0.5 side width)))
            align (v/xform-from-to (v/normalize edge 1) tangent)
            place #(v/translate flush (align (v/displacement back %)))
            contour (mapv #(mapv place %) contour)
            overlap (half-head-overlap contour flush tangent side width)
            shaft (conj shaft (curves/line cap (v/translate cap (v/scale tangent overlap))))]
        [(if tail? (curves/reverse-path shaft) shaft) (assoc head :contour contour :joined? true)])
      [path head])))

(def ^:private solid-head-stroke 0.05)

(defn- extend-full-head-shaft [path contour width tail?]
  (let [shaft (if tail? (curves/reverse-path path) path)]
    (when-let [last-segment (peek shaft)]
      (let [cap (peek last-segment)
            along (v/normalize (curves/direction last-segment 1) 1)
            across (normal along)
            local (fn [point]
                    (let [offset (v/displacement cap point)]
                      [(v/inner-product along offset) (v/inner-product across offset)]))
            half (/ width 2)
            strip [js/Number.NEGATIVE_INFINITY (- half) js/Number.POSITIVE_INFINITY half]
            depths (fn [points]
                     (for [[a b] (partition 2 1 (map local points))
                           t (v/segment-box-interval a b strip)]
                       (first (curves/interpolate a b t))))
            [leading back-left back-right trailing] contour
            rear (reduce max 0 (depths (curves/samples [back-left back-right])))
            front (reduce min js/Infinity (depths [(first leading) (peek leading)]))
            front (reduce min front (depths [(first trailing) (peek trailing)]))
            reach (+ rear (/ solid-head-stroke 2))]
        ;; Cover the full cap where the rear curve cuts across its stroke.
        ;; Keep the native contour and extend along the existing end tangent.
        (when (and (> rear (/ solid-head-stroke 2)) (< reach front))
          (let [joined (conj shaft (curves/line cap (v/translate cap (v/scale along reach))))]
            (if tail? (curves/reverse-path joined) joined)))))))

(defn- fit-solid-heads [{:keys [shafts heads] :as layout} style ends fit-full?]
  (let [{:keys [line-type path]} (first shafts)
        ends (remove #(= :none (first %)) ends)]
    (if (and (#{:solid :bold} line-type) (seq heads))
      (let [width (if (= :bold line-type) (:bold-width style) (:line-width style))
            [joined heads full-join?]
            (reduce (fn [[shaft heads full-join?] [[shape tail?] {:keys [type contour] :as head}]]
                      (if (= :solid type)
                        (if (= :full shape)
                          (let [extension (when fit-full? (extend-full-head-shaft shaft contour width tail?))]
                            [(or extension shaft) (conj heads head) (or full-join? (some? extension))])
                          (let [[shaft head] (fit-half-head-join shaft head width tail?)]
                            [shaft (conj heads head) full-join?]))
                        [shaft (conj heads head) full-join?]))
                    [path [] false] (map vector ends heads))]
        (cond-> (-> layout (assoc-in [:shafts 0 :path] joined) (assoc :heads heads))
          full-join? (assoc :fitted-full-head? true)))
      layout)))

(defn single-layout [object style]
  (let [layout (or (when (:arc object) (arc-layout object style))
                   (when (:outer-controls object) (legacy-curve-layout object style))
                   (spline-layout object style))
        curved? (or (:arc object) (:control object) (seq (:beziers object)))]
    (if (:outer-controls object) layout
      (fit-solid-heads layout style [[(head-shape object) false] [(tail-shape object) true]] curved?))))

(defn shaft-spacing [object style]
  (:shaft-spacing object (if (= :retrosynthetic (:arrow-type object))
                           (:head-length (head-style style))
                           (* 3 (:line-width style)))))

(defn shaft-settings [object style {:keys [equilibrium-ratio shaft-spacing] :as settings}]
  (when-not (#{:equilibrium :retrosynthetic} (:arrow-type object))
    (throw (ex-info "Select an arrow with parallel shafts" {})))
  (when (and (contains? settings :equilibrium-ratio)
             (not (and (= :equilibrium (:arrow-type object))
                       (number? equilibrium-ratio) (<= 0.01 equilibrium-ratio 655.35))))
    (throw (ex-info "Enter a forward to reverse shaft ratio from 0.01 to 655.35" {})))
  (when (and (contains? settings :shaft-spacing)
             (not (and (number? shaft-spacing) (<= 0.01 (/ shaft-spacing (:line-width style)) 655.35))))
    (throw (ex-info "Enter a positive shaft gap within the arrow's supported range" {})))
  (merge object settings))

(def head-dimensions [:head-length :head-center :head-width])
(def equilibrium-fields [:equilibrium-ratio :shaft-spacing])
(def head-shapes #{:none :full :half-left :half-right})
(def appearance-options {:head head-shapes :tail head-shapes :head-type #{:solid :hollow :open}
                         :line-type #{:solid :dash :bold :wavy} :no-go #{:none :cross :hash}})
(def appearance-fields (concat (keys appearance-options) [:line-width] head-dimensions equilibrium-fields))

(defn edit-appearance [object style settings]
  (when-not (= :arrow (:kind object)) (throw (ex-info "Select an arrow to edit its appearance" {})))
  (doseq [[key choices] appearance-options :when (contains? settings key)]
    (when-not (choices (get settings key)) (throw (ex-info (str "Unknown arrow " (name key)) {}))))
  (let [resize? (contains? settings :line-width)
        retro? (= :retrosynthetic (:arrow-type object))
        ;; Keep the visible head and shaft gap independent of stroke width.
        dimensions (merge (when (and resize? (not (:outer-controls object)))
                            (select-keys (head-style style) head-dimensions))
                          (select-keys settings (conj head-dimensions :line-width)))
        shafts (merge (when (or (and resize? (#{:equilibrium :retrosynthetic} (:arrow-type object)))
                                 (and retro? (contains? settings :head-length)))
                        {:shaft-spacing (shaft-spacing object style)})
                      (select-keys settings equilibrium-fields))
        style (merge style dimensions)
        width (:line-width style)]
    (when (and retro? (some #(contains? settings %) [:head :tail :head-type :head-center :head-width]))
      (throw (ex-info "Adjust the head length or shaft gap of a retrosynthesis arrow" {})))
    (when (and resize? (not (and (number? width) (<= (/ 1 65536) width 32767))))
      (throw (ex-info "Enter a positive line width within the arrow's supported range" {})))
    (when (and (:outer-controls object) (some #(contains? settings %) head-dimensions))
      (throw (ex-info "The imported Bézier handles determine the arrowhead dimensions" {})))
    (when (and (seq dimensions) (not (:outer-controls object)))
      (let [head (head-style style)]
        (doseq [[key limit] [[:head-length 327.67] [:head-center 655.35] [:head-width 655.35]]
                :let [value (get head key)]]
          (when-not (and (number? value) (<= 0.01 (/ value width) limit))
            (throw (ex-info "Enter positive arrowhead dimensions within the line-width range" {}))))
        (when (and (not retro?) (> (:head-center head) (:head-length head)))
          (throw (ex-info "Head inset cannot exceed the head length" {})))))
    (let [rephase? (or (and (contains? settings :line-type) (not= (:line-type settings) (:line-type object :solid)))
                       (and (contains? settings :head) (not= (:head settings) (head-shape object)))
                       (and (contains? settings :tail) (not= (:tail settings) (tail-shape object))))
          object (merge object (select-keys settings (keys appearance-options)))]
      (cond-> object
        rephase? (dissoc :dash-starts)
        (= :none (:no-go settings)) (dissoc :no-go)
        (and (= :none (:arrow-type object))
             (or (not= :none (head-shape object)) (not= :none (tail-shape object)) (#{:cross :hash} (:no-go object))))
        (assoc :arrow-type :normal)
        (seq dimensions) (update :style merge dimensions)
        (seq shafts) (shaft-settings style shafts)))))

(defn equilibrium-arm [object path shape]
  (-> object (dissoc :arc :control :control2)
      (assoc :from (ffirst path) :to (peek (peek path)) :beziers path :head shape :tail :none)))

(defn circular-equilibrium [{:keys [from to arc] :as object} style spacing ratio]
  (when-let [{:keys [start sweep position circular?]} (when arc (curves/ellipse-frame from arc))]
    (let [{:keys [center major minor angle]} arc
          radius (v/distance center major)]
      (when (and circular? (< spacing (* 2 radius)) (> (abs sweep) 1e-8))
        (let [half-gap (* (/ spacing 2) (- (js/Math.sign angle)))
              middle (+ start (/ sweep 2))
              chord-normal (normal (v/normalize (v/displacement from to) 1))
              arm (fn [offset fraction shape reverse?]
                    (let [scale (+ 1 (/ offset radius))
                          resize #(v/translate center (v/scale (v/displacement center %) scale))
                          half-sweep (* (/ sweep 2) fraction)
                          [a b] (if (= 1 fraction) [from to]
                                    [(position (- middle half-sweep)) (position (+ middle half-sweep))])]
                      (arc-layout (assoc object :from (resize (if reverse? b a)) :to (resize (if reverse? a b))
                                         :arc (assoc arc :major (resize major) :minor (resize minor)
                                                          :angle (* angle fraction (if reverse? -1 1)))
                                         :head shape :tail :none)
                                  style
                                  {:rounded-cutoff? (and (neg? angle) (or (not reverse?) (= 1 fraction)))
                                   ;; The reverse half-head follows the chord normal while its wing
                                   ;; remains attached to the tangent-based contour.
                                   :reverse-head-offset
                                   (when reverse?
                                     (v/scale chord-normal (* (if (= shape :half-right) 0.5 -0.5)
                                                               (:line-width style))))})))]
          ;; Shorten around the middle of the bend before fitting the heads.
          [(arm half-gap (min 1 ratio) (head-shape object) false)
           (arm (- half-gap) (min 1 (/ 1 ratio)) (tail-shape object) true)])))))

(defn curved-equilibrium [object style spacing ratio]
  (let [centerline (path object)
        paths [(curves/offset-path centerline (/ spacing -2))
               (curves/reverse-path (curves/offset-path centerline (/ spacing 2)))]
        shapes [(head-shape object) (tail-shape object)]
        measure (fn [path shape]
                  (let [length (curves/length path)
                        layout (spline-layout (equilibrium-arm object path shape) style)
                        shaft (curves/length (get-in layout [:shafts 0 :path]))]
                    {:path path :shape shape :length length :shaft shaft :layout layout}))
        [{a :shaft :as forward} {b :shaft :as reverse}] (map measure paths shapes)
        shorten (fn [{:keys [path shape length shaft layout]} limit]
                  (if (or (>= limit shaft) (< length 1e-8)) layout
                    (let [fraction (/ (+ limit (- length shaft)) length)]
                      (spline-layout (equilibrium-arm object (curves/centered-path path fraction) shape) style))))]
    [(shorten forward (* b ratio)) (shorten reverse (/ a ratio))]))

(defn- clear-opposing-barb [layout contour thickness]
  (let [segment (get-in layout [:shafts 0 :path 0])
        wing (some-> contour first peek)]
    (if (and segment wing)
      (let [from (first segment) to (peek segment)
            axis (v/displacement from to)
            length (v/len axis)
            direction (v/normalize axis 1)
            offset (v/displacement from wing)
            advance (v/inner-product offset direction)
            across (v/inner-product offset (normal direction))]
        (if (and (pos? advance) (<= across (+ 0.075 (/ thickness 2))))
          (let [gap (min (/ length 2) (+ advance (* 0.35 thickness)))]
            (assoc-in layout [:shafts 0 :path 0] (curves/line (v/translate from (v/scale direction gap)) to)))
          layout))
      layout)))

(defn straight-equilibrium [object style spacing ratio]
  (let [{:keys [from to]} object
        direction (v/normalize (v/displacement from to) 1)
        across (normal direction)
        length (v/distance from to)
        head (head-shape object) tail (tail-shape object)
        new-profile? (not= :legacy (:equilibrium-head-profile object))
        outward-barbs? (and (= :half-left head tail) new-profile?)
        balanced-barbs? (and (= 1 ratio) outward-barbs?)
        ;; Equal outward barbs reach beyond each endpoint by half the gap.
        ;; The opposite shaft still starts at its original endpoint.
        extension (if balanced-barbs? (/ spacing 2) 0)
        style (cond-> (assoc style :half-wing-allowance 0.1 :head-overlap 0.05)
                (and new-profile? (= :bold (:line-type object)) (some #{:half-left :half-right} [head tail]))
                (assoc :line-width (:bold-width style)))
        branch (fn [offset reduction shape reverse?]
                 (let [delta (v/scale across offset)
                       inset (min length (if (= shape :none) 0 (:head-center style)))
                       trim (/ (- length (+ inset (/ (- length inset) reduction))) 2)
                       ;; Shortening the forward shaft trims its bare end by
                       ;; the selected fraction of the full anchor span.
                       start-trim (if (and outward-barbs? (not reverse?)) (/ (- length (/ length reduction)) 2) trim)
                       a (v/translate from (v/translate delta (v/scale direction start-trim)))
                       b (v/translate to (v/translate delta (v/scale direction (- trim))))
                       tip (v/translate (if reverse? a b) (v/scale direction (if reverse? (- extension) extension)))
                       layout (spline-layout (assoc object :from (if reverse? b a) :to tip :head shape :tail :none)
                                             (cond-> style reverse? (assoc :half-rear-inset (:line-width style))))]
                   (if (and balanced-barbs? (= :hollow (:head-type object)))
                     (let [shift (v/scale across (/ (:line-width style) (if reverse? 2 -2)))]
                       (update layout :heads
                               (fn [heads]
                                 (mapv (fn [head]
                                         (update head :contour
                                                 (fn [path]
                                                   (mapv (fn [segment] (mapv #(v/translate % shift) segment)) path))))
                                       heads))))
                     layout)))
        forward (branch (/ spacing -2) (max 1 (/ 1 ratio)) head false)
        reverse (branch (/ spacing 2) (max 1 ratio) tail true)
        separate (fn [shaft head shape]
                   (if (and new-profile? (= :half-right shape))
                     (clear-opposing-barb shaft (get-in head [:heads 0 :contour]) (:line-width style))
                     shaft))]
    [(separate forward reverse tail) (separate reverse forward head)]))

(defn- native-barb-layout [{:keys [from to line-type] :as object} style spacing ratio]
  ;; Native half-heads select a shaft by the side their wings point toward.
  ;; Preserve this on import, including two heads on the same shaft.
  (let [axis (v/displacement from to)
        length (v/len axis)
        along (v/normalize axis 1) across (normal along)
        half-gap (/ spacing 2)
        thickness (if (= :bold line-type) (:bold-width style) (:line-width style))
        head (head-shape object) tail (tail-shape object)
        style (fit-heads style length head tail)
        center (:head-center style)
        cut (max 0 (- center 0.05))
        inner-length (max 0 (- length center))
        upper-fraction (min 1 ratio)
        lower-fraction (min 1 (/ 1 ratio))
        trim (fn [length fraction] (* 0.5 length (- 1 fraction)))
        upper-short (trim inner-length upper-fraction)
        lower-short (trim inner-length lower-fraction)
        head-upper? (= :half-left head)
        tail-upper? (= :half-right tail)
        reach (if (= ratio 1) half-gap 0)
        [head-short tail-short] (if head-upper? [upper-short lower-short] [lower-short upper-short])
        head-x (+ (- length head-short) reach)
        tail-x (- tail-short reach)
        lower-bare (if head-upper? lower-short (trim (max 0 (- head-x center)) lower-fraction))
        point (fn [x upper?]
                (v/translate from (v/translate (v/scale along x)
                                               (v/scale across (if upper? (- half-gap) half-gap)))))
        shaft (fn [upper? bare]
                (let [left (if (= upper? tail-upper?) (+ tail-x cut) bare)
                      right (if (= upper? head-upper?) (- head-x cut) (- length bare))
                      middle (/ (+ left right) 2)
                      a (point (min left middle) upper?) b (point (max right middle) upper?)]
                  {:path [(if upper? (curves/line a b) (curves/line b a))] :line-type line-type}))
        contour (fn [x upper? shape reverse?]
                  (let [right? (= :half-right shape)
                        rear (+ x (* center (if reverse? 1 -1)))
                        style (assoc style :line-width thickness
                                           :half-wing-allowance (if right? 0.05 0.1)
                                           :half-rear-inset (* thickness (if right? (if reverse? 0 0.5)
                                                                          (if reverse? 1 0))))]
                    {:contour (head-contour (point x upper?) (point rear upper?) shape style) :type :solid}))]
    {:shafts [(shaft true (trim length upper-fraction)) (shaft false lower-bare)]
     :heads [(contour head-x head-upper? head false) (contour tail-x tail-upper? tail true)]}))

(defn equilibrium-layout [object style]
  (let [spacing (shaft-spacing object style)
        ratio (max 0.01 (:equilibrium-ratio object 1))]
    (if (native-straight-barbs? object)
      (native-barb-layout object style spacing ratio)
      (let [[a b] (if (or (:arc object) (:control object) (seq (:beziers object)))
                    (mapv #(fit-solid-heads %1 style [[%2 false]] true)
                          (or (circular-equilibrium object style spacing ratio)
                              (curved-equilibrium object style spacing ratio))
                          [(head-shape object) (tail-shape object)])
                    (straight-equilibrium object style spacing ratio))]
        {:shafts (into (:shafts a) (:shafts b)) :heads (into (:heads a) (:heads b))}))))

(defn- retrosynthetic-layout [{:keys [to line-type] :as object} style]
  (let [spine (path object)
        lengths (curves/cumulative-lengths spine)
        length (peek lengths)
        reach (min (:head-length style) (* (/ 2 3) length))
        half-gap (min reach (/ (shaft-spacing object style) 2))]
    (if (<= half-gap 1e-8)
      {:shafts []}
      (let [body (curves/trim-path spine 0 (curves/length-parameter lengths (- length half-gap)))
            sides (mapv #(curves/offset-path body %) [(- half-gap) half-gap])
            ;; Each arm meets its shaft at the cut end, including on a bend.
            wing (fn [shaft] (v/translate to (v/scale (v/displacement to (peek (peek shaft))) (/ reach half-gap))))
            [a b] (mapv wing sides)
            width ((if (= :bold line-type) :bold-width :line-width) style)]
        {:shafts (conj (mapv #(hash-map :path % :line-type line-type) sides)
                       {:path [(curves/line a to) (curves/line to b)] :stroke-width (/ width (js/Math.sqrt 2))})}))))

(defn wave-intervals [length amplitude fit-tail?]
  (let [ideal (/ length amplitude)
        aligned (* 2 (js/Math.round (/ ideal 2)))
        ;; Straight, unheaded native waves reserve one extra quarter when
        ;; the shaft length cannot hold an exact number of half waves.
        available (if (< (abs (- aligned ideal)) 1e-8) aligned (inc ideal))
        halves (if fit-tail? (js/Math.ceil (/ (- ideal 1e-8) 2)) (js/Math.floor (/ available 2)))
        quarters (* 2 (max 1 halves))]
    [quarters (if fit-tail? quarters (max quarters available))]))

(defn wavy-path [path style fit-tail?]
  (let [path (curves/reverse-path path)
        lengths (curves/cumulative-lengths path)
        length (peek lengths)
        amplitude (/ (:bold-width style) 2)]
    (if (or (< length 1e-8) (< amplitude 1e-8)) path
      (let [[quarters intervals] (wave-intervals length amplitude fit-tail?)
            k 0.5522847498307934
            point (fn [fraction offset]
                    (let [t (if fit-tail? (curves/length-parameter lengths (* fraction length)) fraction)
                          center (curves/point path t)
                          nearby (curves/point path (if (= t 1) (- t 1e-5) (+ t 1e-5)))
                          tangent (if (= t 1) (v/displacement nearby center) (v/displacement center nearby))]
                      (v/translate center (v/normalize (normal tangent) offset))))]
        (mapv (fn [i]
                (let [a (/ i intervals) b (/ (inc i) intervals)
                      height (* (if (< (mod i 4) 2) 1 -1) amplitude)]
                  (if (even? i)
                    [(point a 0) (point a (* height k)) (point (+ a (* (- b a) (- 1 k))) height) (point b height)]
                    [(point a height) (point (+ a (* (- b a) k)) height) (point b (* height k)) (point b 0)])))
              (range quarters))))))

(defn- compute-layout [object style]
  (let [style (head-style style)
        geometry (case (:arrow-type object)
                   :equilibrium (equilibrium-layout object style)
                   :retrosynthetic (retrosynthetic-layout object style)
                   (single-layout object style))
        fit-tail? (or (seq (:heads geometry)) (:arc object) (:control object) (seq (:beziers object)))]
    (update geometry :shafts #(mapv (fn [shaft]
                                    (cond-> shaft (= :wavy (:line-type shaft))
                                      (update :path wavy-path style fit-tail?))) %))))

(defn- no-go-decoration [object style]
  (when (#{:cross :hash} (:no-go object))
    (let [curve (path object)
          [index t] (curves/location curve 0.5)
          segment (nth curve index)
          center (curves/at segment t)
          tangent (curves/direction segment t)
          direction (if (> (v/len-squared tangent) 1e-12) (v/normalize tangent 1) [1 0])
          width (/ (:no-go-size object (* 4 (:head-width (head-style style)))) 4)
          along (v/scale direction width)
          across (v/scale (normal direction) (* 2 width))
          stroke (fn [point reach] [(curves/line (v/displacement reach point) (v/translate point reach))])]
      (case (:no-go object)
        :cross [(stroke center (v/translate (v/scale along 2) across))
                (stroke center (v/displacement across (v/scale along 2)))]
        :hash (let [reach (v/displacement across along)]
                [(stroke (v/displacement along center) reach)
                 (stroke (v/translate center along) reach)])))))

(defn- reflected-layout [{:keys [from to] :as object} style]
  ;; Lay out the two offsets and heads in the usual orientation, then mirror
  ;; their ink together. The logical arrow endpoints stay in the same order.
  (let [reflect (v/reflection-through from to)
        reflect-path #(mapv (fn [segment] (mapv reflect segment)) %)]
    (-> (compute-layout (m/transform-object object reflect) style)
        (update :shafts #(mapv (fn [shaft] (update shaft :path reflect-path)) %))
        (update :heads #(mapv (fn [head] (update head :contour reflect-path)) %)))))

(defonce ^:private layouts (js/WeakMap.))

(defn layout [object style]
  ;; Unchanged arrows are shared by successive drawing previews.
  (let [[previous-style geometry] (.get layouts object)]
    (if (and geometry (= previous-style style))
      geometry
      (let [layout (if (:reflected-shafts? object) (reflected-layout object style)
                     (compute-layout object style))
            geometry (cond-> (assoc layout :decoration (no-go-decoration object style))
                       (= :dash (:line-type object))
                       (update :shafts (fn [shafts]
                                         (mapv (fn [shaft origin]
                                                 (cond-> shaft
                                                   (and (= :dash (:line-type shaft)) (= :end origin))
                                                   (assoc :dash-from-end? true)))
                                               shafts (concat (dash-starts object) (repeat :start))))))]
        (.set layouts object [style geometry])
        geometry))))

(defn balance-handle? [key]
  (#{:balance-forward :balance-reverse} key))

(defn- shaft-grip [object style zoom key]
  (let [reverse? (= key :balance-reverse)
        segment (get-in (layout object style) [:shafts (if reverse? 1 0) :path 0])
        anchor (first segment)
        tangent (when segment (curves/direction segment 0))
        direction (if (and tangent (> (v/len-squared tangent) 1e-12))
                    tangent (if reverse? (v/displacement (:to object) (:from object))
                                (v/displacement (:from object) (:to object))))
        side (if (:reflected-shafts? object) 1 -1)]
    (when (and anchor (> (v/len-squared direction) 1e-12))
      (let [outside (v/normalize (normal direction) (/ (* side 13) zoom))]
        {:key key :anchor anchor :point (v/translate anchor outside)}))))

(defn equilibrium-handles [object style zoom]
  (when (= :equilibrium (:arrow-type object))
    (keep #(shaft-grip object style zoom %) [:balance-forward :balance-reverse])))

(defn balance-drag [object style zoom key grip]
  (let [reverse? (= key :balance-reverse)
        ratio (:equilibrium-ratio object 1)
        fraction (min 1 (if reverse? (/ 1 ratio) ratio))
        minimum (if reverse? (/ 1 655.35) 0.01)
        as-ratio #(if reverse? (/ 1 %) %)
        samples (sort (into #{fraction minimum 1} (map #(/ % 6) (range 1 6))))
        track (keep (fn [amount]
                      (let [arrow (assoc object :equilibrium-ratio (as-ratio amount))]
                        (when-let [point (:point (shaft-grip arrow style zoom key))]
                          [amount point]))) samples)
        origin (or (some (fn [[amount point]] (when (= fraction amount) point)) track) grip)]
    ;; Project along the actual shaft grip's travel, including curved or reflected shafts.
    ;; Using the displacement keeps an off-centre grab from jumping.
    (fn [delta]
      (if (< (* zoom (v/len delta)) 0.5)
        ratio
        (let [pointer (v/translate origin delta)
              [_ amount]
              (reduce (fn [[best :as result] [[low a] [high b]]]
                        (let [foot (v/closest-point-on-edge pointer [a b])
                              distance (v/distance-squared pointer foot)
                              span (v/distance a b)]
                          (if (and (< distance best) (> span 1e-8))
                            [distance (+ low (* (- high low) (/ (v/distance a foot) span)))]
                            result)))
                      [js/Infinity fraction] (partition 2 1 track))]
          (if (and (= amount 1) (= fraction 1)) ratio (as-ratio amount)))))))

(defn painted-paths [object style]
  (let [{:keys [shafts heads decoration]} (layout object style)]
    (concat (keep :path shafts) (map :contour heads) decoration)))

(defn bounds-points [object style]
  (mapcat curves/bounds-points (painted-paths object style)))

(defn distance [object style point]
  (reduce min js/Infinity
          (for [path (painted-paths object style) [a b] (partition 2 1 (curves/samples path))]
            (v/distance-line-section a b point))))

(defn- straight-barb-outline [object {:keys [shafts heads]} style]
  (let [{:keys [contour joined?]} (first heads)]
    (when (and joined? (= 1 (count heads))
               (not (or (:arc object) (:control object) (:control2 object) (seq (:beziers object)))))
      (let [[leading rear] contour
            tip (first leading) wing (peek leading) back (peek rear)
            axis (v/normalize (v/displacement back tip) 1)
            across (normal axis)
            side (js/Math.sign (v/inner-product across (v/displacement back wing)))
            out (v/scale across side)
            height #(v/inner-product out (v/displacement back %))
            width (if (= :bold (:line-type (first shafts))) (:bold-width style) (:line-width style))
            root (if (= :none (head-shape object)) (:to object) (:from object))
            flat (v/translate root (v/scale out (* -0.5 width)))
            outer (v/translate flat (v/scale out width))]
        (when (> (height wing) width)
          (let [t (curves/point-inset #(height (curves/at rear %)) width 1)
                curved-base (first (curves/split rear t))
                join (peek curved-base)]
            (when (pos? (v/inner-product axis (v/displacement outer join)))
              ;; Trace the flat edge through to the tip and meet the other shaft edge on the barb's curve.
              [(curves/line flat tip) leading curved-base (curves/line join outer)])))))))

(defn painted-shaft-path [{:keys [path dash-from-end?]}]
  (if (and dash-from-end? (seq path)) (curves/reverse-path path) path))

(defn arrow-outline-width [object style]
  (get style (if (= :bold (:line-type object)) :bold-width :line-width)))

(defn ink-paths
  "Paths and paint shared by the renderer and pointer hit testing."
  [object style]
  (let [{:keys [shafts heads decoration] :as geometry} (layout object style)
        outline (straight-barb-outline object geometry style)
        outline-width (arrow-outline-width object style)
        attrs {:fill "none" :stroke (:color style) :stroke-width (:line-width style)
               :stroke-linecap "butt" :stroke-linejoin "miter"}]
    (concat
     (if outline
       [{:key "outline" :path outline :closed? true :attrs {:fill (:color style) :stroke "none"}}]
       (concat
        (for [[i {:keys [line-type stroke-width] :as shaft}] (map-indexed vector shafts)
              :let [dash-length (when (= line-type :dash) (:hash-spacing style))]]
          {:key (str "s" i) :path (painted-shaft-path shaft) :dash-length dash-length
           :attrs (cond-> attrs
                    (= line-type :bold) (assoc :stroke-width (:bold-width style))
                    stroke-width (assoc :stroke-width stroke-width)
                    dash-length (assoc :stroke-dasharray (str dash-length " " dash-length)))})
        (for [[i {:keys [contour type joined?]}] (map-indexed vector heads)
              :let [outline? (#{:hollow :open} type)]]
          {:key (str "h" i) :path contour :closed? true
           :attrs (cond-> (assoc attrs :fill (case type :hollow "white" :open "none" (:color style))
                                      :stroke-width (if outline? outline-width solid-head-stroke))
                    (and (or joined? (:outer-controls object)) (not outline?)) (assoc :stroke "none"))})))
     (for [[i path] (map-indexed vector decoration)]
       {:key (str "d" i) :path path
        :attrs (assoc attrs :stroke-width outline-width)}))))

(defn- ink-points [path]
  (let [segment-points (fn [[from _ _ to :as segment]]
                         (if (= segment (curves/line from to))
                           [from]
                           (pop (curves/samples [segment]))))]
    (vec (dedupe (concat (mapcat segment-points path) [(last (last path))])))))

(defn sampled-ink-paths [object style]
  (into []
        (keep (fn [{:keys [path closed?] :as part}]
                (when (seq path)
                  (let [points (ink-points path)]
                    (when (> (count points) 1)
                      (assoc part :points (if (and closed? (= (first points) (peek points)))
                                            (pop points) points)))))))
        (ink-paths object style)))

(defn render [object style]
  [:g (for [{:keys [key path closed? attrs]} (ink-paths object style)]
        ^{:key key} [:path (assoc attrs :d (str (curves/data path) (when closed? " Z")))])])
