(ns molsketch-cljs.templates
  (:require [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.constants :as const]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

;; Rooted fragments for the original grafting functions.
;; l^2 = 2r^2 (1-cos(theta))
(defn ring [n]
  (let [theta (/ (* 2 (.-PI js/Math)) n)
        b const/bond-length
        r (/ b (js/Math.sqrt (* 2 (- 1 (js/Math.cos theta)))))
        nodes (into {} (for [a (range n) :let [t (* a theta)]]
                         [a {:pos [(- (* r (js/Math.cos t)) r b) ; +b so root points to [1 0]
                                   (* r (js/Math.sin t))]}]))
        bonds (into {(dec n) {:nodes #{0 (dec n)}}} ; closing bond
                    (for [b (range (dec n))]
                      [b {:nodes #{b (inc b)}}]))]
    {:nodes nodes :bonds bonds :root {:bonds 0 :nodes 0}}))

(def templates
  {:methyl {:nodes {0 {:pos [1 0]}} :bonds nil :root {:nodes 0}}
   :cyclopropyl (ring 3)
   :cyclobutyl (ring 4)
   :cyclopentyl (ring 5)
   :cyclohexyl (ring 6)})

;; The chair's foreground edges use the document's bold stroke. Lengths
;; are relative; each new template is sized from the current bond length.
(def chair-points [[-1.18 -0.06] [-0.67 -0.79] [0.30 -0.54]
                   [1.29 -0.81] [0.72 0.12] [-0.29 0.40]])
(def chair-bonds [[0 1] [1 2] [2 3] [3 4 :bold] [4 5 :bold] [5 0 :bold]])

(def decalin
  (let [h (/ (js/Math.sqrt 3) 2) w (* 2 h)]
    {:id :decalin :name "Decalin"
     :points [[(- w) -0.5] [(- h) -1] [0 -0.5] [h -1] [w -0.5]
              [w 0.5] [h 1] [0 0.5] [(- h) 1] [(- w) 0.5]]
     :bonds (conj (mapv vector (range 10) [1 2 3 4 5 6 7 8 9 0]) [2 7])}))

(def catalog
  [{:id :cyclohexane-chair :name "Cyclohexane chair" :points chair-points :bonds chair-bonds}
   {:id :oxane-chair :name "Oxane chair" :points chair-points :bonds chair-bonds :elements {2 :O}}
   {:id :norbornane :name "Norbornane"
    :points [[-1.15 0.12] [-0.72 -0.68] [0.40 -0.80] [1.15 -0.12]
             [0.72 0.68] [-0.40 0.80] [0 -0.38]]
    :bonds [[0 1] [1 2] [2 3] [3 4 :bold] [4 5 :bold] [5 0 :bold] [0 6] [6 3]]}
   decalin])

(defn build [{:keys [points bonds elements]} style]
  (let [[fragment ids] (reduce (fn [[document ids] [index point]]
                                (let [elem (get elements index :C)
                                      [document id] (m/add-atom document point {:elem elem})]
                                  [document (conj ids id)]))
                              [(assoc m/blank :style style) []] (map-indexed vector points))
        fragment (reduce (fn [doc [a b display]] (m/connect doc (ids a) (ids b) {:display (or display :solid)}))
                         fragment bonds)]
    (m/normalize-bonds fragment (:bond-length style))))

(defn find-template [id style]
  (when-let [definition (some #(when (= id (:id %)) %) catalog)]
    {:name (:name definition) :fragment (build definition style)}))

(defn positioned [fragment position angle]
  (let [[left top right bottom] (drawing/bounds fragment)
        center [(/ (+ left right) 2) (/ (+ top bottom) 2)]]
    (m/transform-selection fragment #{} #(v/translate position (v/rotate-degrees (v/displacement center %) angle)))))

(defn place [document fragment position angle]
  (m/append-document document (positioned fragment [0 0] angle) position))

(defn attachment-site? [document id]
  (when-let [node (get-in document [:nodes id])]
    (if-let [group (:abbreviation node)]
      (< (count (m/neighbours document id)) (if-let [ports (:ports group)] (count ports) 1))
      (and (atoms/simple-label? node) (pos? (construction/available-hydrogens document id))))))

(defn attachment-anchor [fragment]
  (first (sort-by (fn [id] [(get-in fragment [:nodes id :pos]) id])
                  (filter #(attachment-site? fragment %) (keys (:nodes fragment))))))

(defn attachment-directions [document id]
  (let [[other & others] (m/neighbours document id)]
    (if (and other (empty? others))
      (let [axis (v/angle (v/displacement (get-in document [:nodes id :pos]) (get-in document [:nodes other :pos])))]
        [(+ axis 120) (- axis 120)])
      [(construction/open-direction document id)])))

(defn attachment-transform [document fragment target anchor angle turn]
  (let [start (get-in document [:nodes target :pos])
        origin (get-in fragment [:nodes anchor :pos])
        length (get-in document [:style :bond-length])
        occupied (map :pos (vals (:nodes document)))
        overlap (fn [point other] (max 0 (- 0.95 (/ (v/distance-squared point other) (* length length)))))]
    (->> (for [direction (if (some? angle) [angle] (attachment-directions document target))
               local (attachment-directions fragment anchor)
               :let [direction (+ direction turn)
                     endpoint (v/translate start (v/rotate-degrees [length 0] direction))
                     rotation (- (+ direction 180) local)
                     transform #(v/translate endpoint (v/rotate-degrees (v/displacement origin %) rotation))
                     points (map (comp transform :pos) (vals (:nodes fragment)))
                     crowding (reduce + (for [p points q occupied] (overlap p q)))]]
           {:transform transform :rank [crowding (abs (- (mod (+ rotation 180) 360) 180))]})
         (sort-by :rank)
         first :transform)))

(defn attach
  "Join a rigid copy to an existing atom with a single bond."
  [document fragment target {:keys [anchor angle turn] :or {turn 0}}]
  (let [anchor (or anchor (attachment-anchor fragment))]
    (when-not (attachment-site? fragment anchor)
      (throw (ex-info "The template needs an attachment atom with room for a single bond" {:atom anchor})))
    (when-not (attachment-site? document target)
      (throw (ex-info "This atom has no room for a template bond" {:atom target})))
    (let [f (attachment-transform document fragment target anchor angle turn)
          [added selection ids] (m/append-document document (m/transform-selection fragment #{} f) [0 0])
          id (m/next-id added)
          joined (m/connect added target (ids [:nodes anchor]))
          [from to] (::drawing/axis (meta (drawing/bond joined id)))]
      (when (< (v/distance from to) (* 2 (:line-width (drawing/style joined (get-in joined [:bonds id])))))
        (throw (ex-info "Rotate the template to leave room around its attachment labels" {:atom target})))
      {:document joined :selection (conj selection [:bonds id]) :attachment id :atom target})))
