(ns molsketch-cljs.templates
  (:require [molsketch-cljs.constants :as const]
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

(def catalog
  [{:id :cyclohexane-chair :name "Cyclohexane chair" :points chair-points :bonds chair-bonds}
   {:id :oxane-chair :name "Oxane chair" :points chair-points :bonds chair-bonds :elements {2 :O}}
   {:id :norbornane :name "Norbornane"
    :points [[-1.15 0.12] [-0.72 -0.68] [0.40 -0.80] [1.15 -0.12]
             [0.72 0.68] [-0.40 0.80] [0 -0.38]]
    :bonds [[0 1] [1 2] [2 3] [3 4 :bold] [4 5 :bold] [5 0 :bold] [0 6] [6 3]]}])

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
