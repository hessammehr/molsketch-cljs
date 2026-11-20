(ns molsketch-cljs.glycoside-templates
  (:require [molsketch-cljs.construction :as construction]
            [molsketch-cljs.util :as v]))

(def ^:private h (/ (js/Math.sqrt 3) 2))

(def alpha-l-rhamnose
  {:id :alpha-l-rhamnose :name "α-L-Rhamnopyranose" :mol-chiral 1
   :point-units :bond-length :anchor 7 :share-atom? true
   ;; C1, O5, C5, C4, C3, C2, followed by the anomeric oxygen and substituents.
   :points [[h 0.5] [0 1] [(- h) 0.5] [(- h) -0.5] [0 -1] [h -0.5]
            [(* 2 h) 1] [(* -2 h) 1] [(* -2 h) -1] [0 -2] [(* 2 h) -1]]
   :elements {1 :O 6 :O 8 :O 9 :O 10 :O}
   :bonds [[0 1] [1 2] [2 3] [3 4] [4 5] [5 0]
           [0 6 :hash] [2 7 :wedge] [3 8 :hash] [4 9 :wedge] [5 10 :wedge]]})

(def ^:private steroid-edges
  ;; Conventional carbon numbering from the A ring through the D ring.
  [[1 2] [2 3] [3 4] [4 5] [5 6] [6 7] [7 8] [8 9] [9 10] [10 1] [10 5]
   [9 11] [11 12] [12 13] [13 14] [14 8] [14 15] [15 16] [16 17] [17 13]
   [13 18 :wedge] [10 19 :wedge]])

(def ouabagenin
  (let [spread (js/Math.sin (v/degree-to-radian 72))
        slope (js/Math.cos (v/degree-to-radian 72))
        tip (+ spread (js/Math.sin (v/degree-to-radian 36)))
        right (* 3 h)
        step (fn [p angle] (v/translate p (v/rotate-degrees [1 0] (- angle))))
        d-ring [[(+ right spread) (+ -0.5 slope)] [(+ right tip) -1]
                [(+ right spread) (- -1.5 slope)]]
        c19 [0 -1.13]
        steroid (into [[(- h) -0.5] [(* -2 h) 0] [(* -2 h) 1] [(- h) 1.5] [0 1]
                       [h 1.5] [(* 2 h) 1] [(* 2 h) 0] [h -0.5] [0 0]
                       [h -1.5] [(* 2 h) -2] [right -1.5] [right -0.5]]
                      (concat d-ring [(step [right -1.5] -84) c19]))
        c20 (step (peek d-ring) -72)
        [a b c d e] (construction/polygon-from-edge c20 (step c20 -18) 5 :left)
        ;; C20, C21, C22, C23, O21, O23, then O1, O3, O5, O11, O14, O19, H8 and H9.
        points (into steroid [a e b c d (step c -36)
                              (step (steroid 0) -135) (step (steroid 2) 150) (step (steroid 4) 90)
                              (step (steroid 10) -120) (step (steroid 13) 84) (step c19 -135)
                              (step (steroid 7) -90) (step (steroid 8) 90)])
        bonds [[17 20 :wedge] [20 21] [20 22 :solid 2] [22 23] [23 24] [24 21] [23 25 :solid 2]
               [1 26 :wedge] [3 27 :wedge] [5 28 :wedge] [11 29 :hash] [14 30 :wedge]
               [19 31] [8 32 :wedge] [9 33 :hash]]]
    {:id :ouabagenin :name "Ouabagenin" :mol-chiral 1 :point-units :bond-length :anchor 27
     :points points
     :elements (merge (zipmap (map dec [24 25 26 27 28 29 30 31]) (repeat :O))
                      {31 :H 32 :H})
     :bonds (mapv (fn [[a b display order]] [(dec a) (dec b) display order])
                  (concat steroid-edges bonds))}))
