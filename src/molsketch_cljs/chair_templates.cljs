(ns molsketch-cljs.chair-templates)

;; Pyranoses start at C1 and follow C2–C5 and the ring oxygen.
;; The anomeric hydroxyl is atom 7, ready to share its oxygen in a glycoside.
(def amino-pyranoses
  [{:id :3-amino-3-deoxy-alpha-d-glucopyranose
    :name "3-Amino-3-deoxy-α-D-glucopyranose"
    :mol-chiral 1 :anchor 7 :point-units :bond-length
    :points [[0 0] [-0.944 -0.299] [-1.888 0] [-2.487 -0.869] [-1.483 -0.614] [-0.510 -0.839]
             [0 1.034] [-0.479 0.644] [-2.888 0] [-3.446 -0.584] [-1.978 -1.468] [-1.483 -2.323]]
    :elements {5 :O 6 :O 7 :O 8 :N 9 :O 11 :O}
    :label-alignments {7 :right}
    :bonds [[0 1 :wedge] [1 2 :bold] [3 2 :wedge] [3 4] [4 5] [5 0]
            [0 6] [1 7 :wedge] [2 8 :wedge] [3 9] [4 10 :hash] [10 11]]}
   {:id :6-amino-6-deoxy-alpha-d-glucopyranose
    :name "6-Amino-6-deoxy-α-D-glucopyranose"
    :mol-chiral 1 :anchor 7 :point-units :bond-length
    :points [[0 0] [0.510 -0.869] [1.468 -0.600] [2.442 -0.869] [1.873 0.030] [0.959 -0.240]
             [-0.015 0.959] [-0.479 -0.577] [1.993 -1.453] [3.431 -0.577] [2.907 -0.255] [3.641 0.494]]
    :elements {5 :O 6 :O 7 :O 8 :O 9 :O 11 :N}
    :bonds [[0 1] [1 2] [2 3] [3 4 :wedge] [4 5 :bold] [0 5 :wedge]
            [0 6] [1 7 :hash] [2 8 :hash] [3 9] [4 10 :wedge] [10 11]]}])

(def deoxystreptamine
  {:id :2-deoxystreptamine
   :name "2-Deoxystreptamine"
   :mol-chiral 1 :point-units :bond-length
   ;; Ring vertices follow the chair from the left substitution site.
   :points [[0 0] [0.959 0.255] [1.948 0] [2.457 0.884] [1.483 0.554] [0.554 0.839]
            [-0.959 0.285] [0.509 -0.584] [2.922 0.210] [3.386 0.622] [-0.446 0.839]]
   :elements {6 :O 7 :O 8 :O 9 :N 10 :N}
   :bonds [[0 1] [1 2] [2 3] [3 4 :wedge] [4 5 :bold] [0 5 :wedge]
           [0 6] [1 7 :hash] [2 8 :hash] [3 9] [5 10 :wedge]]})
