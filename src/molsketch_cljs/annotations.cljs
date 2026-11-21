(ns molsketch-cljs.annotations
  "Place chemical marks in the same drawing geometry used by the editor and command plans."
  (:require [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(defn adjust-charge [document id delta circled?]
  (let [node (atoms/adjust-charge document id delta)
        charge (:charge node 0)
        marks (filterv (complement (comp symbols/charge-signs :symbol)) (:chemical-symbols node))]
    (m/edit-atom document id
                 (cond-> node
                   (some? circled?)
                   (assoc :chemical-symbols (cond-> marks
                                              (and circled? (= 1 (abs charge)))
                                              (conj {:symbol (if (pos? charge) :circle-plus :circle-minus)})))))))

(defn toggle-doublet [document id]
  (let [before (get-in document [:nodes id])
        radical (if (= 2 (:radical before)) 0 2)
        after (atoms/update-atom document id {:radical radical})]
    (m/edit-atom document id (cond-> after (= 2 radical) symbols/with-electron))))

(defn overall-charge [document point charge]
  {:kind :text :pos (v/translate point [0 (/ (get-in document [:style :font-size]) 4)])
   :overall-charge? true :text-anchor "middle"
   :text (str (when (> (abs charge) 1) (abs charge)) (if (pos? charge) "+" "-"))})

(defn- lone-pair-placement [document id point moving]
  (let [node (get-in document [:nodes id])
        pos (:pos node)
        box (or (:box (drawing/label-layout document id)) [pos pos])
        {:keys [font-size line-width]} (drawing/style document node)
        direction (v/displacement pos point)
        [x y :as axis] (if (> (v/len direction) 1.25) (v/normalize direction 1) [0 -1])
        spacing (if (or (:separation moving) (:span moving)) (v/len (symbols/lone-pair-separation moving))
                    (* 0.3 font-size))
        separation (v/scale [(- y) x] spacing)
        padding (+ (symbols/lone-pair-radius separation) (* 1.4 line-width))
        padded (v/segment-box box padding)
        reach (+ 1 spacing padding (reduce max (map #(v/distance pos %) (v/box-corners padded))))
        ray (v/scale axis reach)
        exit (fn [start] (or (second (v/segment-box-interval start (v/translate start ray) padded)) 0))
        distance (reduce max padding (map #(* reach (exit %)) (symbols/dot-centres {:pos pos :separation separation})))]
    {:offset (v/scale axis distance) :separation separation}))

(defn pair-at [node point radius]
  (->> (for [{:keys [symbol offset] :as mark} (:chemical-symbols node)
             :when (and (= symbol :lone-pair) offset)
             :let [distance (v/distance point (v/translate (:pos node) offset))]
             :when (<= distance radius)]
         [distance mark])
       (sort-by first) first second))

(defn set-lone-pair
  "Set the pair toward a point, toggle it when enabled is nil, or move an existing mark."
  [document id point enabled & [moving]]
  (let [node (get-in document [:nodes id])
        {:keys [offset] :as placement} (lone-pair-placement document id point moving)
        mark (assoc placement :symbol :lone-pair)
        found (or (pair-at node point 2.8) (pair-at node (v/translate (:pos node) offset) 2.8))
        marks (vec (:chemical-symbols node))
        updated (cond
                  moving (if (and found (not= moving found)) marks
                           (mapv #(if (= moving %) (merge % placement) %) marks))
                  (nil? enabled) (if found (filterv #(not= found %) marks)
                                     (conj marks mark))
                  (and enabled (nil? found)) (conj marks mark)
                  (and (not enabled) found) (filterv #(not= found %) marks)
                  :else marks)]
    (->> (m/edit-atom document id (symbols/identify-lone-pairs (assoc node :chemical-symbols updated)))
         m/retain-arrow-anchors
         (mechanism-arrows/reflow-edited-ink document))))
