(ns molsketch-cljs.annotations
  "Place chemical marks in the same drawing geometry used by the editor and command plans."
  (:require [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.drawing :as drawing]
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

(defn- lone-pair-offset [document id point]
  (let [node (get-in document [:nodes id])
        pos (:pos node)
        box (or (:box (drawing/label-layout document id)) [pos pos])
        direction (v/displacement pos point)
        axis (if (> (v/len direction) 1.25) (v/normalize direction 1) [0 -1])
        reach (+ 1 (reduce max (map #(v/distance pos %) box)) (v/distance (first box) (second box)))
        end (v/translate pos (v/scale axis reach))
        exit (or (second (v/segment-box-interval pos end (vec (mapcat identity box)))) 0)
        gap (* 2.2 (:line-width (drawing/style document node)))]
    (v/scale axis (+ (* reach exit) gap))))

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
        offset (lone-pair-offset document id point)
        found (or (pair-at node point 2.8) (pair-at node (v/translate (:pos node) offset) 2.8))
        marks (vec (:chemical-symbols node))
        updated (cond
                  moving (if (and found (not= moving found)) marks
                           (mapv #(if (= moving %) (assoc % :offset offset) %) marks))
                  (nil? enabled) (if found (filterv #(not= found %) marks)
                                     (conj marks {:symbol :lone-pair :offset offset}))
                  (and enabled (nil? found)) (conj marks {:symbol :lone-pair :offset offset})
                  (and (not enabled) found) (filterv #(not= found %) marks)
                  :else marks)]
    (m/edit-atom document id (assoc node :chemical-symbols updated))))
