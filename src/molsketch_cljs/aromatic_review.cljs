(ns molsketch-cljs.aromatic-review
  "Locate the current outline and bonds named by a native aromatic-order warning."
  (:require [clojure.set :as set]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.util :as v]))

(defn warned-bonds [document]
  (into #{} (comp (filter #(= :native-aromatic-orders (:kind %)))
                  (mapcat :items) (filter #(= :bonds (first %))) (map second))
        (:warnings document)))

(defn- circle-ink [document [id {:keys [shape major minor center filled? dashed?] :as object}]]
  (when (and (= shape :oval) (not (or filled? dashed?)))
    (let [u (v/displacement center major) w (v/displacement center minor)
          radius (v/len u) r (v/len w)]
      ;; A native CDXML save rounds the two axes independently.
      (when (and (pos? radius) (< (abs (- radius r)) 0.02)
                 (< (abs (v/inner-product u w)) (* 0.02 radius)))
        (let [style (drawing/style document object)]
          {:id id :center center :radius (/ (+ radius r) 2)
           :color (:color style) :line-width (shapes/stroke-width object style)})))))

(defn- match-ink [points {:keys [center radius line-width]}]
  (let [edges (aromatic/paired points)]
    (and (< (v/distance (aromatic/center points) center) 0.03)
         (v/inside-polygon? edges center)
         (every? #(> (apply v/distance-line-section (conj % center)) (+ radius (/ line-width 2))) edges))))

(defn candidates [document selection]
  (let [marked (warned-bonds document)]
    (when (seq marked)
      (let [bonds (:bonds document)
            edge-id (into {} (keep (fn [[id {:keys [order display display2] :or {order 1 display :solid} :as bond}]]
                                     (when (and (#{1 1.5} order) (= :solid display)
                                                (not= :dash display2) (not (m/dative-bond? bond)))
                                       [(:nodes bond) id]))) bonds)
            circles (keep (partial circle-ink document) (:objects document))
            faces (for [face (ring-fills/faces document)
                        :let [ids (set (map edge-id (aromatic/edges face)))
                              warned? (every? marked ids)]
                        :when (and (not (contains? ids nil))
                                   (or warned? (every? #(= 1.5 (:order (bonds %))) ids)))
                        :let [points (:points (ring-fills/face-shape document face))]
                        :when points
                        :let [[ink & others] (filter #(match-ink points %) circles)]
                        :when (and ink (empty? others))]
                    {:face face :bonds ids :warned? warned? :circle (:id ink)
                     :style (-> (select-keys ink [:color :line-width])
                                (assoc :radius-ratio (/ (:radius ink) (aromatic/mean-edge-length points))))})
            by-bonds (into {} (map (juxt :bonds identity)) faces)
            picked (m/expand-selection document selection)
            selected (m/selection-nodes document picked)
            picked-face? (fn [{:keys [face circle]}] (or (some selected face) (picked [:objects circle])))]
        ;; A second face with intact orders can belong to the same repair when it
        ;; shares a bond with the flagged circuit and still carries its own oval.
        (into []
              (comp (map #(mapv by-bonds %)) (filter #(some :warned? %))
                    (filter #(or (empty? selection) (some picked-face? %))) cat)
              (aromatic/joined-by-vertex (mapv :bonds faces)))))))

(defn clear-reviewed [document bonds]
  (let [items (into #{} (map #(vector :bonds %)) bonds)]
    (update document :warnings
            (fn [warnings]
              (into [] (keep (fn [warning]
                               (if (= :native-aromatic-orders (:kind warning))
                                 (when-let [remaining (not-empty (set/difference (:items warning) items))]
                                   (assoc warning :items remaining))
                                 warning))) warnings)))))

(defn apply-circle-styles [document styles {:keys [bonds fused?] :as system}]
  (if fused?
    (let [face-styles (into {} (keep (fn [{:keys [bonds]}] (find styles bonds)))
                            (drawing/aromatic-face-bonds document system))]
      (cond-> system (seq face-styles) (assoc :face-styles face-styles)))
    (cond-> system (styles bonds) (assoc :circle-style (styles bonds)))))
