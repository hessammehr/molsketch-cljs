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
      (let [bonds (select-keys (:bonds document) marked)
            edge-id (into {} (keep (fn [[id {:keys [order display display2] :or {order 1 display :solid} :as bond}]]
                                     (when (and (#{1 1.5} order) (= :solid display)
                                                (not= :dash display2) (not (m/dative-bond? bond)))
                                       [(:nodes bond) id]))) bonds)
            circles (keep (partial circle-ink document) (:objects document))
            faces (into {} (for [face (ring-fills/faces (assoc document :bonds bonds))
                                 :let [ids (set (map edge-id (aromatic/edges face)))
                                       points (:points (ring-fills/face-shape document face))]
                                 :when (and points (not (contains? ids nil)))
                                 :let [[ink & others] (filter #(match-ink points %) circles)]
                                 :when (and ink (empty? others))]
                             [face {:bonds ids :circle (:id ink)
                                    :style (-> (select-keys ink [:color :line-width])
                                               (assoc :radius-ratio (/ (:radius ink) (aromatic/mean-edge-length points))))}]))
            picked (m/expand-selection document selection)
            selected (m/selection-nodes document picked)]
        (into []
              (comp (filter #(or (empty? selection)
                                 (some (fn [face] (or (some selected face)
                                                      (picked [:objects (:circle (faces face))]))) %)))
                    (mapcat #(map faces %)))
              (aromatic/joined-by-vertex (sort (keys faces))))))))

(defn clear-reviewed [document bonds]
  (let [items (into #{} (map #(vector :bonds %)) bonds)]
    (update document :warnings
            (fn [warnings]
              (into [] (keep (fn [warning]
                               (if (= :native-aromatic-orders (:kind warning))
                                 (when-let [remaining (not-empty (set/difference (:items warning) items))]
                                   (assoc warning :items remaining))
                                 warning))) warnings)))))

(defn circle-style [candidates system]
  (let [styles (map :style (filter #(set/subset? (:bonds %) (:bonds system)) candidates))
        {:keys [radius-ratio color line-width] :as first-style} (first styles)]
    (when (and first-style
               (every? #(and (= color (:color %)) (< (abs (- line-width (:line-width %))) 0.01)
                             (< (abs (- radius-ratio (:radius-ratio %))) 0.002)) styles))
      first-style)))
