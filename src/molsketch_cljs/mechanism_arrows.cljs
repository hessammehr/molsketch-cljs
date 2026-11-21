(ns molsketch-cljs.mechanism-arrows
  "Fit attached mechanism arrows around the marks they point to."
  (:require [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(defn bond-ends [document id]
  (mapv #(get-in document [:nodes % :pos]) (m/ends (get-in document [:bonds id]))))

(defn bond-contact [document [_ id :as item] [a b :as ends] fraction point]
  (let [contact (curves/interpolate a b fraction)
        shape (get (drawing/bond-artwork document) id)]
    (when-let [ink (crossings/band (drawing/bond-primitives shape) ends contact 0)]
      {:point contact :ink ink :approach (v/displacement contact point)
       :anchor {:item item :fraction fraction}})))

(defn atom-contact [document [_ id :as item]]
  (when-let [point (get-in document [:nodes id :pos])]
    {:atom id :point point :anchor {:item item}}))

(defn- pair-contact [id {:keys [pos pair-id] :as pair}]
  {:pair pair :point pos :anchor {:item [:nodes id] :pair-id pair-id}})

(defn pair-at [document point zoom]
  (let [candidates (for [[id node] (:nodes document)
                         :when (some :pair-id (:chemical-symbols node))
                         pair (drawing/atom-symbols document id)
                         :when (and (= :lone-pair (:symbol pair)) (:pair-id pair))
                         :let [[a b] (symbols/dot-centres pair)
                               radius (symbols/lone-pair-radius (symbols/lone-pair-separation pair))
                               limit (+ radius (min 1.25 (/ 3 zoom)))
                               distance (v/distance-line-section a b point)]
                         :when (<= distance limit)]
                     [distance id pair])]
    (when-let [[_ id pair] (first (sort-by #(subvec % 0 2) candidates))]
      (pair-contact id pair))))

(defn attached-contact [document point {:keys [item fraction pair-id]}]
  (let [[kind id] item]
    (case kind
      :nodes (if pair-id
               (when-let [pair (some #(when (= pair-id (:pair-id %)) %) (drawing/atom-symbols document id))]
                 (pair-contact id pair))
               (atom-contact document item))
      :bonds (let [[a b :as ends] (bond-ends document id)]
               (when (and a b (not= a b) (number? fraction))
                 (bond-contact document item ends fraction point)))
      nil)))

(defn- clear-pair [{:keys [pos] :as pair} tangent gap]
  (let [direction (v/normalize tangent 1)
        radius (+ gap (symbols/lone-pair-radius (symbols/lone-pair-separation pair)))
        exits (keep (fn [dot]
                      (let [offset (v/displacement pos dot)
                            along (v/inner-product direction offset)
                            remaining (+ (- (* radius radius) (v/len-squared offset)) (* along along))]
                        (when (>= remaining 0) (+ along (js/Math.sqrt remaining)))))
                    (symbols/dot-centres pair))]
    (v/translate pos (v/scale direction (reduce max gap exits)))))

(defn clear-end [document {:keys [atom pair point ink approach]} tangent {:keys [margin line-width]}]
  (cond
    pair (clear-pair pair tangent (+ margin (/ line-width 2)))
    atom
    (let [direction (v/normalize tangent 1)
          clipped (drawing/clip-label document atom (v/translate point direction) line-width margin)
          gap (+ margin (/ line-width 2))
          end (v/translate point (v/scale direction gap))]
      (if (= clipped point)
        (if (selection/bond-at document end (/ gap 2))
          ;; When the tangent follows a bond into the atom, find a nearby gap in the ink.
          (or (some (fn [angle]
                      (let [candidate (v/translate point (v/rotate-degrees (v/scale direction (* 2 gap)) angle))]
                        (when-not (selection/bond-at document candidate (/ gap 2)) candidate)))
                    [0 15 -15 30 -30 45 -45 60 -60])
              end)
          end)
        clipped))
    :else (let [{:keys [axis low high]} ink
          side (v/inner-product tangent axis)
          side (if (< (abs side) 1e-8) (v/inner-product approach axis) side)
          offset (if (neg? side) (- low margin) (+ high margin))]
      (v/translate point (v/scale axis offset)))))

(defn inward-tangent [path end]
  (if (= end :from) (curves/direction (first path) 0)
    (v/invert (curves/direction (peek path) 1))))

(defn clear-span? [from to start end width]
  (let [chord (v/displacement from to)]
    (> (v/inner-product chord (v/displacement start end)) (* width (v/len chord)))))

(defn attach-end [document arrow end contact]
  (let [point (:point contact)
        opposite (arrow (if (= end :from) :to :from))
        style (drawing/style document arrow)
        width (:line-width style)]
    (when (and point (> (v/distance opposite point) width))
      (let [path (arrows/path (arrows/set-handle arrow end point))
            endpoint (clear-end document contact (inward-tangent path end) style)]
        (when (clear-span? point opposite endpoint opposite width)
          (-> (arrows/set-handle arrow end endpoint)
              (assoc-in [:anchors end] (:anchor contact))))))))

(defn- reclip-end [before after arrow end anchor]
  (let [endpoint (arrow end)
        old (attached-contact before endpoint anchor)
        current (attached-contact after endpoint anchor)]
    (when (and old current)
      (let [offset (v/displacement (:point old) endpoint)
            direction (if (> (v/len-squared offset) 1e-12) offset (inward-tangent (arrows/path arrow) end))
            old-end (clear-end before old direction (drawing/style before arrow))
            new-end (clear-end after current direction (drawing/style after arrow))]
        ;; Compare required clearances in local coordinates so a rigid move leaves the gap alone.
        (when (or (and (:pair-id anchor) (not= (:point old) (:point current)))
                  (> (v/distance-squared (v/displacement (:point old) old-end)
                                         (v/displacement (:point current) new-end)) 1e-12))
          new-end)))))

(defn reflow-edited-ink [before after]
  (if (every? #(identical? (before %) (after %)) [:nodes :bonds :style])
    after
    (reduce-kv
     (fn [result id {:keys [anchors from to] :as arrow}]
       (if (and (seq anchors) (= arrow (get-in after [:objects id])))
         (let [start (or (when-let [anchor (:from anchors)] (reclip-end before after arrow :from anchor)) from)
               end (or (when-let [anchor (:to anchors)] (reclip-end before after arrow :to anchor)) to)]
           (if (and (not= [from to] [start end])
                    (clear-span? from to start end (:line-width (drawing/style after arrow))))
             (assoc-in result [:objects id] (m/fit-arrow-ends arrow [start end]))
             result))
         result))
     after (:objects before))))
