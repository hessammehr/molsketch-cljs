(ns molsketch-cljs.reaction-geometry
  "Place reaction arrows and keep their linked conditions in place during edits."
  (:require [clojure.set :as set]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn participant [document item]
  (when-let [atom (first (m/selection-nodes document [item]))]
    (m/component document atom)))

(defn participant-boxes [document]
  (into {} (map (fn [atoms] [atoms (drawing/bounds document atoms [])])) (m/components document)))

(defn arrow-between [document boxes source product {:keys [from to] :as arrow}]
  (let [unit (get-in document [:style :bond-length])
        gap (* 0.5 unit)
        padded (fn [[l t r b] margin] (v/segment-box [[l t] [r b]] margin))
        source-box (boxes source) product-box (boxes product)
        start (or (second (v/segment-box-interval from to (padded source-box gap))) 0)
        end (or (first (v/segment-box-interval from to (padded product-box gap))) 1)
        tail (curves/interpolate from to start) head (curves/interpolate from to end)
        error (cond (< (* (- end start) (v/distance from to)) unit)
                    "Leave more space between the molecules"
                    (some (fn [[atoms box]]
                            (and (not (#{source product} atoms))
                                 (v/segment-intersects-box? tail head (padded box (/ gap 2))))) boxes)
                    "Another molecule is between the arrow ends")]
    {:boxes [source-box product-box] :source source :product product :error error
     :arrow (when-not error (assoc arrow :from tail :to head))}))

(defn- claims [step]
  (let [atoms (concat (mapcat identity (mapcat step m/reaction-molecule-roles))
                      (mapcat :atoms (mapcat step m/reaction-condition-roles)))]
    (concat (map #(vector :nodes %) atoms)
            (map #(vector :objects %) (m/step-objects step)))))

(defn- condition-items [document uses {:keys [atoms object]}]
  (let [items (cond
                (and (seq atoms) (every? (:nodes document) atoms)
                     (= (set atoms) (m/component document (first atoms))))
                (m/molecular-items document (set atoms))

                (and (#{:text :plus} (get-in document [:objects object :kind]))
                     (get-in document [:objects object :pos]))
                #{[:objects object]})]
    (when (every? #(or (= :bonds (first %)) (= 1 (uses %))) items)
      items)))

(defn- condition-rows [document arrow-ids]
  (when (seq arrow-ids)
    (let [steps (mapcat val (:schemes document))
          moving (filter #(and (seq (:arrows %)) (every? arrow-ids (:arrows %))) steps)
          uses (frequencies (mapcat claims steps))]
      (for [step moving
            role m/reaction-condition-roles
            :let [entries (keep (partial condition-items document uses) (get step role))
                  allowed (into #{} cat entries)
                  items (into #{} cat (filter #(set/subset? (m/expand-selection document %) allowed) entries))]
            :when (seq items)]
        items))))

(defn with-conditions [document selection]
  (let [arrows (into #{} (keep (fn [[kind id]]
                                (when (and (= :objects kind) (= :arrow (get-in document [kind id :kind]))) id))) selection)]
    (into selection cat (condition-rows document arrows))))

(defn- arrow-frame [document {:keys [from to] :as arrow}]
  (let [chord (v/displacement from to)
        length (v/len chord)]
    (when (> length 1e-8)
      (let [axis (v/scale chord (/ 1 length))
            normal (arrows/normal axis)
            local (fn [p] (let [offset (v/displacement from p)]
                            [(v/inner-product axis offset) (v/inner-product normal offset)]))
            style (drawing/style document arrow)
            heights (map second (arrows/bounds-points (m/transform-object arrow local) style))
            width (if (= :bold (:line-type arrow)) (:bold-width style) (:line-width style))]
        {:origin from :length length :axis axis :normal normal
         :extent [(- (reduce min 0 heights) (/ width 2)) (+ (reduce max 0 heights) (/ width 2))]}))))

(defn- row-clearance [{:keys [normal extent]} half-size side]
  (+ (if (neg? side) (- (first extent)) (second extent))
     (v/inner-product (mapv abs normal) half-size)))

(defn- row-offset [before after [l t r b :as box]]
  (let [center (arrange/center box)
        half-size [(/ (- r l) 2) (/ (- b t) 2)]
        offset (v/displacement (:origin before) center)
        fraction (/ (v/inner-product (:axis before) offset) (:length before))
        height (v/inner-product (:normal before) offset)
        side (if (neg? height) -1 1)
        gap (- (abs height) (row-clearance before half-size side))
        along (v/scale (:axis after) (* fraction (:length after)))
        across (v/scale (:normal after) (* side (+ gap (row-clearance after half-size side))))]
    (v/displacement center (v/translate (:origin after) (v/translate along across)))))

(defn set-arrow-handle [document id handle point follow?]
  (let [arrow (get-in document [:objects id])
        updated (arrows/set-handle arrow handle point)
        changed (assoc-in document [:objects id] updated)
        rows (when (and follow? (not= arrow updated)) (seq (condition-rows document #{id})))]
    (if-let [[before after] (when rows (let [before (arrow-frame document arrow)
                                            after (arrow-frame document updated)]
                                        (when (and before after) [before after])))]
      (reduce (fn [drawing items]
                (let [offset (row-offset before after (arrange/bounds document items))]
                  (m/transform-selection drawing items #(v/translate % offset))))
              changed rows)
      changed)))
