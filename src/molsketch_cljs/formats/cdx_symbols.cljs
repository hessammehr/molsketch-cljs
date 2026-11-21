(ns molsketch-cljs.formats.cdx-symbols
  (:require [molsketch-cljs.drawing :as drawing]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(def types {0 :lone-pair 1 :electron 4 :circle-plus 5 :circle-minus 8 :plus 9 :minus})
(def codes (into {} (map (fn [[code symbol]] [symbol code])) types))

(def overall-charge-name "/molsketch/overall-charge")
(def overall-charge-bytes (text/utf8 overall-charge-name))

(defn overall-charge? [object]
  (some #(and (= 0x8011 (:tag %))
              (#{overall-charge-bytes (into [0 0] overall-charge-bytes)} (get-in % [:properties 0x8])))
        (:children object)))

(def overall-charge-tag
  {:tag 0x8011 :id 0 :properties {0x8 overall-charge-bytes 0xd00 [3 0] 0xd04 [1]}
   :children []})

(def ^:private electron-character #"[•·]")

(defn- explicit-doublet [node]
  (if (and (= 2 (:radical node)) (not (symbols/electron? node)) (atoms/simple-label? node)
           (not (:abbreviation node)))
    (let [label (:label node)
          runs (:label-runs node)
          clear-dot #(str/replace % electron-character "")]
      (cond-> (symbols/with-electron node)
        (and label (re-find electron-character label)) (assoc :label (clear-dot label))
        (some #(re-find electron-character (:text %)) runs)
        (-> (assoc :label-runs (into [] (comp (map #(update % :text clear-dot)) (remove #(empty? (:text %)))) runs))
            (dissoc :label-box))))
    node))

(defn project-doublets [document]
  (update document :nodes update-vals explicit-doublet))

(defn- property [{:keys [properties]} tag]
  (cdx/integer (get properties tag [0]) false))

(defn- graphic-type [{:keys [tag] :as object}]
  (when (and (= tag 0x8007) (= 7 (property object 0xa00)) (pos? (get-in object [:properties 0x11 0] 1)))
    (types (property object 0xa07))))

(defn- node-position [object]
  (some-> (get-in object [:properties 0x200]) cdx/read-point))

(defn- representation [object tag]
  (some (fn [entry]
          (when (= tag (cdx/integer (vec (drop 4 entry)) false))
            (cdx/integer (vec (take 4 entry)) false)))
        (partition 6 (get-in object [:properties 0xe]))))

(defn- closest-atom [nodes point]
  (first (sort-by (fn [id] [(v/distance-squared point (nodes id)) id]) (keys nodes))))

(defn attachments [tree]
  (let [nodes (into {} (keep (fn [{:keys [id tag] :as object}]
                              (when (= tag 0x8004) (when-let [pos (node-position object)] [id pos]))))
                    (source/objects tree))]
    (letfn [(visit [{:keys [id tag children] :as object} fragment out]
              (let [fragment (if (= tag 0x8003)
                               (select-keys nodes (map :id (filter #(= 0x8004 (:tag %)) children))) fragment)
                    symbol (graphic-type object)
                    box (get-in object [:properties 0x204])
                    [a b] (when (and symbol (= 16 (count box)))
                            (mapv #(cdx/read-point (vec %)) (partition 8 box)))
                    pos (when a (v/scale (v/translate a b) 0.5))
                    displacement (when a (v/displacement a b))
                    pair? (= :lone-pair symbol)
                    span (mapv abs displacement)
                    target (when (and pos (if pair? (> (v/len displacement) 1e-8) (every? pos? span)))
                             (case symbol
                               :lone-pair (or (representation object 0x422) (closest-atom fragment pos))
                               :electron (representation object 0x422)
                               (representation object 0x421)))
                    mark (when-let [anchor (nodes target)]
                           (assoc {:symbol symbol :offset (v/displacement anchor pos)}
                                  (if pair? :separation :span) (if pair? displacement span)))]
                (reduce (fn [out child] (visit child fragment out))
                        (cond-> out mark (assoc id {:atom target :mark mark :object object})) children)))]
      (visit tree nil {}))))

(defn groups [attachments read-style]
  (reduce (fn [out {:keys [atom mark object]}]
            (let [style (read-style object)
                  mark (cond-> mark
                         (and (= :lone-pair (:symbol mark)) (pos? (:id object))) (assoc :pair-id (:id object)))]
              (update out atom (fnil conj []) (cond-> mark (seq style) (assoc :style style)))))
          {} (map val (sort-by key attachments))))

(defn- graphic [document colour-id id atom {:keys [symbol pair-id] :as mark}]
  (let [style (drawing/style document mark)
        property (if (#{:lone-pair :electron} symbol) 0x422 0x421)
        ;; Native lone-pair graphics store the two dot centres in this field.
        points (if (= :lone-pair symbol) (symbols/dot-centres mark) (symbols/bounds mark))]
    (cond-> {:tag 0x8007 :id id :children []
             :properties {0xa00 [7 0] 0xa07 (cdx/bytes (codes symbol) 2)
                          0x204 (into [] (mapcat cdx/point) points)
                          0x807 (cdx/coordinate (:line-width style))
                          0x301 (cdx/bytes (colour-id (:color style)) 2)
                          0xe (into (cdx/bytes atom 4) (cdx/bytes property 2))}}
      (and (= :lone-pair symbol) pair-id) (assoc :pair-site [:pairs atom pair-id]))))

(defn write-marks [tree document existing colour-id]
  (let [marked (into #{} (keep (fn [[id node]] (when (seq (:chemical-symbols node)) id))) (:nodes document))
        serial (volatile! (source/maximum-id tree))]
    (if (and (empty? marked) (empty? existing)) tree
      (letfn [(visit [object]
                (let [children (remove #(existing (:id %)) (:children object))
                      annotations (for [{:keys [tag id]} children :when (and (= tag 0x8004) (marked id))
                                        mark (drawing/atom-symbols document id)]
                                    (graphic document colour-id (vswap! serial inc) id mark))]
                  (if (or (seq (:children object)) (seq annotations))
                    (assoc object :children (into (mapv visit children) annotations))
                    object)))]
        (visit tree)))))
