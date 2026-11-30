(ns molsketch-cljs.cip
  "Derive visible stereochemical descriptors from the connected chemical graph."
  (:require [clojure.set :as set]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.util :as v]))

(def atom-values #{"R" "S" "r" "s"})
(def bond-values #{"E" "Z"})

(defonce ^:private markers (js/WeakMap.))

(defn marked-items [document]
  (when document
    (or (.get markers document)
        (let [items (vec (for [kind [:nodes :bonds] [id item] (kind document) :when (:cip-label item)]
                           [kind id]))]
          (.set markers document items)
          items))))

(defn selection-items [document selection centres bonds]
  (let [labelled? #(get-in document (conj % :cip-label))
        potential-alkene? (fn [bond]
                            (when (and (m/positionable-double? bond) (not (:query-order bond)))
                              (let [[a b :as ends] (m/ends bond)]
                                (when (every? #(next (m/incident-bonds document %)) ends)
                                  ;; RDKit assigns double-bond descriptors starting at eight-membered rings.
                                  (let [ring (m/ring-path document a b)]
                                    (or (nil? ring) (<= 8 (count ring))))))))]
    (into (set (map #(vector :nodes %) centres))
          (concat (filter labelled? selection)
                  (keep (fn [id]
                          (let [item [:bonds id]]
                            (when (or (labelled? item) (potential-alkene? (get-in document item))) item)))
                        bonds)))))

(defn origin [document [kind id]]
  (if (= :nodes kind) (get-in document [:nodes id :pos])
    (let [[a b] (m/ends (get-in document [:bonds id]))]
      (v/scale (v/translate (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos])) 0.5))))

(defn- stereo-tags [graph ^js molecule]
  (let [{:keys [CIP_atoms CIP_bonds]} (js->clj (js/JSON.parse (.get_stereo_tags molecule)) :keywordize-keys true)
        ids (vec (sort (keys (:nodes graph))))
        bonds (into {} (map (fn [[id bond]] [(:nodes bond) id])) (:bonds graph))
        descriptor #(when (string? %) (second (re-matches #"\(([RSrsEZ])\)" %)))]
    (into {}
          (concat
           (for [[index label] CIP_atoms
                 :let [value (descriptor label)] :when (atom-values value)]
             [[:nodes (ids index)] value])
           (for [[a b label] CIP_bonds
                 :let [value (descriptor label) id (bonds #{(ids a) (ids b)})]
                 :when (and id (bond-values value))]
             [[:bonds id] value])))))

(defn- component-labels [toolkit document members]
  (let [ids (fn [kind] (keep #(when (= kind (first %)) (second %)) members))
        graph (abbreviations/expand-all
               (assoc m/blank :nodes (select-keys (:nodes document) (ids :nodes))
                      :bonds (select-keys (:bonds document) (ids :bonds))
                      :mol-scale (:mol-scale document 20) :style (:style document)))]
    (when (every? (fn [node] (and (atoms/simple-label? node) (not (m/attachment-point? node))
                                 (not= :* (:elem node)))) (vals (:nodes graph)))
      (rdkit/use-molecule toolkit (molfile/write-v3000 graph) #(stereo-tags graph %)))))

(defn assignments [toolkit document items]
  (let [points (m/selection-nodes document items)
        items (set items)]
    (when (seq points)
      (reduce (fn [result component]
                (if (some points component)
                  (let [members (m/molecular-items document component)
                        unsupported? (some (fn [{:keys [kind chemical? items]}]
                                             (and (or (= :unsupported-chemistry kind) chemical?)
                                                  (or (empty? items) (some members items))))
                                           (:warnings document))]
                    (if unsupported? result
                      (try (into result (select-keys (component-labels toolkit document members)
                                                     (set/intersection members items)))
                           (catch :default _ result))))
                  result))
              {} (m/components document)))))

(defonce ^:private computed (js/WeakMap.))

(defn descriptors [document]
  (when-let [items (seq (marked-items document))]
    (if-let [toolkit (rdkit/loaded)]
      (or (.get computed document)
          (let [values (assignments toolkit document items)]
            (.set computed document values)
            values))
      (into {} (keep (fn [item] (when-let [value (:value (get-in document (conj item :cip-label)))]
                                  [item value]))) items))))

(defn cache-values [document]
  (if (rdkit/loaded)
    (let [values (descriptors document)]
      (reduce (fn [doc item]
                (update-in doc (conj item :cip-label)
                           #(if-let [value (get values item)] (assoc % :value value) (dissoc % :value))))
              document (marked-items document)))
    document))

(defn discard-cold-values [before document]
  (if (and (nil? (rdkit/loaded)) (seq (marked-items before))
           (or (not (identical? (:nodes before) (:nodes document)))
               (not (identical? (:bonds before) (:bonds document)))))
    (reduce #(update-in %1 (conj %2 :cip-label) dissoc :value) document (marked-items document))
    document))

(defn set-visibility [document items show?]
  (let [items (filter (fn [[kind]] (#{:nodes :bonds} kind)) items)]
    (if show?
      (-> (rdkit/ready!)
          (.then (fn [toolkit]
                   (let [values (assignments toolkit document items)]
                     (when-not (seq values)
                       (throw (ex-info "No assigned stereochemical descriptors in the selection" {})))
                     (reduce-kv (fn [doc item value]
                                  (assoc-in doc (conj item :cip-label :value) value))
                                document values)))))
      (js/Promise.resolve (reduce #(update-in %1 %2 dissoc :cip-label) document items)))))
