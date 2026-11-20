(ns molsketch-cljs.formats.cdx-alternatives
  (:require [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml-schema :as schema]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn read-definitions [tree document]
  (let [groups (into (sorted-map) (keep #(when (= 0x800a (:tag %)) [(:id %) {:items #{} :queries #{}}]))
                     (source/objects tree))]
    (if (empty? groups)
      document
      (let [definitions (reduce (fn [definitions [kind id :as item]]
                                  (let [path (:cdx-path (get-in document item))
                                        ancestors (take-while seq (iterate #(subvec % 0 (- (count %) 2)) path))
                                        owner (some #(let [object (get-in tree %)]
                                                       (when (= 0x800a (:tag object)) (:id object))) ancestors)
                                        props (when (= kind :nodes) (:properties (get-in tree path)))
                                        link (when (and (= 9 (cdx/integer (get props 0x400 []) false)) (get props 0x434))
                                               (cdx/integer (get props 0x434) false))]
                                    (cond-> definitions
                                      owner (update-in [owner :items] conj item)
                                      (groups link) (update-in [link :queries] conj id))))
                                groups (m/all-items document))
            visible (filterv (comp seq :items) (vals definitions))]
        (cond-> document (seq visible) (assoc :alternative-definitions visible))))))

(defn project-legacy-properties [object]
  ;; Older editable SVGs and drawings kept these XML attributes only as text.
  (let [tags (case (:tag object) 0x800a [0xb00 0xb01 0xb02] 0x8004 [0x44b] nil)
        attrs (get-in object [:xml :attrs])
        properties (into {} (keep (fn [tag]
                                    (let [[_ name :as entry] (schema/by-tag tag)]
                                      (when-let [value (and (not (contains? (:properties object) tag)) (get attrs name))]
                                        (try [tag (schema/encode entry value)]
                                             (catch :default _ nil)))))) tags)]
    (cond-> object
      (seq properties) (-> (update :properties merge properties)
                           (update-in [:xml :properties] merge properties))
      (seq (:children object)) (update :children #(mapv project-legacy-properties %)))))

(defn move-frames [tree baseline document]
  (letfn [(offset [group]
            (let [offsets (keep (fn [object]
                                  (let [path [(source/visible-kind object) (:id object) :pos]
                                        before (get-in baseline path) after (get-in document path)]
                                    (when (and before after) (v/displacement before after))))
                                (rest (source/objects group)))
                  first-offset (first offsets)]
              (when (and first-offset (not= [0 0] first-offset)
                         (every? #(< (v/distance first-offset %) 1e-8) offsets))
                first-offset)))
          (move [object]
            (let [delta (when (= 0x800a (:tag object)) (offset object))]
              (cond-> object
                (seq (:children object)) (update :children #(mapv move %))
                delta (update :properties (fn [properties]
                                            (reduce (fn [props tag]
                                                      (if (contains? props tag) (update props tag #(source/translate tag % delta)) props))
                                                    properties [0x204 0xb00 0xb01]))))))]
    (if (seq (:alternative-definitions document)) (move tree) tree)))
