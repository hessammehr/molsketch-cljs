(ns molsketch-cljs.formats.cdx-brackets
  (:require [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.util :as v]))

(def ^:private tag-prefix "/molsketch/bracket-lip/")
(def ^:private tag-prefix-bytes (text/utf8 tag-prefix))

(def ^:private annotation-prefix "/molsketch/bracket-annotation/")
(def ^:private annotation-prefix-bytes (text/utf8 annotation-prefix))

(defn tag-name? [name] (some #(str/starts-with? name %) [tag-prefix annotation-prefix]))

(defn- starts-with-bytes? [data prefix]
  (= prefix (vec (take (count prefix) data))))

(defn tag-bytes? [data]
  (some #(starts-with-bytes? data %) [tag-prefix-bytes annotation-prefix-bytes]))

(defn- lip-tag? [object]
  (and (= 0x8011 (:tag object)) (starts-with-bytes? (get-in object [:properties 0x8]) tag-prefix-bytes)))

(defn default-lip [shape axis]
  (v/scale (arrows/normal axis) (if (= shape :square) (/ 1 12) (/ 1 6))))

(defn- tag-offsets [tag]
  (when (lip-tag? tag)
    (let [token (apply str (map char (drop (count tag-prefix-bytes) (get-in tag [:properties 0x8]))))
          [_ id across along] (re-matches #"([1-9][0-9]{0,9})/([^/]+)/([^/]+)" token)
          [id a b] (mapv js/Number [id across along])]
      (when (and (pos? id) (js/Number.isFinite a) (js/Number.isFinite b) (pos? a))
        [id [a b]]))))

(defn read-lips [tree]
  (into {} (mapcat (fn [{:keys [tag children]}]
                     (when (#{0x8001 0x8002} tag)
                       (let [brackets (into #{} (comp (filter source/bracket-graphic?) (map :id)) children)]
                         (for [[id entries] (group-by first (keep tag-offsets children))
                               :when (and (brackets id) (= 1 (count entries)))]
                           (first entries))))))
        (source/objects tree)))

(defn read-lip [offsets shape axis]
  (if-let [[across along] offsets]
    (v/translate (v/scale (arrows/normal axis) across) (v/scale axis along))
    (default-lip shape axis)))

(defn- lip-offsets [{:keys [from to lip bracket-type bracket-members kind]}]
  (when (and (= kind :bracket) (empty? bracket-members))
    (let [axis (v/displacement from to)
          normal (arrows/normal axis)
          size (v/len-squared axis)
          inward (v/inner-product normal lip)
          direction (if (neg? inward) -1 1)]
      ;; Bracket endpoints are written in the direction that faces the lip.
      ;; Coefficients in that basis follow a native rotation or uniform scale.
      (when (and (> size 1e-12) (not (zero? inward))
                 (> (v/distance lip (v/scale (default-lip bracket-type axis) direction)) 1e-4))
        [(/ (abs inward) size) (/ (* direction (v/inner-product axis lip)) size)]))))

(defn custom-lip? [mark] (boolean (lip-offsets mark)))

(defn- lip-tag [id [across along]]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str tag-prefix id "/" across "/" along)) 0xd00 [3 0] 0xd04 [1]}})

(defn write-lips [tree document]
  ;; ChemDraw 18 interprets tags inside a bracket as visible repeat labels.
  (let [marks (:objects document)]
    (letfn [(visit [{:keys [tag children] :as object}]
              (if (seq children)
                (let [children (into [] (comp (remove lip-tag?) (map visit)) children)]
                  (assoc object :children
                         (if (#{0x8001 0x8002} tag)
                           (into children (keep (fn [{:keys [id] :as child}]
                                                  (when (source/bracket-graphic? child)
                                                    (when-let [offsets (lip-offsets (marks id))]
                                                      (lip-tag id offsets))))) children)
                           children)))
                object))]
      (visit tree))))

(defn- annotation-link [caption]
  (when (= 0x8006 (:tag caption))
    (some (fn [tag]
            (let [data (get-in tag [:properties 0x8])
                  data (if (= [0 0] (vec (take 2 data))) (drop 2 data) data)]
              (when (and (= 0x8011 (:tag tag)) (starts-with-bytes? data annotation-prefix-bytes))
                (let [token (apply str (map char (drop (count annotation-prefix-bytes) data)))
                      [_ id charge dagger] (re-matches #"([1-9][0-9]{0,9})/(-?[0-9]{1,3})/([01])" token)]
                  (when id
                    (let [charge (js/Number charge)]
                      [(js/Number id) (cond-> {}
                                        (not (zero? charge)) (assoc :bracket-charge charge)
                                        (= "1" dagger) (assoc :transition-state? true))]))))))
          (:children caption))))

(defn annotation-tag [id {:keys [bracket-charge transition-state?]}]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str annotation-prefix id "/" (or bracket-charge 0) "/" (if transition-state? 1 0)))
                0xd00 [3 0] 0xd04 [1]}})

(defn read-annotations [tree read-text]
  (let [objects (source/objects tree)
        brackets (into #{} (comp (filter source/bracket-graphic?) (map :id)) objects)
        links (for [caption objects
                    :let [[id properties] (annotation-link caption)
                          point (get-in caption [:properties 0x200])]
                    :when (and (brackets id) (seq properties)
                               (= (brackets/annotation-text properties) (read-text caption)))]
                {:bracket id :caption (:id caption) :properties properties
                 :position (when (= 8 (count point)) (cdx/read-point point))})]
    (into {} (keep (fn [[id [link & more]]] (when (empty? more) [id link])))
          (group-by :bracket links))))

(defn write-annotations [tree document make-caption]
  (let [known (:objects document)
        remove-caption? #(and (not (known (:id %))) (annotation-link %))
        serial (volatile! (max (:last-id document 0) (source/maximum-id tree)))]
    (letfn [(visit [object]
              (cond-> object
                (seq (:children object))
                (update :children
                        #(into [] (comp (remove remove-caption?)
                                        (mapcat (fn [child]
                                                  (let [object (visit child)
                                                        id (:id child)
                                                        mark (known id)]
                                                    (if (and (source/bracket-graphic? child)
                                                             (or (:bracket-charge mark) (:transition-state? mark)))
                                                      [object (make-caption (vswap! serial inc) id mark)]
                                                      [object]))))) %))))]
      (visit tree))))
