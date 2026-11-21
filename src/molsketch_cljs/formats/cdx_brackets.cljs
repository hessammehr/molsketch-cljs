(ns molsketch-cljs.formats.cdx-brackets
  (:require [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.util :as v]))

(def ^:private tag-prefix "/molsketch/bracket-lip/")
(def ^:private tag-prefix-bytes (text/utf8 tag-prefix))

(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [data] (= tag-prefix-bytes (vec (take (count tag-prefix-bytes) data))))

(defn- lip-tag? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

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
