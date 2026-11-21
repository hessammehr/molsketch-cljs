(ns molsketch-cljs.formats.cdx-artwork-layers
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx-text :as text]))

(def ^:private prefix "/molsketch/artwork-layer/")
(def ^:private prefix-bytes (text/utf8 prefix))

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [bytes] (= prefix-bytes (vec (take (count prefix-bytes) bytes))))

(defn- layer-tag? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn read-layer [object]
  (some (fn [tag]
          (when (layer-tag? tag)
            (let [suffix (apply str (map char (drop (count prefix-bytes) (get-in tag [:properties 0x8]))))
                  layer (when (re-matches #"-?[1-9][0-9]*" suffix) (js/Number suffix))]
              (when (js/Number.isSafeInteger layer) layer))))
        (:children object)))

(defn write-layer [object layer]
  (if (or (some? layer) (some layer-tag? (:children object)))
    (update object :children
            (fn [children]
              (cond-> (filterv (complement layer-tag?) children)
                (some? layer)
                (conj {:tag 0x8011 :id 0 :children []
                       :properties {0x8 (text/utf8 (str prefix layer)) 0xd00 [3 0] 0xd04 [1]}}))))
    object))
