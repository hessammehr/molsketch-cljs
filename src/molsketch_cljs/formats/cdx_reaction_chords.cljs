(ns molsketch-cljs.formats.cdx-reaction-chords
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]))

(def tag-prefix "/molsketch/reaction-chord/1/")
(def ^:private prefix-bytes (text/utf8 tag-prefix))
(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [data] (= prefix-bytes (vec (take (count prefix-bytes) data))))

(defn- chord-tag? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- marker [object]
  (some (fn [tag]
          (let [data (get-in tag [:properties 0x8])
                suffix (apply str (map char (drop (count prefix-bytes) data)))]
            (when (re-matches #"[1-9][0-9]{0,9}" suffix) suffix)))
        (filter chord-tag? (:children object))))

(defn hidden? [object]
  (and (#{0x8007 0x8021 0x8027} (:tag object))
       (= [0] (get-in object [:properties 0x11]))
       (marker object)))

(defn- owner? [object]
  (and (#{0x8021 0x8027} (:tag object)) (not (hidden? object)) (marker object)))

(defn compatibility-target [object]
  (when (source/superseded-graphic? object)
    (cdx/integer (or (get-in object [:properties 0x13]) (get-in object [:properties 0x12])) false)))

(defn wrap [arrow group-id chord graphics]
  (let [tag {:tag 0x8011 :id 0 :children []
             :properties {0x8 (text/utf8 (str tag-prefix (:id arrow))) 0xd00 [3 0] 0xd04 [1]}}
        chord (-> chord (assoc-in [:properties 0x11] [0]) (update :children conj tag))
        arrow-child (-> arrow (dissoc :xml-index) (update :children conj tag))]
    ;; ChemDraw uses a straight arrow to separate the participants of successive steps.
    ;; Old graphics must be siblings of their modern replacement. ChemDraw
    ;; otherwise renders the old arc with its own shaft and head.
    (cond-> {:tag 0x8002 :id group-id :properties (select-keys (:properties arrow) [0xa])
             :children (into (mapv #(dissoc % :xml-index) graphics) [arrow-child chord tag])}
      (some? (:xml-index arrow)) (assoc :xml-index (:xml-index arrow)))))

(defn- compatibility-graphic? [object id]
  (= id (compatibility-target object)))

(defn- unwrap-tree [tree]
  (let [aliases (volatile! {})]
    (letfn [(children [object owners]
              (mapv #(visit % owners) (:children object)))
            (visit [object owners]
              (cond
                (= 0x8001 (:tag object))
                (let [by-marker (group-by marker (filter owner? (source/objects object)))]
                  (assoc object :children (into [] (keep identity) (children object by-marker))))

                (hidden? object)
                (let [[owner & others] (owners (marker object))]
                  ;; A native Delete can leave the hidden chord behind after removing its curve.
                  (if (seq others) object
                    (do (vswap! aliases assoc (:id object) (:id owner)) nil)))

                :else
                (let [mark (marker object)
                      wrapper? (and mark (= 0x8002 (:tag object)))
                      members (:children object)
                      [owner & other] (when wrapper? (filter #(and (owner? %) (= mark (marker %))) members))
                      local-owner (when (empty? other) owner)
                      owners (cond-> owners local-owner (assoc mark [local-owner]))
                      processed (when (seq members) (into [] (keep identity) (children object owners)))
                      stripped (when processed (filterv (complement chord-tag?) processed))]
                  (cond
                    (and wrapper? (empty? stripped))
                    (do (vswap! aliases assoc (:id object) nil) nil)

                    (and local-owner (every? #(or (= (:id owner) (:id %))
                                                  (compatibility-graphic? % (:id owner))) stripped))
                    (let [id (:id owner)
                          visible (first (filter #(= id (:id %)) stripped))]
                      (vswap! aliases into (map #(vector (:id %) id) (cons object (remove #(= id (:id %)) stripped))))
                      (cond-> (dissoc visible :xml-index)
                        (some? (:xml-index object)) (assoc :xml-index (:xml-index object))
                        (get-in object [:properties 0xa]) (assoc-in [:properties 0xa] (get-in object [:properties 0xa]))))

                    (= members stripped) object
                    :else (assoc object :children stripped)))))]
      (let [restored (visit tree {})]
        {:tree (cond-> restored (not= tree restored) (dissoc :xml-original))
         :aliases @aliases}))))

(defn restore [tree]
  (if (some chord-tag? (source/objects tree)) (unwrap-tree tree) {:tree tree}))
