(ns molsketch-cljs.formats.cdx-double-position
  (:require [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]))

(def ^:private marker-names
  {-1 "/molsketch/automatic-double/1/-1" 1 "/molsketch/automatic-double/1/1"})

(def ^:private marker-sides
  (into {} (map (fn [[side name]] [(text/utf8 name) side])) marker-names))

(defn tag-name? [name] (some #{name} (vals marker-names)))
(defn tag-bytes? [data] (contains? marker-sides data))

(defn read-side [object]
  (when-let [raw (get-in object [:properties 0x603])]
    (get {0 0 1 -1 2 1} (bit-and 255 (cdx/integer raw false)) 0)))

(def explicit-position
  (update-vals {0 256 1 258 -1 257} #(cdx/bytes % 2)))

(defn- marker-side [object]
  (when (= 0x8011 (:tag object)) (marker-sides (get-in object [:properties 0x8]))))

(defn- marker [side]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (marker-names side)) 0xd00 [3 0] 0xd04 [1]}})

(defn restore [tree document]
  (reduce-kv
   (fn [result id {:keys [cdx-path double-side] :as bond}]
     (if (and (m/positionable-double? bond) (#{-1 1} double-side))
       (let [[expected & others] (keep marker-side (:children (get-in tree cdx-path)))]
         ;; Keep a position edited in ChemDraw and preserve the ink if the neighbourhood changed.
         (if (and (= expected double-side) (empty? others)
                  (= expected (drawing/automatic-double-side document bond)))
           (update-in result [:bonds id] dissoc :double-side)
           result))
       result))
   document (:bonds document)))

(defn- project-bond [document {:keys [double-side] :as bond} object]
  (let [marked? (some marker-side (:children object))
        object (cond-> object marked? (update :children #(filterv (complement marker-side) %)))
        {:keys [side write-side?]} (when (and (nil? double-side) (m/positionable-double? bond))
                                    (drawing/automatic-double-placement document bond))]
    (cond
      write-side? (-> object (assoc-in [:properties 0x603] (explicit-position side))
                      (update :children conj (marker side)))
      ;; A compacted source can still carry the property written for the previous layout.
      (and (nil? double-side) (or marked? (= (explicit-position 0) (get-in object [:properties 0x603]))))
      (update object :properties dissoc 0x603)
      :else object)))

(defn project [tree document]
  (letfn [(visit [{:keys [tag id children] :as object}]
            (if-let [bond (when (= tag 0x8005) (get-in document [:bonds id]))]
              (project-bond document bond object)
              (cond-> object (seq children) (update :children #(mapv visit %)))))]
    (visit tree)))
