(ns molsketch-cljs.formats.cdx-coordinate-width
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]))

(def ^:private prefix "/molsketch/coordinate-width/1/")
(def ^:private prefix-bytes (text/utf8 prefix))
(def ^:private line-width-tag 0x807)

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [data] (= prefix-bytes (vec (take (count prefix-bytes) data))))

(defn- marker? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- dative? [object]
  (and (= 0x8005 (:tag object)) (= [0 16] (get-in object [:properties 0x600]))))

(defn- original-width [object]
  (when (dative? object)
    (let [[tag & others] (filter marker? (:children object))]
      (when (and tag (empty? others))
        (let [data (get-in tag [:properties 0x8])
              [_ wire authored] (when (<= (count data) (+ (count prefix-bytes) 22))
                                  (re-matches #"([1-9][0-9]{0,6})/(-|[1-9][0-9]{0,9})"
                                              (apply str (map char (drop (count prefix-bytes) data)))))
              width (when (and authored (not= "-" authored)) (js/Number authored))]
          ;; A different width set in ChemDraw takes precedence.
          (when (and wire (or (nil? width) (<= width 2147483647))
                     (= (cdx/coordinate (/ (js/Number wire) 100))
                        (get-in object [:properties line-width-tag])))
            {:width width}))))))

(defn restore [object style]
  (if-let [{:keys [width]} (original-width object)]
    (cond-> (dissoc style :line-width)
      width (assoc :line-width (cdx/read-coordinate (cdx/bytes width 4))))
    style))

(defn detach [object]
  (if (some marker? (:children object))
    (let [original (original-width object)]
      (cond-> (update object :children #(filterv (complement marker?) %))
        original (update :properties (fn [properties]
                                       (if-let [width (:width original)]
                                         (assoc properties line-width-tag (cdx/bytes width 4))
                                         (dissoc properties line-width-tag))))))
    object))

(defn- marker [wire authored]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str prefix wire "/" (if authored (cdx/integer (cdx/coordinate authored) true) "-")))
                0xd00 [3 0] 0xd04 [1]}})

(defn- authored-change? [document id bond]
  (let [baseline (get-in document [:cdx-source :baseline])
        before (get-in baseline [:bonds id])]
    (or (nil? (:cdx-path bond))
        (and before
             (or (not= bond before) (not= (:style document) (:style baseline))
                 (some #(not= (get-in document [:nodes %]) (get-in baseline [:nodes %])) (m/ends bond)))))))

(defn- paint-width [document id]
  (some (fn [[tag attrs]] (when (= :line tag) (:stroke-width attrs)))
        (drawing/bond-primitives (drawing/bond document id))))

(defn projected? [tree]
  (some original-width (tree-seq #(seq (:children %)) :children tree)))

(defn project [tree document]
  (let [bonds (:bonds document)]
    (if-not (some m/dative-bond? (vals bonds)) tree
      (letfn [(visit [{:keys [id children] :as object}]
                (if-let [bond (when (dative? object) (bonds id))]
                  (if (authored-change? document id bond)
                    (let [nominal (:line-width (drawing/style document bond))
                          fitted (paint-width document id)
                          object (detach object)]
                      (if (and fitted (< fitted (- nominal 0.005)))
                        (let [wire (max 1 (js/Math.floor (* 100 fitted)))]
                          (-> object
                              (assoc-in [:properties line-width-tag] (cdx/coordinate (/ wire 100)))
                              (update :children conj (marker wire (get-in bond [:style :line-width])))))
                        object))
                    object)
                  (cond-> object (seq children) (update :children #(mapv visit %)))))]
        (let [result (visit tree)]
          (if (= result tree) tree result))))))
