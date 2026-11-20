(ns molsketch-cljs.formats.cdx-bond-display
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]))

(def ^:private prefix "/molsketch/dashed-double/")
(def ^:private prefix-bytes (text/utf8 prefix))
(def ^:private display-fields [0x601 0x602])

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [data] (= prefix-bytes (vec (take (count prefix-bytes) data))))

(defn- marker? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- displays [object]
  (mapv #(when-let [data (get-in object [:properties %])] (cdx/integer data false)) display-fields))

(defn- double-bond? [object]
  (and (= 0x8005 (:tag object)) (= 2 (cdx/integer (get-in object [:properties 0x600]) false))))

(defn- solidify [styles] (mapv #(if (= 1 %) 0 %) styles))

(defn- set-displays [object styles]
  (update object :properties
          (fn [properties]
            (reduce (fn [properties [field value]]
                      (if (nil? value) (dissoc properties field) (assoc properties field (cdx/bytes value 2))))
                    properties (map vector display-fields styles)))))

(defn- original-displays [object]
  (when (double-bond? object)
    (let [[marker & others] (filter marker? (:children object))]
      (when (and marker (empty? others))
        (let [raw (apply str (map char (drop (count prefix-bytes) (get-in marker [:properties 0x8]))))]
          (when-let [[_ primary secondary] (re-matches #"(-|\d{1,5})/(-|\d{1,5})" raw)]
            (let [styles (mapv #(when-not (= "-" %) (js/Number %)) [primary secondary])
                  ;; ChemDraw may omit an explicit Solid field on save.
                  normalize #(mapv (fn [value] (or value 0)) %)]
              (when (and (some #{1} styles) (= (normalize (displays object)) (normalize (solidify styles))))
                styles))))))))

(defn restore [object]
  (if-let [styles (original-displays object)] (set-displays object styles) object))

(defn detach [object]
  (if (some marker? (:children object))
    (update (restore object) :children #(filterv (complement marker?) %))
    object))

(defn projected? [tree]
  (some original-displays (tree-seq #(seq (:children %)) :children tree)))

(defn project [tree]
  (letfn [(visit [{:keys [children] :as object}]
            (let [styles (when (double-bond? object) (displays object))]
              (cond
                (some #{1} styles)
                (-> object detach (set-displays (solidify styles))
                    (update :children conj
                            {:tag 0x8011 :id 0 :children []
                             :properties {0x8 (text/utf8 (str prefix (str/join "/" (map #(or % "-") styles))))
                                          0xd00 [3 0] 0xd04 [1]}}))
                (seq children) (update object :children #(mapv visit %))
                :else object)))]
    (let [projected (visit tree)]
      (if (= projected tree) tree projected))))
