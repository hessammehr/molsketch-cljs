(ns molsketch-cljs.formats.cdx-bold-stroke
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]))

(def ^:private prefix "/molsketch/bold-stroke/1/")
(def ^:private prefix-bytes (text/utf8 prefix))

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [data] (= prefix-bytes (vec (take (count prefix-bytes) data))))

(defn- marker? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- width [object field]
  (when-let [data (get-in object [:properties field])]
    (cdx/integer data true)))

(defn- same-width? [actual expected]
  ;; ChemDraw can round the coordinate to hundredths of a point in CDXML.
  (or (= actual expected)
      (let [hundredths (js/Math.round (/ (* 100 expected) 65536))]
        (= actual (js/Math.round (* (/ hundredths 100) 65536))))))

(defn- marker-data [object]
  (let [[marker & others] (filter marker? (:children object))
        data (get-in marker [:properties 0x8])]
    (when (and marker (empty? others) (<= (count data) (+ (count prefix-bytes) 22)))
      (when-let [[_ wide normal] (re-matches #"(\d{1,10})/(-|-?\d{1,10})"
                                             (apply str (map char (drop (count prefix-bytes) data))))]
        (let [wide (js/Number wide)
              normal (when-not (= "-" normal) (js/Number normal))]
          (when (and (<= 1 wide 2147483647) (or (nil? normal) (<= -2147483648 normal 2147483647)))
            {:wide wide :normal normal}))))))

(defn- visit-bonds [tree change]
  (letfn [(visit [{:keys [tag children] :as object} inherited-width]
            (let [effective-width (or (width object 0x806) inherited-width)]
              (cond
                (= tag 0x8005) (change object effective-width)
                (seq children) (update object :children #(mapv (fn [child] (visit child effective-width)) %))
                :else object)))]
    (let [result (visit tree (cdx/integer (cdx/coordinate (:bold-width m/reference-style)) true))]
      (if (= tree result) tree result))))

(defn recognize [tree]
  (visit-bonds tree
    (fn [object effective]
      (let [properties (:properties object)]
        (if (and (= [1 0] (get properties 0x600 [1 0])) (= [0 0] (get properties 0x601 [0 0])))
          (if-let [{:keys [wide] :as projection} (marker-data object)]
            (if (and (same-width? (width object 0x807) wide) (same-width? effective wide))
              (assoc object ::projection projection)
              object)
            object)
          object)))))

(defn restore [object]
  (if-let [{:keys [normal]} (::projection object)]
    (update object :properties
            #(cond-> (assoc % 0x601 [5 0])
               (nil? normal) (dissoc 0x807)
               (some? normal) (assoc 0x807 (cdx/bytes normal 4))))
    object))

(defn authored [object] (assoc object ::authored? true))
(defn authored? [object] (or (::authored? object) (::projection object)))

(defn detach [object]
  (cond-> (dissoc (restore object) ::authored? ::projection)
    (some marker? (:children object)) (update :children #(filterv (complement marker?) %))))

(defn- marker [wide normal]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str prefix wide "/" (or normal "-"))) 0xd00 [3 0] 0xd04 [1]}})

(defn project [tree]
  (visit-bonds tree
    (fn [object effective]
      (if (and (authored? object) (pos? effective)
               (= [1 0] (get-in object [:properties 0x600] [1 0]))
               (or (::projection object) (= [5 0] (get-in object [:properties 0x601])))
               (not (and (::projection object) (= (width object 0x807) effective))))
        (let [bond (detach object)
              plain (width bond 0x807)]
          ;; A native Bold display can determine stereochemistry. Use the
          ;; same width on an ordinary single bond for a Molsketch stroke.
          (-> bond
              (assoc-in [:properties 0x601] [0 0])
              (assoc-in [:properties 0x807] (cdx/bytes effective 4))
              (update :children conj (marker effective plain))))
        object))))
