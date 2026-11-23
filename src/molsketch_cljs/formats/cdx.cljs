(ns molsketch-cljs.formats.cdx
  (:refer-clojure :exclude [bytes]))

(def signature [86 106 67 68 48 49 48 48])
(def header (into signature [4 3 2 1 0 0 0 0 0 0 0 0 0 0]))

(defn integer [bytes signed?]
  (let [value (reduce-kv (fn [n i byte] (+ n (* byte (js/Math.pow 256 i)))) 0 (vec bytes))
        bits (* 8 (count bytes))]
    (if (and signed? (>= value (js/Math.pow 2 (dec bits))))
      (- value (js/Math.pow 2 bits)) value)))

(defn bytes [value size]
  (let [value (mod (js/Math.round value) (js/Math.pow 256 size))]
    (mapv #(bit-and 255 (js/Math.floor (/ value (js/Math.pow 256 %)))) (range size))))

(defn element-list [{:keys [numbers exclude?]}]
  (into (bytes (* (if exclude? -1 1) (count numbers)) 2)
        (mapcat #(bytes % 2)) numbers))

(defn read-element-list [data]
  (when (>= (count data) 2)
    (let [n (integer (subvec data 0 2) true)]
      (when (and (not (zero? n)) (= (count data) (* 2 (inc (abs n)))))
        {:numbers (mapv #(integer % false) (partition 2 (subvec data 2)))
         :exclude? (neg? n)}))))

(defn coordinate [value] (bytes (* value 65536) 4))
(defn read-coordinate [data] (/ (integer data true) 65536))
(defn point-in-range? [point]
  (and (= 2 (count point)) (every? #(<= -32768 % (- 32768 (/ 1 65536))) point)))
(defn point [[x y]] (into (coordinate y) (coordinate x)))
(defn read-point [data] [(read-coordinate (subvec data 4 8)) (read-coordinate (subvec data 0 4))])
(defn read-double [data] (.getFloat64 (js/DataView. (.-buffer (js/Uint8Array. (clj->js data)))) 0 true))

(defn read
  "Read a CDX object tree, retaining every property, including unknown ones."
  [input]
  (let [input (js/Uint8Array. input)
        data (vec input) length (count data)
        offset (atom (if (= [0 128] (subvec data (min 22 length) (min 24 length))) 22 28))
        take-bytes (fn [n]
                     (let [start @offset end (+ start n)]
                       (when (> end length) (throw (ex-info "Truncated CDX file" {:offset start :length n})))
                       (reset! offset end) (subvec data start end)))
        take-int (fn [n] (integer (take-bytes n) false))]
    (when-not (and (>= length 28) (= signature (subvec data 0 8)))
      (throw (ex-info "This is not a CDX file" {})))
    (letfn [(object [tag id depth]
              (when (> depth 128) (throw (ex-info "CDX nesting is too deep" {})))
              (loop [properties (sorted-map) children []]
                (let [item-tag (take-int 2)]
                  (cond (zero? item-tag) {:tag tag :id id :properties properties :children children}
                        (pos? (bit-and item-tag 32768))
                        (recur properties (conj children (object item-tag (take-int 4) (inc depth))))
                        :else (let [size (take-int 2) size (if (= size 65535) (take-int 4) size)]
                                (recur (assoc properties item-tag (take-bytes size)) children))))))]
      ;; The document header in older ChemDraw files is 22 rather than 28 bytes.
      (let [start @offset tag (take-int 2) id (take-int 4)]
        (when-not (= tag 32768) (throw (ex-info "CDX document object is missing" {})))
        (assoc (object tag id 0) :tag tag :header (subvec data 0 start)
               :trailer (subvec data @offset))))))

(defn write [tree]
  (letfn [(object [{:keys [tag id properties children]}]
            (concat (bytes tag 2) (bytes (or id 0) 4)
                    (mapcat (fn [[tag value]]
                              (concat (bytes tag 2)
                                      (if (>= (count value) 65535)
                                        (concat [255 255] (bytes (count value) 4))
                                        (bytes (count value) 2)) value)) properties)
                    (mapcat object children) [0 0]))]
    (js/Uint8Array. (clj->js (concat (or (:header tree) header) (object tree) (or (:trailer tree) [0 0]))))))
