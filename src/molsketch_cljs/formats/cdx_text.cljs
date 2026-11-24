(ns molsketch-cljs.formats.cdx-text
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]))

(def encodings
  {0 "windows-1252" 1 "windows-1252" 65001 "utf-8" 1200 "utf-16le" 1201 "utf-16be"
   10000 "macintosh" 10007 "x-mac-cyrillic" 874 "windows-874" 932 "shift_jis"
   936 "gbk" 949 "euc-kr" 950 "big5" 1250 "windows-1250" 1251 "windows-1251"
   1252 "windows-1252" 1253 "windows-1253" 1254 "windows-1254" 1255 "windows-1255"
   1256 "windows-1256" 1257 "windows-1257" 1258 "windows-1258" 28591 "iso-8859-1"})

(defn decode [data charset]
  (let [encoding (get encodings charset)]
    (when-not encoding (throw (ex-info "Unsupported CDX text character set" {:charset charset})))
    (.decode (js/TextDecoder. encoding #js {:fatal true}) (js/Uint8Array. (clj->js data)))))

(defn utf8 [text] (vec (.encode (js/TextEncoder.) text)))

(defn generic-list [{:keys [names exclude?]}]
  (when-not (<= 1 (count names) 32767)
    (throw (ex-info "A native generic list must have between 1 and 32767 names" {})))
  (into (cdx/bytes (* (if exclude? -1 1) (count names)) 2)
        (mapcat (fn [name]
                  (let [data (utf8 name)
                        size (+ 2 (count data))]
                    (when (> size 65535)
                      (throw (ex-info "A native generic list name is too long" {})))
                    (concat (cdx/bytes size 2) [0 0] data))))
        names))

(defn read-generic-list [data]
  (when (<= 2 (count data))
    (let [n (cdx/integer (subvec data 0 2) true)]
      (when (not (zero? n))
        (loop [offset 2 remaining (abs n) names []]
          (if (zero? remaining)
            (when (= offset (count data)) {:names names :exclude? (neg? n)})
            (when (<= (+ offset 5) (count data))
              (let [start (+ offset 2)
                    end (+ start (cdx/integer (subvec data offset start) false))
                    ;; Each length includes the CDXString's zero-run header.
                    value-start (+ start 2)]
                (when (and (< value-start end) (<= end (count data))
                           (= [0 0] (subvec data start value-start)))
                  (when-let [name (try (decode (subvec data value-start end) 65001)
                                       (catch :default _ nil))]
                    (recur end (dec remaining) (conj names name))))))))))))

(def ^:private wrap-tag-prefix "/molsketch/condition-wrap/")
(def ^:private wrap-tag-prefix-bytes (utf8 wrap-tag-prefix))

(defn wrap-tag-name? [name] (str/starts-with? name wrap-tag-prefix))
(defn wrap-tag-bytes? [data]
  (= wrap-tag-prefix-bytes (vec (take (count wrap-tag-prefix-bytes) data))))

(defn- wrap-tag? [object]
  (and (= 0x8011 (:tag object)) (wrap-tag-bytes? (get-in object [:properties 0x8]))))

(defn- wrap-tag-bytes [width value]
  (utf8 (str wrap-tag-prefix width "/" (hash (str/replace value #"\r\n?" "\n")))))

(defn automatic-wrap? [object width value]
  ;; An edited native width or caption takes precedence over the saved setting.
  (let [[tag & others] (filter wrap-tag? (:children object))]
    (and tag (empty? others) (= (get-in tag [:properties 0x8]) (wrap-tag-bytes width value)))))

(defn write-wrap-tag [object {:keys [auto-wrap? wrap-width text]}]
  (update object :children
          (fn [children]
            (cond-> (filterv (complement wrap-tag?) children)
              (and auto-wrap? wrap-width)
              (conj {:tag 0x8011 :id 0 :children []
                     :properties {0x8 (wrap-tag-bytes wrap-width text) 0xd00 [3 0] 0xd04 [1]}})))))

(def ^:private caption-scripts
  (into {} (concat (map #(vector %1 [32 %2]) "₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎" "0123456789+–=()")
                   (map #(vector %1 [64 %2]) "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻⁼⁽⁾" "0123456789+–=()"))))

(defn- scripted-run? [run]
  (pos? (bit-and (:face run 0) 96)))

(defn literal-caption-scripts? [runs]
  (some (fn [run]
          (and (not (scripted-run? run)) (some caption-scripts (:text run)))) runs))

(defn binary-caption-runs [runs]
  (into []
        (mapcat (fn [{:keys [text] :as run}]
                  (let [script? (scripted-run? run)
                        compatible (fn [character]
                                     (or (when-not script? (caption-scripts character))
                                         [0 (if (= "−" character) "–" character)]))]
                    (if (empty? text) [run]
                      (for [part (partition-by first (map compatible text))
                            :let [face (ffirst part)]]
                        (cond-> (assoc run :text (apply str (map second part)))
                          (pos? face) (update :face #(bit-or (or % 0) face))))))))
        runs))

(defn read-fonts [data]
  (if data
    (loop [offset 4 remaining (cdx/integer (subvec data 2 4) false) result {}]
      (if (zero? remaining) result
          (let [id (cdx/integer (subvec data offset (+ offset 2)) false)
                charset (cdx/integer (subvec data (+ offset 2) (+ offset 4)) false)
                size (cdx/integer (subvec data (+ offset 4) (+ offset 6)) false)
                end (+ offset 6 size) name-bytes (subvec data (+ offset 6) end)]
            (recur end (dec remaining) (assoc result id {:name (try (decode name-bytes 65001)
                                                                   (catch :default _ (decode name-bytes charset)))
                                                        :charset charset :name-bytes name-bytes})))))
    {3 {:name "Helvetica" :charset 10000}}))

(defn write-fonts [fonts]
  (vec (concat [1 0] (cdx/bytes (count fonts) 2)
               (mapcat (fn [[id {:keys [name charset name-bytes]}]]
                         (let [data (or name-bytes (utf8 name))]
                           (concat (cdx/bytes id 2) (cdx/bytes charset 2) (cdx/bytes (count data) 2) data)))
                       (sort-by key fonts)))))

(defn unicode-fonts [fonts names]
  (reduce (fn [fonts name]
            (if (some #(and (= name (:name %)) (= 65001 (:charset %))) (vals fonts)) fonts
                (let [id (inc (reduce max 2 (keys fonts)))]
                  (when (> id 65535) (throw (ex-info "The CDX font table is full" {})))
                  (assoc fonts id {:name name :charset 65001})))) fonts (distinct names)))

(defn font-id [fonts name]
  (or (first (for [[id font] (sort-by key fonts) :when (and (= name (:name font)) (= 65001 (:charset font)))] id))
      (throw (ex-info "The text font was not registered for export" {:font name}))))

(defn read-runs [data fonts colors default-font & [charset]]
  (let [n (cdx/integer (subvec data 0 2) false)
        raw (subvec data (+ 2 (* n 10)))
        styles (mapv (fn [i]
                       (let [p (+ 2 (* i 10)) id (cdx/integer (subvec data (+ p 2) (+ p 4)) false)
                             font (or (get fonts id) (get fonts default-font) {:name "Helvetica" :charset 10000})
                             color-id (cdx/integer (subvec data (+ p 8) (+ p 10)) false)]
                         {:start (cdx/integer (subvec data p (+ p 2)) false) :font-id id
                          :font (:name font) :charset (:charset font)
                          :face (cdx/integer (subvec data (+ p 4) (+ p 6)) false)
                          :size (/ (cdx/integer (subvec data (+ p 6) (+ p 8)) false) 20)
                          :color-id color-id :color (get colors color-id "#000000")})) (range n))]
    (if (zero? n)
      [{:text (decode raw (or charset (:charset (get fonts default-font) 10000)))}]
      (mapv (fn [run end] (assoc run :text (decode (subvec raw (:start run) end) (or charset (:charset run)))))
            styles (concat (map :start (rest styles)) [(count raw)])))))

(defn object-runs [{:keys [properties]} fonts colors]
  (let [legacy (get properties 0x700)
        alternate (get properties 0x709)
        default-font (first (sort (keys fonts)))]
    (or (when (and alternate (not= alternate legacy))
          ;; Native files can carry a complete UTF-8 string beside a truncated
          ;; legacy version. Some older saves duplicate the legacy bytes here.
          (try
            (let [runs (read-runs alternate fonts colors default-font 65001)]
              (when (and (zero? (:start (first runs) 0))
                         (or (nil? legacy) (some (comp seq :text) runs)))
                runs))
            (catch :default _ nil)))
        (when legacy (read-runs legacy fonts colors default-font)))))

(defn write-runs [runs]
  (let [{:keys [styles data]}
        (reduce (fn [{:keys [styles data]} {:keys [text font-id face size color-id]
                                           :or {face 0 size 10 color-id 0}}]
                  (when (> (count data) 65535) (throw (ex-info "A CDX text run starts beyond the supported byte range" {})))
                  {:styles (into styles (mapcat #(cdx/bytes % 2) [(count data) font-id face (* 20 size) color-id]))
                   :data (into data (utf8 text))}) {:styles [] :data []} runs)]
    (vec (concat (cdx/bytes (count runs) 2) styles data))))
