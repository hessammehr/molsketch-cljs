(ns molsketch-cljs.formats.cdx-equilibrium
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/equilibrium/1/")
(def ^:private prefix-bytes (text/utf8 tag-prefix))

(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [bytes] (= prefix-bytes (vec (take (count prefix-bytes) bytes))))

(defn- marker [group]
  (when (= 0x8002 (:tag group))
    (some #(when (and (= 0x8011 (:tag %)) (tag-bytes? (get-in % [:properties 0x8]))) %) (:children group))))

(defn group? [object] (some? (marker object)))

(defn bezier-pair? [arrow]
  (and (= :equilibrium (:arrow-type arrow)) (nil? (:arc arrow))
       (or (:control arrow) (seq (:beziers arrow)))))

(defn- ink [{:keys [line-width bold-width color] :as style} arrow]
  (let [{:keys [shafts heads decoration]} (arrows/layout arrow style)
        color (str/lower-case color)]
    (into []
          (filter (comp seq :path))
          (concat
           (for [{:keys [path line-type]} shafts]
             {:path path :color color :width (if (= :bold line-type) bold-width line-width)
              :flags (if (= :dash line-type) 2 0)})
           (mapcat (fn [{:keys [contour type]}]
                     (case type
                       :open [{:path contour :color color :width line-width :flags 1}]
                       :hollow [{:path contour :color "#ffffff" :width 0.05 :flags 129}
                                {:path contour :color color :width line-width :flags 1}]
                       [{:path contour :color color :width 0.05 :flags 129}])) heads)
           (for [path decoration] {:path path :color color :width line-width :flags 0})))))

(defn- packed-path [path]
  (let [start (ffirst path) end (peek (peek path))
        points (concat [start start] (mapcat rest path) [end])]
    (into (cdx/bytes (count points) 2) (mapcat cdx/point) points)))

(defn- unpacked-path [curve]
  (let [bytes (get-in curve [:properties 0xa23])
        points (mapv #(cdx/read-point (vec %)) (partition 8 (drop 2 bytes)))
        n (count points)
        padded? (and (>= n 6) (zero? (mod n 3)))]
    (mapv vec (partition 4 3 (if padded? (subvec points 1 (dec n)) points)))))

(defn- native-curve [id {:keys [path color width flags]} color-id]
  (let [color (cdx/bytes (color-id color) 2)]
    {:tag 0x8008 :id id :children []
     :properties (cond-> {0x301 color 0x807 (cdx/coordinate width)
                          0xa08 (cdx/bytes flags 2) 0xa23 (packed-path path)}
                   (= flags 129) (assoc 0xa37 [2 0] 0x302 color))}))

(def ^:private arrow-fields
  [:kind :arrow-type :from :to :control :control2 :beziers :outer-controls :head :tail :head-type
   :line-type :shaft-spacing :equilibrium-ratio :no-go :no-go-size])

(defn project [source arrow style color-id fresh-id]
  (let [parts (ink style arrow)
        origin (select-keys arrow arrow-fields)
        style (-> style
                  (select-keys [:color :line-width :bold-width :hash-spacing :head-length :head-center :head-width])
                  (update :color str/lower-case))
        tag {:tag 0x8011 :id 0 :children []
             :properties {0x8 (text/utf8 (str tag-prefix (pr-str (assoc origin :style style))))
                          0xd00 [3 0] 0xd04 [1]}}]
    (if (empty? parts) source
      (cond-> {:tag 0x8002 :id (:id source)
               :properties (select-keys (:properties source) [0xa])
               :children (into (mapv #(native-curve (fresh-id) % color-id) parts)
                               (conj (:children source) tag))}
        (contains? source :xml-index) (assoc :xml-index (:xml-index source))))))

(defn- curve-paint [curve colors inherited-width]
  (let [props (:properties curve)
        field #(cdx/integer (props %) false)]
    {:color (get colors (field 0x301) "#000000")
     :width (if-let [data (props 0x807)] (cdx/read-coordinate data) inherited-width)
     :flags (bit-or (field 0xa08) (if (= 1 (field 0xa38)) 1 0))}))

(defn- matching-paint? [expected actual scale]
  (and (= (:color expected) (:color actual)) (= (:flags expected) (:flags actual))
       (< (abs (- (:width actual) (* scale (:width expected)))) 0.016)))

(defn restore [group colors inherited-width]
  (when-let [tag (marker group)]
    (try
      (let [bytes (get-in tag [:properties 0x8])
            arrow (reader/read-string (apply str (map char (drop (count prefix-bytes) bytes))))
            expected (ink (:style arrow) arrow)
            shapes (remove #(= 0x8011 (:tag %)) (:children group))
            actual (mapv unpacked-path shapes)
            original-points (vec (mapcat identity (:path (first expected))))
            saved-points (vec (mapcat identity (first actual)))
            origin (first original-points)
            index (apply max-key #(v/distance origin (original-points %)) (range (count original-points)))
            axis (v/displacement origin (original-points index))
            measured (v/displacement (first saved-points) (saved-points index))
            scale (/ (v/len measured) (v/len axis))
            transform (v/xform-from-to axis measured)
            move #(v/translate (first saved-points) (transform (v/displacement origin %)))]
        ;; Collapse the group only if every visible curve still agrees with a
        ;; single transform. Independent native edits keep their own geometry.
        (when (and (= :arrow (:kind arrow)) (bezier-pair? arrow) (> (v/len axis) 1e-8) (> (v/len measured) 1e-8)
                   (= (count expected) (count actual)) (every? #(= 0x8008 (:tag %)) shapes)
                   (every? true? (map #(matching-paint? %1 (curve-paint %2 colors inherited-width) scale)
                                      expected shapes))
                   (every? true? (for [[part path] (map vector expected actual)]
                                   (and (= (count (:path part)) (count path))
                                        (every? #(< % 0.025)
                                                (map (fn [p q] (v/distance (move p) q))
                                                     (mapcat identity (:path part)) (mapcat identity path)))))))
          (-> (m/transform-object arrow move)
              (assoc :shaft-spacing (* scale (arrows/shaft-spacing arrow (:style arrow))))
              (update :style (fn [style]
                               (reduce (fn [result key] (cond-> result (some? (get style key)) (update key * scale)))
                                       style [:line-width :bold-width :hash-spacing :head-length :head-center :head-width]))))))
      (catch :default _ nil))))
