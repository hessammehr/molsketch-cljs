(ns molsketch-cljs.formats.cdx-arrow-curves
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def ^:private equilibrium-prefix "/molsketch/equilibrium/1/")
(def ^:private bezier-prefix "/molsketch/bezier/1/")
(def ^:private artwork-prefixes (mapv text/utf8 [equilibrium-prefix bezier-prefix]))
(def ^:private carrier-name "/molsketch/equilibrium-carrier/1/")
(def ^:private carrier-bytes (text/utf8 carrier-name))
(def ^:private forward-name "/molsketch/equilibrium-forward/1/")
(def ^:private forward-bytes (text/utf8 forward-name))

(defn tag-name? [name]
  (or (#{carrier-name forward-name} name)
      (some #(str/starts-with? name %) [equilibrium-prefix bezier-prefix])))

(defn- artwork-prefix [bytes]
  (some #(when (= % (vec (take (count %) bytes))) %) artwork-prefixes))

(defn tag-bytes? [bytes] (or (#{carrier-bytes forward-bytes} bytes) (artwork-prefix bytes)))

(defn- object-tag [data]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 data 0xd00 [3 0] 0xd04 [1]}})

(defn- tagged? [object data]
  (some #(and (= 0x8011 (:tag %)) (= data (get-in % [:properties 0x8]))) (:children object)))

(defn carrier? [{:keys [tag properties] :as object}]
  (and (#{0x8021 0x8027 0x8007} tag) (contains? properties 0x11) (zero? (cdx/integer (properties 0x11) false))
       (tagged? object carrier-bytes)))

(defn- marker [group]
  (when (= 0x8002 (:tag group))
    (some (fn [child]
            (when (= 0x8011 (:tag child))
              (let [bytes (get-in child [:properties 0x8])]
                (when-let [prefix (artwork-prefix bytes)] (drop (count prefix) bytes)))))
          (:children group))))

(defn group? [object] (some? (marker object)))

(defn carrier-ids [group]
  (when (group? group)
    ;; ChemDraw writes the compatibility graphic and uses its ID in reaction
    ;; steps. Both it and the modern arrow carry the marker after a native save.
    (let [carriers (filter carrier? (:children group))]
      (map :id (sort-by #(if (= 0x8007 (:tag %)) 0 1) carriers)))))

(defn curve-pair? [arrow]
  (and (= :equilibrium (:arrow-type arrow))
       (or (:reflected-shafts? arrow) (:arc arrow) (:control arrow) (seq (:beziers arrow))
           (= :legacy (:equilibrium-head-profile arrow))
           (arrows/custom-equilibrium-heads? arrow))))

(defn elliptical-pair? [{:keys [arc] :as arrow}]
  (and (curve-pair? arrow)
       (when-let [basis (some-> arc curves/ellipse-basis)]
         (not (:circular? basis)))))

(defn- bezier? [arrow]
  (and (= :arrow (:kind arrow)) (or (:control arrow) (seq (:beziers arrow)))))

(defn curved-retrosynthetic? [arrow]
  (and (= :retrosynthetic (:arrow-type arrow)) (or (:arc arrow) (bezier? arrow))))

(defn custom-bezier? [arrow]
  (when (and (bezier? arrow) (not (curve-pair? arrow)) (not (curved-retrosynthetic? arrow)))
    (let [heads [(arrows/head-shape arrow) (arrows/tail-shape arrow)]]
      (or (= :wavy (:line-type arrow)) (#{:cross :hash} (:no-go arrow))
          (and (some #(not= :none %) heads)
               (or (nil? (:outer-controls arrow))
                   (not= :solid (:head-type arrow :solid))
                   (some #{:half-right} heads)))))))

(defn reaction-owner [group objects]
  (when (group? group)
    (let [id (:id group)]
      (if (= :arrow (:kind (objects id))) id
        ;; A native edit can split the group into individual curves. Retain
        ;; the association on the marked shaft if it survived.
        (let [[shaft & others] (filter #(and (= 0x8008 (:tag %)) (tagged? % forward-bytes))
                                       (:children group))]
          (when (and (empty? others) (= :arrow (:kind (objects (:id shaft))))) (:id shaft)))))))

(defn attach-carrier [group arrow]
  (let [children (:children group)
        forward (first (keep-indexed (fn [index object] (when (= 0x8008 (:tag object)) index)) children))
        hidden (-> arrow (assoc-in [:properties 0x11] [0]) (update :children conj (object-tag carrier-bytes)))]
    (cond-> (update group :children conj hidden)
      (and forward (not-any? #(tagged? % forward-bytes) children))
      (update-in [:children forward :children] conj (object-tag forward-bytes)))))

(defn- ink [{:keys [line-width bold-width color hash-spacing] :as style} arrow painted-dashes? bold-outlines?]
  (let [{:keys [shafts heads decoration]} (arrows/layout arrow style)
        outline-width (if bold-outlines? (arrows/arrow-outline-width arrow style) line-width)
        color (str/lower-case color)]
    (into []
          (filter (comp seq :path))
          (concat
           (for [{:keys [path line-type stroke-width] :as shaft} shafts
                 :let [dashed? (= :dash line-type)]]
             (cond-> {:path (if painted-dashes? (arrows/painted-shaft-path shaft) path)
                      :color color :width (or stroke-width (if (= :bold line-type) bold-width line-width))
                      :flags (if dashed? 2 0)}
               (and dashed? hash-spacing) (assoc :hash-spacing hash-spacing)))
           (mapcat (fn [{:keys [contour type]}]
                     (case type
                       :open [{:path contour :color color :width outline-width :flags 1}]
                       :hollow [{:path contour :color "#ffffff" :width 0.05 :flags 129}
                                {:path contour :color color :width outline-width :flags 1}]
                       [{:path contour :color color :width 0.05 :flags 129}])) heads)
           (for [path decoration] {:path path :color color :width outline-width :flags 0})))))

(defn- packed-path [path]
  (let [start (ffirst path) end (peek (peek path))
        points (concat [start start] (mapcat rest path) [end])]
    (when-not (every? cdx/point-in-range? points)
      (throw (ex-info "This arrow extends beyond ChemDraw's coordinate range. Save an editable drawing or SVG." {})))
    (into (cdx/bytes (count points) 2) (mapcat cdx/point) points)))

(defn unpacked-path [curve]
  (let [bytes (get-in curve [:properties 0xa23])
        points (mapv #(cdx/read-point (vec %)) (partition 8 (drop 2 bytes)))
        n (count points)
        padded? (and (>= n 6) (zero? (mod n 3)))]
    (mapv vec (partition 4 3 (if padded? (subvec points 1 (dec n)) points)))))

(defn native-curve [id {:keys [path color width flags hash-spacing]} color-id]
  (let [color (cdx/bytes (color-id color) 2)]
    {:tag 0x8008 :id id :children []
     :properties (cond-> {0x301 color 0x807 (cdx/coordinate width)
                          0xa08 (cdx/bytes flags 2) 0xa23 (packed-path path)}
                   hash-spacing (assoc 0x809 (cdx/coordinate hash-spacing))
                   (= flags 129) (assoc 0xa37 [2 0] 0x302 color))}))

(def ^:private arrow-fields
  [:kind :arrow-type :from :to :arc :control :control2 :beziers :outer-controls :head :tail :head-type
   :line-type :dash-starts :shaft-spacing :equilibrium-ratio :reflected-shafts? :equilibrium-head-profile :no-go :no-go-size])

(defn project [source arrow style color-id fresh-id]
  (let [painted-dashes? (= :dash (:line-type arrow))
        bold-outlines? (and (= :bold (:line-type arrow))
                            (or (#{:hollow :open} (:head-type arrow)) (#{:cross :hash} (:no-go arrow))))
        parts (ink style arrow painted-dashes? bold-outlines?)
        origin (select-keys arrow arrow-fields)
        style (-> style
                  (select-keys [:color :line-width :bold-width :hash-spacing :head-length :head-center :head-width])
                  (update :color str/lower-case))
        prefix (if (curve-pair? arrow) equilibrium-prefix bezier-prefix)
        payload (cond-> (assoc origin :style style)
                  painted-dashes? (assoc :painted-dashes? true)
                  bold-outlines? (assoc :bold-outlines? true))
        tag (object-tag (text/utf8 (str prefix (pr-str payload))))]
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
     :hash-spacing (some-> (props 0x809) cdx/read-coordinate)
     :flags (bit-or (field 0xa08) (if (= 1 (field 0xa38)) 1 0))}))

(defn- matching-paint? [expected actual scale]
  (and (= (:color expected) (:color actual)) (= (:flags expected) (:flags actual))
       (< (abs (- (:width actual) (* scale (:width expected)))) 0.016)
       (or (nil? (:hash-spacing expected))
           ;; Older curve groups inherited the document's dash spacing.
           (nil? (:hash-spacing actual))
           (< (abs (- (:hash-spacing actual) (* scale (:hash-spacing expected)))) 0.016))))

(defn- restore-ink [group colors inherited-width arrow {:keys [painted-dashes? bold-outlines?]}]
  (let [expected (ink (:style arrow) arrow painted-dashes? bold-outlines?)
        shapes (remove #(or (= 0x8011 (:tag %)) (carrier? %)) (:children group))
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
    (when (and (= :arrow (:kind arrow)) (or (:arc arrow) (curve-pair? arrow) (bezier? arrow) painted-dashes?)
               (> (v/len axis) 1e-8) (> (v/len measured) 1e-8)
               (= (count expected) (count actual)) (every? #(= 0x8008 (:tag %)) shapes)
               (every? true? (map #(matching-paint? %1 (curve-paint %2 colors inherited-width) scale)
                                  expected shapes))
               (every? true? (for [[part path] (map vector expected actual)]
                               (and (= (count (:path part)) (count path))
                                    (every? #(< % 0.025)
                                            (map (fn [p q] (v/distance (move p) q))
                                                 (mapcat identity (:path part)) (mapcat identity path)))))))
      (cond-> (m/transform-object arrow move)
        (or (curve-pair? arrow) (curved-retrosynthetic? arrow))
        (assoc :shaft-spacing (* scale (arrows/shaft-spacing arrow (:style arrow))))
        (:no-go-size arrow) (update :no-go-size * scale)
        true (update :style (fn [style]
                              (reduce (fn [result key] (cond-> result (some? (get style key)) (update key * scale)))
                                      style [:line-width :bold-width :hash-spacing :head-length :head-center :head-width])))))))

(defn restore [group colors inherited-width]
  (when-let [payload (marker group)]
    (try
      (let [payload (reader/read-string (apply str (map char payload)))
            arrow (dissoc payload :painted-dashes? :bold-outlines?)]
        ;; Earlier groups used thin outline curves even when the arrow was bold.
        (or (restore-ink group colors inherited-width arrow payload)
            ;; Earlier straight pairs can carry different tip and shaft geometry.
            (when (and (= :equilibrium (:arrow-type arrow))
                       (not (or (:equilibrium-head-profile arrow) (:arc arrow) (bezier? arrow))))
              (restore-ink group colors inherited-width
                           (assoc arrow :equilibrium-head-profile :legacy) payload))))
      (catch :default _ nil))))
