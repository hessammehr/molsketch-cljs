(ns molsketch-cljs.formats.cdx-aromatic-artwork
  "Optional ChemDraw artwork for circular depiction, backed by the original bond orders."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-aromatic :as aromatic]
            [molsketch-cljs.formats.cdx-arrow-curves :as native-curves]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.util :as v]))

(def ^:private prefix "/molsketch/aromatic-artwork/1/")
(def ^:private prefix-bytes (text/utf8 prefix))
(def ^:private swatch-prefix "/molsketch/aromatic-swatch/1/")
(def ^:private swatch-prefix-bytes (text/utf8 swatch-prefix))

(defn- starts-with-bytes? [bytes start] (= start (vec (take (count start) bytes))))
(defn tag-name? [name] (or (str/starts-with? name prefix) (str/starts-with? name swatch-prefix)))
(defn tag-bytes? [bytes] (some #(starts-with-bytes? bytes %) [prefix-bytes swatch-prefix-bytes]))

(defn- marker [group]
  (when (= 0x8002 (:tag group))
    (some (fn [child]
            (let [bytes (get-in child [:properties 0x8])]
              (when (and (= 0x8011 (:tag child)) (starts-with-bytes? bytes prefix-bytes))
                (drop (count prefix-bytes) bytes))))
          (:children group))))

(defn- saved-tag [name]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 name) 0xd00 [3 0] 0xd04 [1]}})

(defn- property [object tag default]
  (if-let [data (get-in object [:properties tag])] (cdx/integer data false) default))

(defn- hidden? [object] (zero? (property object 0x11 1)))

(defn- swatch-colour [curve]
  (when (and (= 0x8008 (:tag curve)) (hidden? curve))
    (some (fn [tag]
            (let [bytes (get-in tag [:properties 0x8])]
              (when (and (= 0x8011 (:tag tag)) (starts-with-bytes? bytes swatch-prefix-bytes))
                (re-matches #"#[0-9a-f]{6}" (apply str (map char (drop (count swatch-prefix-bytes) bytes)))))))
          (:children curve))))

(defn- colour-swatches [curves fresh-id color-id]
  ;; The hidden swatch and visible stroke use the same palette entry. Keep
  ;; the swatch within the first stroke so it cannot extend the group bounds.
  (for [[colour [{:keys [path] :as stroke}]] (sort-by key (group-by :color curves))
        :when (not (#{"#000000" "#ffffff"} colour))]
    (-> (native-curves/native-curve (fresh-id) (assoc stroke :path [(first path)]) color-id)
        (assoc-in [:properties 0x11] [0])
        (update :children conj (saved-tag (str swatch-prefix colour))))))

(defn- fragment-state [fragment]
  (let [nodes (filter #(= 0x8004 (:tag %)) (:children fragment))
        indices (zipmap (map :id nodes) (range))]
    {:positions (mapv #(some-> (get-in % [:properties 0x200]) cdx/read-point) nodes)
     :atoms (mapv (fn [node]
                    [(property node 0x402 6) (property node 0x420 0) (property node 0x421 0)
                     (property node 0x422 0)]) nodes)
     :bonds (vec (sort (for [bond (:children fragment) :when (= 0x8005 (:tag bond))
                            :let [ends (mapv #(indices (property bond % 0)) [0x604 0x605])]]
                        [(vec (sort ends)) (property bond 0x600 1) (hidden? bond)])))}))

(defn- ghost-bond-stroke [shape]
  (let [[[tag {:keys [x1 y1 x2 y2 stroke stroke-width stroke-dasharray]}] & more]
        (drawing/bond-primitives shape)]
    (when (and (= tag :line) (empty? more) (nil? stroke-dasharray))
      {:path [(curves/line [x1 y1] [x2 y2])] :color (str/lower-case stroke) :width stroke-width :flags 0})))

(defn- circle-stroke [{:keys [shape]}]
  (let [{:keys [cx cy r stroke stroke-width]} (second shape)
        major [(+ cx r) cy]]
    ;; A stroke returning to its first point avoids ChemDraw's filled closed-curve convention.
    {:path (curves/ellipse major major {:center [cx cy] :major major :minor [cx (+ cy r)] :angle 360})
     :color (str/lower-case stroke) :width stroke-width :flags 0}))

(defn- system-artwork [artwork native-bonds {:keys [bonds circles]}]
  (let [native (map native-bonds (sort bonds))]
    (when (and (seq native) (every? some? native) (every? aromatic/fallback-bond? native)
               (every? #(#{1 2} (property % 0x600 1)) native))
      (let [doubles (filter #(= 2 (property % 0x600 1)) native)
            strokes (mapv #(ghost-bond-stroke (artwork (:id %))) doubles)]
        (when (and (seq doubles) (every? some? strokes) (seq circles))
          {:hidden (set (map :id doubles)) :bonds bonds
           :curves (into strokes (map circle-stroke) circles)})))))

(defn- fragment-artwork [artwork systems fragment]
  (let [bonds (into {} (keep #(when (= 0x8005 (:tag %)) [(:id %) %])) (:children fragment))]
    (when (and (seq bonds) (not-any? hidden? (vals bonds)))
      (let [parts (keep (partial system-artwork artwork bonds) systems)
            state (when (seq parts) (fragment-state fragment))]
        (when (and state (<= 2 (count (:positions state))) (every? some? (:positions state))
                   (not= (first (:positions state)) (second (:positions state))))
          {:bonds (into #{} (mapcat :bonds) parts)
           :hidden (into #{} (mapcat :hidden) parts)
           :curves (into [] (mapcat :curves) parts)})))))

(defn project [tree document colors]
  (if-not (:aromatic-omissions tree) tree
    (let [systems (vec (aromatic/visible-systems document))
          fragments (filter #(= 0x8003 (:tag %)) (source/objects tree))
          artwork (drawing/bond-artwork document)
          placements (into {} (keep (fn [fragment]
                                      (when-let [parts (fragment-artwork artwork systems fragment)]
                                        [(:id fragment) parts]))) fragments)]
      (if (empty? placements) tree
        (let [used (into #{} (mapcat :bonds) (vals placements))
              omitted? (some #(and (aromatic/fallback-bond? %) (not (used (:id %))))
                             (filter #(= 0x8005 (:tag %)) (source/objects tree)))
              palette (mapv str/lower-case colors)
              added (into [] (comp (mapcat :curves) (map :color) (distinct) (remove (set palette))) (vals placements))
              color-id (zipmap (concat palette added) (range))
              next-id (volatile! (source/maximum-id tree))
              fresh-id #(vswap! next-id inc)]
          (letfn [(visit [object]
                    (if-let [{:keys [hidden curves]} (when (= 0x8003 (:tag object)) (placements (:id object)))]
                      (let [fragment (-> object
                                         (dissoc :xml-index)
                                         (update :children
                                                 #(mapv (fn [child]
                                                          (cond-> child
                                                            (and (= 0x8005 (:tag child)) (hidden (:id child)))
                                                            (assoc-in [:properties 0x11] [0]))) %)))
                            witness (assoc (fragment-state fragment) :curves curves)]
                        (cond-> {:tag 0x8002 :id (fresh-id) :properties (select-keys (:properties object) [0xa])
                                 :children (into (into [fragment (saved-tag (str prefix (pr-str witness)))]
                                                       (map #(native-curves/native-curve (fresh-id) % color-id)) curves)
                                                 (colour-swatches curves fresh-id color-id))}
                          (contains? object :xml-index) (assoc :xml-index (:xml-index object))))
                      (cond-> object (seq (:children object)) (update :children #(mapv visit %)))))]
            (cond-> (assoc (visit (cond-> tree (seq added) (source/append-colors added))) :aromatic-curve-groups? true)
              (not omitted?) (dissoc :aromatic-omissions))))))))

(defn- matching-path? [move original actual]
  (and (= (count original) (count actual))
       (every? #(< % 0.025) (map #(v/distance (move %1) %2) (mapcat identity original) (mapcat identity actual)))))

(defn- native-paint [colors curve]
  (str/lower-case (get colors (property curve 0x301 0) "#000000")))

(defn- colour-matches? [swatches expected paint]
  (or (= expected paint)
      ;; ChemDraw 18 can lose two levels per RGB channel on a CDXML save.
      ;; Apply that tolerance only when the independently saved swatch agrees.
      (and (= [paint] (swatches expected))
           (every? #(<= (abs %) 2)
                   (map (fn [a b] (- (js/parseInt a 16) (js/parseInt b 16)))
                        (re-seq #".." (subs expected 1)) (re-seq #".." (subs paint 1)))))))

(defn- restored-fragment [group payload colors inherited-width]
  (try
    (let [{expected :positions order :bonds strokes :curves :keys [atoms]} (reader/read-string (apply str (map char payload)))
          swatches (reduce (fn [result child]
                             (if-let [colour (swatch-colour child)]
                               (update result colour (fnil conj []) (native-paint colors child)) result))
                           {} (:children group))
          entities (remove #(or (= 0x8011 (:tag %)) (swatch-colour %)) (:children group))
          [fragment] (filter #(= 0x8003 (:tag %)) entities)
          paths (filter #(= 0x8008 (:tag %)) entities)
          {actual :positions bonds :bonds actual-atoms :atoms} (fragment-state fragment)
          [a b] expected [p q] actual
          transform (v/xform-from-to (v/displacement a b) (v/displacement p q))
          move #(v/translate p (transform (v/displacement a %)))]
      (when (and (= (inc (count paths)) (count entities)) (= (count paths) (count strokes))
                 (= bonds order) (= atoms actual-atoms) (= (count expected) (count actual))
                 (every? #(< % 0.025) (map #(v/distance (move %1) %2) expected actual))
                 (every? true?
                         (map (fn [{:keys [path color width flags]} curve]
                                (let [paint (native-paint colors curve)
                                      native-width (if-let [data (get-in curve [:properties 0x807])]
                                                     (cdx/read-coordinate data) inherited-width)]
                                  (and (= flags (property curve 0xa08 0)) (not (hidden? curve))
                                       (= 0 (property curve 0xa35 0) (property curve 0xa36 0) (property curve 0xa38 0))
                                       (colour-matches? swatches color paint) (< (abs (- native-width width)) 0.016)
                                       (matching-path? move path (native-curves/unpacked-path curve)))))
                              strokes paths)))
        (cond-> (-> fragment (dissoc :xml-index)
                    (update :children #(mapv (fn [child]
                                                (cond-> child (= 0x8005 (:tag child)) (update :properties dissoc 0x11))) %)))
          (contains? group :xml-index) (assoc :xml-index (:xml-index group)))))
    (catch :default _ nil)))

(defn restore [tree colors inherited-width]
  (let [aliases (volatile! {})
        edited? (volatile! false)]
    (letfn [(keep-artwork [object]
              (cond-> object
                (= 0x8005 (:tag object)) (update :children #(filterv (complement aromatic/depiction-tag?) %))
                (seq (:children object)) (update :children #(mapv keep-artwork %))))
            (visit [object]
              (when-not (swatch-colour object)
                (if-let [payload (marker object)]
                  (if-let [fragment (restored-fragment object payload colors inherited-width)]
                    (do (vswap! aliases assoc (:id object) (:id fragment)) fragment)
                    (do (vreset! edited? true) (update (keep-artwork object) :children #(into [] (keep visit) %))))
                  (cond-> object (seq (:children object)) (update :children #(into [] (keep visit) %))))))]
      (if (some (some-fn marker swatch-colour) (source/objects tree))
        (let [result (visit tree)]
          (cond-> (dissoc (reduce-kv source/replace-reference result @aliases) :xml-original)
            @edited? (assoc :edited-aromatic-artwork? true)))
        tree))))
