(ns molsketch-cljs.formats.cdx-aromatic
  "Native aromatic circles and persistent depiction for rings that export as bond lines."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.util :as v]))

(defn pyrrole-nitrogen [document boundary]
  (when (= 5 (count boundary))
    (let [hetero (remove #(= :C (get-in document [:nodes % :elem] :C)) boundary)
          [id] hetero
          {:keys [elem label hydrogen-count]} (get-in document [:nodes id])]
      (when (and (= 1 (count hetero)) (= :N elem) (= 2 (count (m/neighbours document id)))
                 (or (= 1 hydrogen-count) (#{"NH" "HN"} label) (= 1 (m/hydrogens document id))))
        id))))

(defn- circle-compatible-stroke? [{:keys [order display display2] :or {order 1 display :solid}}]
  (and (#{1 1.5 2} order) (= :solid display) (not= :dash display2)))

(defn supported-ring? [document {:keys [boundary bonds fused?]}]
  (and (not fused?) (= (count boundary) (count bonds))
       (or (= 6 (count boundary)) (pyrrole-nitrogen document boundary))
       (every? (fn [id]
                 (let [{:keys [elem charge hydrogen-count radical abbreviation]} (get-in document [:nodes id])]
                   (and (zero? (or charge 0)) (nil? radical) (nil? abbreviation)
                        (case (or elem :C)
                          :C true
                          :N (and (or (= 5 (count boundary)) (zero? (or hydrogen-count 0)))
                                  (= 2 (count (m/neighbours document id))))
                          false)))) boundary)
       (every? #(circle-compatible-stroke? (get-in document [:bonds %])) bonds)))

(defn positions [document boundary] (mapv #(get-in document [:nodes % :pos]) boundary))

(defn native-number [object tag]
  (when-let [data (get-in object [:properties tag])] (cdx/integer data false)))

(defn native-point3 [object tag]
  (let [data (get-in object [:properties tag])]
    (when (= 12 (count data))
      [(cdx/read-coordinate (subvec data 0 4)) (cdx/read-coordinate (subvec data 4 8))])))

(defn point3 [[x y]]
  (vec (concat (cdx/coordinate x) (cdx/coordinate y) [0 0 0 0])))

(def ^:private order-review-tag "/molsketch/aromatic-order-review")
(def ^:private order-review-bytes (text/utf8 order-review-tag))

(defn- order-review? [object]
  (and (= 0x8011 (:tag object)) (= order-review-bytes (get-in object [:properties 0x8]))))

(defn- aromatic-bond-ids [bonds]
  (into {} (map (fn [[id bond]] [(:nodes bond) id])) bonds))

(defn- carbon-fusion? [document {:keys [boundary bonds seams fused?] :as system}]
  (and fused? (= 10 (count boundary)) (= 11 (count bonds)) (= 2 (count seams))
       (every? (fn [id]
                 (let [{:keys [elem charge radical abbreviation]} (get-in document [:nodes id])]
                   (and (= :C (or elem :C)) (zero? (or charge 0)) (nil? radical) (nil? abbreviation))))
               boundary)
       (= [6 6] (mapv count (drawing/aromatic-faces document system)))
       (every? #(circle-compatible-stroke? (get-in document [:bonds %])) bonds)))

(defn- native-ring-system [document atoms edges]
  (let [bonds (set (vals edges))]
    (if-let [boundary (aromatic/simple-cycle (keys edges))]
      (let [system {:boundary boundary :bonds bonds :seams #{} :fused? false}]
        (when (supported-ring? document system) system))
      (when (and (= 10 (count atoms)) (= 11 (count bonds)))
        (let [faces (aromatic/enclosed-faces (keys edges) #(get-in document [:nodes % :pos]))
              [system] (aromatic/systems faces atoms bonds edges)]
          (when (carbon-fusion? document system) system))))))

(defn fragment-rings [document fragment]
  (let [bonds (into {} (keep (fn [{:keys [id tag]}]
                               (let [bond (get-in document [:bonds id])]
                                 (when (and (= tag 0x8005) (= 1.5 (:order bond))) [id bond]))))
                    (:children fragment))
        nodes (select-keys (:nodes document) (into #{} (mapcat :nodes) (vals bonds)))]
    (for [atoms (m/components {:nodes nodes :bonds bonds})
          :let [edges (aromatic-bond-ids (filter (fn [[_ bond]] (every? atoms (:nodes bond))) bonds))
                system (native-ring-system document atoms edges)]
          :when system]
      {:system system :edges (mapv edges (aromatic/edges (:boundary system)))})))

(defn- native-circle? [graphic]
  (and (= 0x8007 (:tag graphic)) (= 4 (native-number graphic 0xa00))
       (= 1 (native-number graphic 0xa04)) (not (source/superseded-graphic? graphic))
       (pos? (or (native-number graphic 0x11) 1))))

(defn match-circle [{:keys [points]} graphic]
  (when (native-circle? graphic)
    (let [origin (native-point3 graphic 0x20d)
          major (native-point3 graphic 0x20e)]
      (when (and origin major (every? some? points) (< (v/distance origin (aromatic/center points)) 0.03))
        (let [radius (v/distance origin major)
              clearance (apply min (map (fn [[a b]] (v/distance-line-section a b origin)) (aromatic/paired points)))]
          (when (< 0 radius clearance) radius))))))

(defn- suspect-ring-orders [document fragment]
  (let [bonds (into {} (keep (fn [{:keys [tag id]}]
                               (when (= 0x8005 tag) (find (:bonds document) id))))
                    (:children fragment))
        graph (assoc document :bonds bonds)
        by-edge (into {} (map (fn [[id bond]] [(:nodes bond) id])) bonds)]
    (for [face (ring-fills/faces graph)
          :let [ids (mapv by-edge (aromatic/edges face))
                orders (into #{} (map #(:order (bonds %) 1)) ids)]
          :when (#{#{1} #{1 1.5}} orders)
          :let [shape (ring-fills/face-shape graph face)]
          :when shape]
      (assoc shape :bonds ids))))

(defn ring-order-warning [tree document]
  (let [objects (source/objects tree)
        marked (into #{} (keep (fn [{:keys [tag id children]}]
                                 (when (and (= 0x8005 tag) (get-in document [:bonds id])
                                            (some order-review? children)) id))) objects)
        suspect (for [{:keys [tag children] :as fragment} objects
                      :when (= 0x8003 tag)
                      :let [ovals (filter native-circle? children)]
                      :when (seq ovals)
                      {:keys [bonds] :as ring} (suspect-ring-orders document fragment)
                      :when (some #(match-circle ring %) ovals)]
                  bonds)
        items (into #{} (map #(vector :bonds %)) (into marked cat suspect))]
    (when (seq items)
      {:kind :native-aromatic-orders :items items
       :message "ChemDraw saved a ring circle with single or mixed aromatic bond orders. Verify the intended chemistry before export."})))

(defn write-order-review [tree document]
  (let [ids (into #{} (comp (filter #(= :native-aromatic-orders (:kind %))) (mapcat :items) (map second))
                  (:warnings document))
        marker {:tag 0x8011 :id 0 :children []
                :properties {0x8 order-review-bytes 0xd00 [3 0] 0xd04 [1]}}]
    (letfn [(visit [{:keys [tag id children] :as object}]
              (cond
                (= 0x8005 tag)
                (if (ids id)
                  (cond-> object (not-any? order-review? children) (update :children conj marker))
                  (update object :children #(into [] (remove order-review?) %)))
                (seq children) (update object :children #(mapv visit %))
                :else object))]
      (if (or (seq ids) (some order-review? (source/objects tree))) (visit tree) tree))))

(defn- read-circle-face [document colors graphics {:keys [face bonds]}]
  (let [points (positions document face)
        matches (keep (fn [graphic] (when-let [radius (match-circle {:points points} graphic)] [graphic radius]))
                      graphics)]
    (when (= 1 (count matches))
      (let [[graphic radius] (first matches)
            stroke (get colors (native-number graphic 0x301))
            bond-colors (into #{} (map (fn [id] (:color (drawing/style document (get-in document [:bonds id]))))) bonds)
            width (some-> (get-in graphic [:properties 0x807]) cdx/read-coordinate)]
        {:bonds bonds :graphic (:id graphic)
         :style (cond-> {:radius-ratio (/ radius (aromatic/mean-edge-length points))}
                  (and stroke (not= #{stroke} bond-colors)) (assoc :color stroke)
                  (and width (pos? width)) (assoc :line-width width))}))))

(defn- alternate-native-ring [document {:keys [edges system]}]
  (let [{:keys [boundary bonds]} system
        nitrogen (pyrrole-nitrogen document boundary)
        double? (if nitrogen
                  (let [index (first (keep-indexed #(when (= nitrogen %2) %1) boundary))]
                    #(#{1 3} (mod (- % index) 5)))
                  odd?)
        ;; The verified two-hexagon fusion has an even perimeter and a single shared edge.
        orders (into (zipmap bonds (repeat 1))
                     (keep-indexed (fn [i id] (when (double? i) [id 2])) edges))]
    (reduce-kv #(assoc-in %1 [:bonds %2 :order] %3) document orders)))

(defn read-circles [tree document colors]
  (let [matches (for [fragment (source/objects tree) :when (= 0x8003 (:tag fragment))
                      {:keys [system] :as ring} (fragment-rings document fragment)
                      :let [faces (drawing/aromatic-face-bonds document system)
                            marks (mapv (partial read-circle-face document colors (:children fragment)) faces)]
                      :when (and (seq marks) (every? some? marks) (apply distinct? (map :graphic marks)))]
                  (assoc ring :marks marks
                         :system (if (:fused? system)
                                   (assoc system :face-styles (into {} (map (juxt :bonds :style)) marks))
                                   (assoc system :circle-style (:style (first marks))))))
        ;; Keep native 1.5 orders in the source tree and alternate the editable graph.
        document (reduce alternate-native-ring document matches)
        entries (mapv (fn [{:keys [system]}]
                        (let [atoms (vec (sort (m/component document (first (:boundary system)))))]
                          {:atoms atoms :signature (m/aromatic-signature document atoms) :systems [system]})) matches)]
    {:document (cond-> document (seq entries) (assoc :aromatic entries))
     :graphics (into {} (map (juxt :bonds :graphic)) (mapcat :marks matches))}))

(defn visible-systems [document]
  (for [system (mapcat :systems (m/current-aromatic document))
        :let [faces (drawing/aromatic-circles document system)] :when (seq faces)]
    (assoc system :circles faces)))

(defn- verified-pyrrole? [document {:keys [boundary shape]}]
  (when (pyrrole-nitrogen document boundary)
    (let [{:keys [cx cy r]} shape
          edges (aromatic/paired (positions document boundary))
          lengths (map #(apply v/distance %) edges)
          clearances (map (fn [[a b]] (v/distance-line-section a b [cx cy])) edges)]
      (and (> (apply min lengths) (* 0.995 (apply max lengths)))
           ;; Native probes used the reference bond length and a 7 pt circle.
           (every? #(< 14.35 % 14.45) lengths)
           (< 6.95 r 7.05)
           (> (apply min clearances) (* 0.995 (apply max clearances)))))))

(defn- verified-six-membered-circle? [document {:keys [boundary shape]}]
  (let [{:keys [cx cy r]} shape
        points (positions document boundary)
        edges (aromatic/paired points)
        lengths (map #(apply v/distance %) edges)
        clearances (map (fn [[a b]] (v/distance-line-section a b [cx cy])) edges)]
    ;; A larger centred circle is required for native aromatic orders to survive
    ;; translation and rotation at the reference scale, especially at a seam.
    (and (= 6 (count boundary)) (< 7.995 r 8.325)
         (every? #(< 14.385 % 14.415) lengths)
         (< (v/distance (aromatic/center points) [cx cy]) 0.01)
         (> (apply min clearances) (* 0.998 (apply max clearances))))))

(defn- source-circle-offset [document baseline {:keys [boundary bonds shape]} original]
  ;; A rigid translation preserves the ring and the orientation of the
  ;; native oval. Rotation, scaling and an edited pi system can change
  ;; the way ChemDraw interprets this artwork.
  (when (and original baseline)
    (let [signature #(m/aromatic-signature (update % :bonds select-keys bonds) boundary)
          before (positions baseline boundary)
          after (positions document boundary)]
      (when (and (every? some? before)
                 (= (signature baseline) (signature document)))
        (let [offset (v/displacement (first before) (first after))]
          (when (every? #(< % 1e-14) (map #(v/distance-squared (v/translate %1 offset) %2) before after))
            (when-let [radius (match-circle {:points before} original)]
              (when (and (< (abs (- radius (:r shape))) 0.01)
                         (< (v/distance (v/translate (native-point3 original 0x20d) offset) [(:cx shape) (:cy shape)]) 0.01))
                offset))))))))

(defn- circle-object [id attrs color-id original retain-geometry?]
  (let [{:keys [cx cy r stroke stroke-width]} attrs
        origin [cx cy] major [(- cx r) cy] minor [cx (- cy r)]
        properties (cond-> {0x301 (cdx/bytes (color-id stroke) 2) 0x807 (cdx/coordinate stroke-width)}
                     (not retain-geometry?)
                     (assoc 0xa00 [4 0] 0xa04 [1 0] 0x204 (into (cdx/point major) (cdx/point origin))
                            0x20d (point3 origin) 0x20e (point3 major) 0x20f (point3 minor)))]
    (-> (or original {:tag 0x8007 :id id :children []})
        (update :properties merge properties)
        (dissoc :xml-index))))

(def tag-prefix "/molsketch/aromatic-presentation/")
(def ^:private hidden-prefix "/molsketch/aromatic-hidden/1/")
(def ^:private face-prefix "/molsketch/aromatic-face/1/")
(def ^:private bond-prefixes (mapv text/utf8 [tag-prefix hidden-prefix]))
(def ^:private face-prefix-bytes (text/utf8 face-prefix))

(defn tag-name? [name]
  (or (= order-review-tag name) (some #(str/starts-with? name %) [tag-prefix hidden-prefix face-prefix])))
(defn- starts-with-bytes? [data prefix] (= prefix (vec (take (count prefix) data))))
(defn- bond-prefix [data] (some #(when (starts-with-bytes? data %) %) bond-prefixes))
(defn- face-bytes? [data] (starts-with-bytes? data face-prefix-bytes))
(defn tag-bytes? [data] (or (= order-review-bytes data) (bond-prefix data) (face-bytes? data)))

(defn depiction-tag? [object]
  (let [bytes (get-in object [:properties 0x8])]
    (and (= 0x8011 (:tag object)) (or (bond-prefix bytes) (face-bytes? bytes)))))

(defn fallback-bond? [bond]
  (some #(and (= 0x8011 (:tag %)) (= (first bond-prefixes) (bond-prefix (get-in % [:properties 0x8]))))
        (:children bond)))

(defn- style-tag [prefix style]
  (let [{:keys [radius-ratio line-width color]} style]
    {:tag 0x8011 :id 0 :children []
     :properties {0x8 (text/utf8 (str prefix radius-ratio "/" line-width "/" color))
                  0xd00 [3 0] 0xd04 [1]}}))

(defn- parse-style [suffix]
  (when-let [[_ radius width color] (re-matches #"([0-9e.+-]*)/([0-9e.+-]*)/(#[0-9a-fA-F]{6}|)" suffix)]
    (let [positive #(let [n (js/Number %)] (when (and (js/Number.isFinite n) (pos? n)) n))
          radius (positive radius) width (positive width)]
      (cond-> {} radius (assoc :radius-ratio radius) width (assoc :line-width width)
        (seq color) (assoc :color color)))))

(defn- tag-presentation [object]
  (when (= 0x8011 (:tag object))
    (let [data (get-in object [:properties 0x8])]
      (when-let [prefix (bond-prefix data)]
        (when-let [style (parse-style (apply str (map char (drop (count prefix) data))))]
          {:style style :hidden? (= prefix (second bond-prefixes))})))))

(defn- face-tag-style [object]
  (let [data (get-in object [:properties 0x8])]
    (when (and (= 0x8011 (:tag object)) (face-bytes? data))
      (let [suffix (apply str (map char (drop (count face-prefix-bytes) data)))
            [_ id profile] (re-matches #"([0-9]+)/(.*)" suffix)
            style (some-> profile parse-style)]
        (when (and id (seq style)) [id style])))))

(defn face-styles [bonds]
  (let [groups (reduce (fn [result {:keys [id children]}]
                         (reduce #(update %1 %2 (fnil conj #{}) id) result (keep face-tag-style children)))
                       {} bonds)]
    (into {}
          (keep (fn [[bonds styles]]
                  (when (and (>= (count bonds) 3) (= 1 (count styles)))
                    [bonds (second (ffirst styles))])))
          (group-by val groups))))

(defn- source-bonds [document]
  (let [tree (get-in document [:cdx-source :tree])]
    (keep (fn [[id {:keys [cdx-path]}]]
            (when cdx-path (assoc (get-in tree cdx-path) :id id)))
          (:bonds document))))

(defn marked-face-styles [document]
  (face-styles (source-bonds document)))

(defn- face-tags [systems]
  (let [profiles (sort-by (comp vec sort key) (mapcat :face-styles systems))]
    (reduce (fn [by-bond [index [bonds style]]]
              (let [tag (style-tag (str face-prefix index "/") style)]
                (reduce #(update %1 %2 (fnil conj []) tag) by-bond bonds)))
            {} (map-indexed vector profiles))))

(defn bond-presentations [bonds]
  (into {} (keep (fn [{:keys [id children]}]
                   (let [presentations (distinct (keep tag-presentation children))]
                     (when (= 1 (count presentations)) [id (first presentations)]))))
        bonds))

(defn marked-bond-presentations [document]
  (let [native-bonds (into #{} cat (keys (get-in document [:cdx-source :aromatic-graphics])))]
    (bond-presentations (remove (comp native-bonds :id) (source-bonds document)))))

(defn- bond-tags [prefix systems]
  (into {} (mapcat (fn [{:keys [bonds circle-style]}]
                    (let [tag (style-tag prefix circle-style)]
                      (map #(vector % tag) bonds)))) systems))

(defn abbreviation-markers [abbreviation]
  (let [systems (mapcat :systems (m/aromatic-entries abbreviation))
        {hidden true visible false} (group-by (comp boolean :hidden?) systems)
        faces (face-tags systems)]
    (merge-with into
                (update-vals (into (bond-tags hidden-prefix hidden) (bond-tags tag-prefix visible)) vector)
                faces)))

(defn- native-face [document baseline old-graphics source-graphics {:keys [face bonds shape]}]
  (let [ring {:boundary face :bonds bonds :shape (second shape)}
        original (source-graphics (get old-graphics bonds))
        offset (source-circle-offset document baseline ring original)]
    (when (or offset (verified-pyrrole? document ring) (verified-six-membered-circle? document ring))
      (assoc ring :original (cond-> original (and offset (some #(not (zero? %)) offset)) (source/translate-tree offset))
             :retain-geometry? (some? offset)))))

(defn write-circles [tree document color-id old-graphics baseline]
  (let [systems (vec (visible-systems document))
        hidden (filter :hidden? (mapcat :systems (m/aromatic-entries document)))
        fragments (for [fragment (source/objects tree) :when (= 0x8003 (:tag fragment))]
                    [(:id fragment) (set (keep #(when (= 0x8005 (:tag %)) (:id %)) (:children fragment)))])
        old-ids (set (vals old-graphics))
        source-graphics (into {} (keep #(when (old-ids (:id %)) [(:id %) %])) (source/objects tree))
        native-systems (for [{:keys [bonds circles] :as system} systems
                             :when (or (supported-ring? document system) (carbon-fusion? document system))
                             :let [parent (some (fn [[id ids]] (when (set/subset? bonds ids) id)) fragments)
                                   marks (when parent
                                           (mapv (partial native-face document baseline old-graphics source-graphics) circles))]
                             :when (and (seq marks) (every? some? marks))]
                         (assoc system :marks (mapv #(assoc % :parent parent) marks)))
        placements (mapcat :marks native-systems)
        drawn (set (map :bonds native-systems))
        fallback (bond-tags tag-prefix (remove #(drawn (:bonds %)) systems))
        markers (into (bond-tags hidden-prefix hidden) fallback)
        faces (face-tags (concat systems hidden))
        next-id (atom (source/maximum-id tree))
        written (volatile! {})
        exported (into #{} (mapcat :bonds) placements)
        former (into #{} cat (keys old-graphics))
        circles (group-by :parent placements)]
    (letfn [(visit [object]
              (let [id (:id object)
                    visible-bond? (and (= 0x8005 (:tag object)) (contains? (:bonds document) id))
                    children (into (into [] (comp (remove #(or (old-ids (:id %))
                                                               (and visible-bond? (depiction-tag? %))))
                                                  (map visit)) (:children object))
                                   (map (fn [{:keys [bonds shape original retain-geometry?]}]
                                          (let [id (or (:id original) (swap! next-id inc))]
                                            (vswap! written assoc bonds id)
                                            (circle-object id shape color-id original retain-geometry?))))
                                   (circles id))]
                (cond-> (assoc object :children children)
                  (and (= 0x8005 (:tag object)) (markers id)) (update :children into (cons (markers id) (faces id)))
                  (and (= 0x8005 (:tag object)) (former id) (not (exported id)))
                  (assoc-in [:properties 0x600] (cdx/bytes (get {1 1 1.5 128 2 2 3 4} (get-in document [:bonds id :order] 1) 1) 2))
                  (and (= 0x8005 (:tag object)) (exported id))
                  (update :properties #(assoc (dissoc % 0x602 0x603) 0x600 [128 0])))))]
      (cond-> (dissoc (if (or (seq systems) (seq markers) (seq old-ids) (some depiction-tag? (source/objects tree)))
                        (visit tree) tree) :aromatic-omissions :written-aromatic-circles)
        (seq fallback) (assoc :aromatic-omissions true)
        (seq @written) (assoc :written-aromatic-circles @written)))))
