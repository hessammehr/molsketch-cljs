(ns molsketch-cljs.formats.cdx-aromatic
  "Convert between an editable six-membered aromatic ring and ChemDraw's circle encoding."
  (:require [clojure.set :as set]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn supported-ring? [document {:keys [boundary bonds fused?]}]
  (and (not fused?) (= 6 (count boundary) (count bonds))
       (every? (fn [id]
                 (let [{:keys [elem charge hydrogen-count radical abbreviation]} (get-in document [:nodes id])]
                   (and (zero? (or charge 0)) (nil? radical) (nil? abbreviation)
                        (case (or elem :C)
                          :C true
                          :N (and (zero? (or hydrogen-count 0)) (= 2 (count (m/neighbours document id))))
                          false)))) boundary)
       (every? (fn [id]
                 (let [bond (get-in document [:bonds id])]
                   (and (#{1 1.5 2} (:order bond 1)) (= :solid (:display bond :solid))
                        (not= :dash (:display2 bond))))) bonds)))

(defn positions [document boundary] (mapv #(get-in document [:nodes % :pos]) boundary))

(defn native-number [object tag]
  (when-let [data (get-in object [:properties tag])] (cdx/integer data false)))

(defn native-point3 [object tag]
  (let [data (get-in object [:properties tag])]
    (when (= 12 (count data))
      [(cdx/read-coordinate (subvec data 0 4)) (cdx/read-coordinate (subvec data 4 8))])))

(defn point3 [[x y]]
  (vec (concat (cdx/coordinate x) (cdx/coordinate y) [0 0 0 0])))

(defn fragment-rings [document fragment]
  (let [bonds (into {} (keep (fn [{:keys [id tag]}]
                               (let [bond (get-in document [:bonds id])]
                                 (when (and (= tag 0x8005) (= 1.5 (:order bond))) [id bond]))))
                    (:children fragment))
        nodes (select-keys (:nodes document) (into #{} (mapcat :nodes) (vals bonds)))]
    (for [atoms (m/components {:nodes nodes :bonds bonds})
          :let [edges (into {} (keep (fn [[id bond]]
                                      (when (every? atoms (:nodes bond)) [(:nodes bond) id]))) bonds)
                boundary (aromatic/simple-cycle (keys edges))
                system {:boundary boundary :bonds (set (vals edges)) :seams #{} :fused? false}]
          :when (supported-ring? document system)]
      {:atoms (vec (sort atoms)) :system system :edges (mapv edges (aromatic/edges boundary))
       :points (positions document boundary)})))

(defn match-circle [{:keys [points]} graphic]
  (when (and (= 0x8007 (:tag graphic)) (= 4 (native-number graphic 0xa00))
             (= 1 (native-number graphic 0xa04)) (nil? (native-number graphic 0x13)))
    (let [origin (native-point3 graphic 0x20d)
          major (native-point3 graphic 0x20e)]
      (when (and origin major (every? some? points) (< (v/distance origin (aromatic/center points)) 0.03))
        (let [radius (v/distance origin major)
              clearance (apply min (map (fn [[a b]] (v/distance-line-section a b origin)) (aromatic/paired points)))]
          (when (< 0 radius clearance) radius))))))

(defn read-circles [tree document colors]
  (let [matches (for [fragment (source/objects tree) :when (= 0x8003 (:tag fragment))
                      {:keys [points system] :as ring} (fragment-rings document fragment)
                      :let [graphics (keep (fn [graphic] (when-let [radius (match-circle ring graphic)] [graphic radius]))
                                           (:children fragment))]
                      :when (= 1 (count graphics))
                      :let [[graphic radius] (first graphics)
                            stroke (get colors (native-number graphic 0x301))
                            bond-colors (into #{} (map (fn [id] (:color (drawing/style document (get-in document [:bonds id]))))) (:bonds system))
                            width (some-> (get-in graphic [:properties 0x807]) cdx/read-coordinate)]]
                  (assoc ring :graphic (:id graphic)
                         :system (assoc system :circle-style
                                        (cond-> {:radius-ratio (/ radius (aromatic/mean-edge-length points))}
                                          (and stroke (not= #{stroke} bond-colors)) (assoc :color stroke)
                                          (and width (pos? width)) (assoc :line-width width)))))
        ;; A centred neutral C/N six-cycle has a valid alternating form.
        ;; Keep the exact native 1.5 orders in the untouched source tree.
        document (reduce (fn [doc {:keys [edges]}]
                           (reduce-kv (fn [doc i id] (assoc-in doc [:bonds id :order] (if (even? i) 1 2)))
                                      doc edges)) document matches)
        entries (mapv (fn [{:keys [atoms system]}]
                        {:atoms atoms :signature (m/aromatic-signature document atoms) :systems [system]}) matches)]
    {:document (cond-> document (seq entries) (assoc :aromatic entries))
     :graphics (into {} (map (fn [{:keys [system graphic]}] [(:bonds system) graphic])) matches)}))

(defn visible-systems [document]
  (for [system (mapcat :systems (m/current-aromatic document))
        :let [[tag attrs] (drawing/delocalized-shape document system)] :when tag]
    (assoc system :shape (when (= tag :circle) attrs))))

(defn exportable? [document {:keys [boundary shape] :as system}]
  (and shape (supported-ring? document system)
       (let [{:keys [cx cy r]} shape
             midpoints (map (fn [[a b]] (v/scale (v/translate a b) 0.5))
                            (aromatic/paired (positions document boundary)))]
         ;; ChemDraw assigns aromatic order geometrically. A smaller circle
         ;; can remain visible while its surrounding bonds become single.
         (>= r (* 0.54 (apply max (map #(v/distance [cx cy] %) midpoints)))))))

(defn circle-object [id attrs color-id original]
  (let [{:keys [cx cy r stroke stroke-width]} attrs
        origin [cx cy] major [(- cx r) cy] minor [cx (- cy r)]
        properties {0x204 (into (cdx/point major) (cdx/point origin))
                    0xa00 [4 0] 0xa04 [1 0] 0x301 (cdx/bytes (color-id stroke) 2)
                    0x807 (cdx/coordinate stroke-width)
                    0x20d (point3 origin) 0x20e (point3 major) 0x20f (point3 minor)}]
    (-> (or original {:tag 0x8007 :id id :children []})
        (update :properties merge properties)
        (dissoc :xml-index))))

(defn write-circles [tree document color-id old-graphics]
  (let [systems (visible-systems document)
        fragments (for [fragment (source/objects tree) :when (= 0x8003 (:tag fragment))]
                    [(:id fragment) (set (keep #(when (= 0x8005 (:tag %)) (:id %)) (:children fragment)))])
        placements (for [{:keys [bonds] :as system} systems :when (exportable? document system)
                         :let [parent (some (fn [[id ids]] (when (set/subset? bonds ids) id)) fragments)] :when parent]
                     (assoc system :parent parent))
        old-ids (set (vals old-graphics))
        source-graphics (into {} (keep #(when (old-ids (:id %)) [(:id %) %])) (source/objects tree))
        next-id (atom (source/maximum-id tree))
        exported (into #{} (mapcat :bonds) placements)
        former (into #{} cat (keys old-graphics))
        circles (group-by :parent placements)]
    (letfn [(visit [object]
              (let [id (:id object)
                    children (into (into [] (comp (remove #(old-ids (:id %))) (map visit)) (:children object))
                                   (map (fn [{:keys [bonds shape]}]
                                          (let [old-id (get old-graphics bonds)]
                                            (circle-object (or old-id (swap! next-id inc)) shape color-id (source-graphics old-id)))))
                                   (circles id))]
                (cond-> (assoc object :children children)
                  (and (= 0x8005 (:tag object)) (former id) (not (exported id)))
                  (assoc-in [:properties 0x600] (cdx/bytes (get {1 1 1.5 128 2 2 3 4} (get-in document [:bonds id :order] 1) 1) 2))
                  (and (= 0x8005 (:tag object)) (exported id))
                  (update :properties #(assoc (dissoc % 0x602 0x603) 0x600 [128 0])))))]
      (cond-> (if (or (seq placements) (seq old-ids)) (visit tree) tree)
        (< (count placements) (count systems)) (assoc :aromatic-omissions true)))))
