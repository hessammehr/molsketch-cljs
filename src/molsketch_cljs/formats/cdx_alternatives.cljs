(ns molsketch-cljs.formats.cdx-alternatives
  (:require [clojure.set :as set]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml-schema :as schema]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def frame-tags [0xb00 0xb01])

(defn- group-title [object]
  (when (= 0x800a (:tag object))
    (first (filter #(= 0x8006 (:tag %)) (:children object)))))

(defn- frame-properties [frames]
  (zipmap frame-tags (map #(into [] (mapcat cdx/point) (partition 2 %)) frames)))

(defn- rectangle [bytes]
  (when (= 16 (count bytes))
    (let [[l t r b] (into (cdx/read-point (subvec bytes 0 8)) (cdx/read-point (subvec bytes 8 16)))]
      (when (and (< l r) (< t b)) [l t r b]))))

(defn- default-frames [document {:keys [title items]}]
  (let [content (disj items title)
        [l t r b] (drawing/bounds document [] [(second title)])
        [bl bt br bb] (drawing/bounds document (m/selection-nodes document content)
                                     (keep (fn [[kind id]] (when (= :objects kind) id)) content))
        left (- (min l bl) 5) right (+ (max r br) 5) seam (+ b 4)]
    [[left (- t 4) right seam] [left seam right (+ (max bb bt (+ seam 8)) 5)]]))

(defn- definition-geometry [document colors {:keys [title] :as definition} group tree]
  (if-not title definition
    (let [label (get-in document title)
          native-pos (or (some-> (get-in tree (into (:cdx-path label) [:properties 0x200])) cdx/read-point) (:pos label))
          properties (:properties group)
          frames (mapv #(rectangle (properties %)) frame-tags)
          fallback (when (some nil? frames) (default-frames document definition))]
      (assoc definition
             :frames (mapv (fn [i frame]
                             (if frame (v/offset-box frame (v/invert native-pos))
                                 (v/offset-box (fallback i) (v/invert (:pos label)))))
                           (range) frames)
             :style (cond-> {}
                      (properties 0x301) (assoc :color (get colors (cdx/integer (properties 0x301) false)))
                      (properties 0x807) (assoc :line-width (cdx/read-coordinate (properties 0x807))))))))

(defn read-definitions [tree document]
  (let [groups (into (sorted-map) (keep #(when (= 0x800a (:tag %)) [(:id %) %])) (source/objects tree))]
    (if (empty? groups)
      document
      (let [empty-definitions (update-vals groups (constantly {:items #{} :queries #{}}))
            [definitions ports] (reduce
                                 (fn [[definitions ports] [kind id :as item]]
                                   (let [path (:cdx-path (get-in document item))
                                         object (get-in tree path)
                                         ancestors (take-while seq (iterate #(subvec % 0 (- (count %) 2)) path))
                                         owner (some #(let [object (get-in tree %)]
                                                        (when (= 0x800a (:tag object)) (:id object))) ancestors)
                                         props (:properties object)
                                         atom-type (when (= kind :nodes) (cdx/integer (get props 0x400 []) false))
                                         link (when (and (= 9 atom-type) (get props 0x434)) (cdx/integer (props 0x434) false))
                                         title? (and owner (= kind :objects)
                                                     (identical? object (first (filter #(= 0x8006 (:tag %)) (:children (groups owner))))))]
                                     [(cond-> definitions
                                        owner (update-in [owner :items] conj item)
                                        title? (assoc-in [owner :title] item)
                                        (groups link) (update-in [link :queries] conj id))
                                      (cond-> ports
                                        (and owner (= 12 atom-type)) (assoc id (cdx/integer (get props 0x44b [0]) false)))]))
                                 [empty-definitions {}] (m/all-items document))
            document (reduce-kv #(assoc-in %1 [:nodes %2 :attachment-point] %3) document ports)
            colors (source/palette tree)
            visible (into [] (keep (fn [[id definition]]
                                     (when (seq (:items definition)) (definition-geometry document colors definition (groups id) tree))))
                          definitions)]
        (cond-> document (seq visible) (assoc :alternative-definitions visible))))))

(defn project-legacy-properties [object]
  ;; Older editable SVGs and drawings kept these XML attributes only as text.
  (let [tags (case (:tag object) 0x800a [0xb00 0xb01 0xb02] 0x8004 [0x44b] nil)
        attrs (get-in object [:xml :attrs])
        properties (into {} (keep (fn [tag]
                                    (let [[_ name :as entry] (schema/by-tag tag)]
                                      (when-let [value (and (not (contains? (:properties object) tag)) (get attrs name))]
                                        (try [tag (schema/encode entry value)]
                                             (catch :default _ nil)))))) tags)]
    (cond-> object
      (seq properties) (-> (update :properties merge properties)
                           (update-in [:xml :properties] merge properties))
      (seq (:children object)) (update :children #(mapv project-legacy-properties %)))))

(defn write-frames [tree baseline document]
  (if-not (seq (:alternative-definitions document)) tree
    (let [before (into {} (map (juxt :title #(m/alternative-frames baseline %))) (:alternative-definitions baseline))
          changed (into {} (keep (fn [{:keys [title] :as definition}]
                                  (let [frames (m/alternative-frames document definition)]
                                    (when (and title (seq frames) (not= frames (before title)))
                                      [(second title) frames])))) (:alternative-definitions document))]
      (letfn [(visit [object]
                (let [frames (changed (:id (group-title object)))]
                  (cond-> object
                    (seq (:children object)) (update :children #(mapv visit %))
                    frames
                    (update :properties (fn [props]
                                          (merge (dissoc props 0x204) (frame-properties frames)))))))]
        (if (seq changed) (visit tree) tree)))))

(defn- fragment-atoms [object]
  (into #{} (keep #(when (= 0x8004 (:tag %)) (:id %))) (:children object)))

(defn- add-definition [tree document id {:keys [title items] :as definition}]
  (let [seeds (m/selection-nodes document items)
        atoms (into #{} (mapcat #(m/component document %)) seeds)
        ports (filter #(m/attachment-point? (get-in document [:nodes %])) atoms)
        components (set (map #(m/component document %) ports))
        title-id (second title)
        pages (filter #(= 0x8001 (:tag %)) (:children tree))
        scene (mapcat :children pages)
        label (some #(when (and (= 0x8006 (:tag %)) (= title-id (:id %))) %) scene)
        candidates (filter #(and (= 0x8003 (:tag %)) (some atoms (fragment-atoms %))) scene)
        home (some #(when (some #{(first candidates)} (:children %)) (:id %)) pages)]
    (when-not (and label home (= (count ports) (count components) (count candidates))
                   (<= 2 (count ports)) (= components (set (map fragment-atoms candidates)))
                   (= atoms (reduce set/union components))
                   (some #(and (= home (:id %)) (every? (set (:children %)) candidates)) pages))
      (throw (ex-info "An R-group needs separate alternatives on one page, each with one attachment point"
                      {:title title-id})))
    (let [moved (into #{label} candidates)
          group {:tag 0x800a :id id
                 :properties (assoc (frame-properties (m/alternative-frames document definition)) 0xb02 [1 0])
                 :children (mapv #(dissoc % :xml-index) (conj (vec candidates) label))}]
      (update tree :children
              (fn [pages]
                (mapv (fn [page]
                        (cond-> page
                          (= 0x8001 (:tag page)) (update :children #(filterv (complement moved) %))
                          (= home (:id page)) (update :children conj group))) pages))))))

(defn write-definitions [tree document]
  (if-not (seq (:alternative-definitions document)) tree
    (let [existing (into {} (keep #(when-let [title (group-title %)] [(:id title) (:id %)])) (source/objects tree))
          [tree links] (reduce (fn [[tree links] {:keys [title queries] :as definition}]
                                 (if-not (and title (get-in document title)) [tree links]
                                   (if-let [id (existing (second title))]
                                     [tree (into links (map #(vector % id)) queries)]
                                     (let [id (max (m/next-id document) (inc (source/maximum-id tree)))]
                                       [(add-definition tree document id definition)
                                        (into links (map #(vector % id)) queries)]))))
                               [tree {}] (:alternative-definitions document))]
      (letfn [(visit [{:keys [id tag children] :as object}]
                (let [group (when (and (= 0x8004 tag) (not (get-in document [:nodes id :replace-source-atom?])))
                              (some-> (links id) (cdx/bytes 4)))
                      properties (:properties object)]
                  (cond-> object
                    (and group (not= [[9 0] group] [(properties 0x400) (properties 0x434)]))
                    (assoc :properties (assoc (dissoc properties 0x402 0x433) 0x400 [9 0] 0x434 group))
                    (seq children) (update :children #(mapv visit %)))))]
        (visit tree)))))
