(ns molsketch-cljs.formats.cdx-source
  "Source-tree operations for selection and composition; no editor or UI state."
  (:require [clojure.set :as set]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]))

(defn objects [tree] (tree-seq #(seq (:children %)) :children tree))
(defn maximum-id [tree] (reduce max 0 (map :id (objects tree))))

;; These values contain object identifiers, not arbitrary integers. Font and
;; palette indexes use separate tables and must never be remapped as objects.
(def scalar-references #{0x12 0x13 0x434 0x604 0x605 0xa2b 0xa2c 0xa2d 0xbb1})
(def list-references #{0x431 0x505 0x60b 0x60e 0xa27 0xb82
                       0xc00 0xc01 0xc02 0xc03 0xc04 0xc05 0xc06 0xc07 0xc08})
(defn reference-property? [tag] (or (scalar-references tag) (list-references tag) (#{0xe 0x432} tag)))
(defn map-references [tag data f]
  (cond
    (scalar-references tag) (when-let [id (f (cdx/integer data false))] (cdx/bytes id 4))
    (= tag 0xe) (vec (mapcat (fn [entry]
                              (when-let [id (f (cdx/integer (vec (take 4 entry)) false))]
                                (concat (cdx/bytes id 4) (drop 4 entry)))) (partition 6 data)))
    :else (let [ids (keep #(f (cdx/integer (vec %) false)) (partition 4 (if (= tag 0x432) (drop 2 data) data)))]
            (vec (concat (when (= tag 0x432) (cdx/bytes (count ids) 2)) (mapcat #(cdx/bytes % 4) ids))))))
(defn references [object]
  (mapcat (fn [[tag data]]
            (cond
              (scalar-references tag) [(cdx/integer data false)]
              (= tag 0xe) (map #(cdx/integer (vec (take 4 %)) false) (partition 6 data))
              (reference-property? tag) (map #(cdx/integer (vec %) false)
                                             (partition 4 (if (= tag 0x432) (drop 2 data) data)))))
          (:properties object)))

(def chemical-property-tag 0x8020)

(defn chemical-property? [{:keys [tag properties xml]}]
  ;; ChemDraw 18 uses the same tag as Border for its analysis records.
  (or (= tag 0x8026)
      (and (= tag chemical-property-tag)
           (or (= "chemicalproperty" (:name xml)) (some properties [0xbb0 0xbb1 0xbb2])))))

(defn- definition-dependencies [{:keys [tag] :as object}]
  (when (or (#{0x8021 0x8022} tag) (chemical-property? object))
    (remove zero? (references (update object :properties select-keys [0xb82 0xbb1])))))

(defn definition-warnings [tree]
  (when (:omitted-native-definitions? tree)
    ["Some ChemDraw geometry, constraints or chemical properties were omitted because their basis objects or display are missing."]))

(defn replace-reference [tree from to]
  (let [replace-id #(if (= from %) to %)]
    (letfn [(visit [object]
              (-> object
                  (update :properties #(reduce-kv (fn [props tag data]
                                                   (if (reference-property? tag)
                                                     (assoc props tag (map-references tag data replace-id)) props)) % %))
                  (update :children #(mapv visit %))))]
      (visit tree))))

(defn superseded-graphic? [{:keys [tag properties]}]
  ;; The SDK lists 0x12, while modern ChemDraw files also use 0x13.
  (and (= tag 0x8007) (or (contains? properties 0x12) (contains? properties 0x13))))

(defn plus-symbol? [{:keys [tag properties] :as object}]
  (and (= tag 0x8007) (not (superseded-graphic? object))
       (not (seq (get properties 0xe)))
       (= 7 (cdx/integer (get properties 0xa00 [0]) false))
       (= 8 (cdx/integer (get properties 0xa07 [0]) false))))

(defn line-graphic? [{:keys [tag properties] :as object}]
  (and (= tag 0x8007) (not (superseded-graphic? object))
       (not (seq (get properties 0xe)))
       (= 1 (cdx/integer (get properties 0xa00 [0]) false))
       (zero? (cdx/integer (get properties 0xa02 [0]) false))))

(defn bracket-graphic? [object]
  (and (= 0x8007 (:tag object))
       (= 6 (cdx/integer (get-in object [:properties 0xa00] [0]) false))))

(defn shape-type [{:keys [tag properties]}]
  (when (= tag 0x8007)
    (get {3 :rectangle 4 :oval} (cdx/integer (get properties 0xa00 [0]) false))))

(defn visible-kind [object]
  (case (:tag object)
    0x8004 :nodes
    0x8005 :bonds
    (0x8006 0x8008 0x8021 0x8027) :objects
    0x8007 (when (or (plus-symbol? object) (line-graphic? object)
                   (bracket-graphic? object) (shape-type object)) :objects)
    nil))

(defn bracket-members [group]
  (mapv #(cdx/integer (vec %) false) (partition 4 (get-in group [:properties 0xa27]))))

(defn bracket-graphics [tree]
  (into #{} (keep (fn [object]
                   (when (= 0x8018 (:tag object))
                     (when-let [data (get-in object [:properties 0xa2b])]
                       (let [id (cdx/integer data false)]
                         (when (pos? id) id)))))) (objects tree)))

(def bracket-parts #{0x8017 0x8018 0x8019})

(defn- cut-tetrahedral-order? [{:keys [tag properties]} retained]
  (and (= 0x8004 tag)
       (< (count (retained 0x431)) (count (properties 0x431)))
       (#{0 1} (cdx/integer (get properties 0x400 [0]) false))
       (= 7 (cdx/integer (get properties 0x430 [0]) false))))

(def ^:private provenance-fields
  {0x1 "CreationUserName" 0x2 "CreationDate" 0x3 "CreationProgram"
   0x4 "ModificationUserName" 0x5 "ModificationDate" 0x6 "ModificationProgram"
   0x8 "Name" 0x9 "Comment"})

(defn- without-document-provenance [object]
  (cond-> (-> object
              (dissoc :xml-original :xml-surrounding)
              (update :properties #(apply dissoc % (keys provenance-fields))))
    (:xml object)
    (update :xml (fn [xml]
                   (-> xml
                       (update :attrs #(apply dissoc % (vals provenance-fields)))
                       (update :properties #(apply dissoc % (keys provenance-fields))))))))

(defn restrict-tree
  "Select visible source paths and their owned subtrees. Retain complete source
  contexts and referenced metadata. Modelled steps can have their roles patched."
  [tree baseline present partial? retained-steps]
  (let [original-paths (into {} (for [kind [:nodes :bonds :objects] [id entity] (kind baseline)
                                      :when (:cdx-path entity)] [(:cdx-path entity) [kind id]]))
        original-items (set (vals original-paths))
        paths (letfn [(visit [paths object path]
                       (let [kind (visible-kind object)
                             item [kind (:id object)]
                             paths (if (and (present item) (not (original-items item))) (assoc paths path item) paths)]
                         (reduce (fn [paths [i child]] (visit paths child (conj path :children i))) paths
                                 (map-indexed vector (:children object)))))]
                (visit original-paths tree []))
        items-below (reduce-kv (fn [index path item]
                                (reduce (fn [index n] (update index (subvec path 0 n) (fnil conj #{}) item))
                                        index (range (inc (count path))))) {} paths)
        below #(get items-below % #{})
        visible (set (vals paths))
        kept (set/intersection visible present)
        linked-graphics (bracket-graphics tree)
        incomplete (volatile! #{})
        omitted-definitions? (volatile! false)]
    (letfn [(slice [object path full?]
              (when object
                (let [descendants (below path) item (get paths path)
                      complete? (and (seq descendants) (set/subset? descendants kept))
                      retained? (seq (set/intersection descendants kept))
                      linked-graphic? (and (bracket-graphic? object) (linked-graphics (:id object)))
                      scoped-wrapper? (and partial? (#{0x8000 0x8001} (:tag object)))]
                  (when (and partial? retained? (not complete?))
                    (vswap! incomplete conj (:id object)))
                  (cond
                    item (when (kept item) object)
                    (and (seq descendants) (not retained?) (not linked-graphic?) (not (empty? path))) nil
                    (or (empty? path) retained? full? linked-graphic? (seq (mapcat references (objects object)))
                        (and (not partial?) (empty? descendants)))
                    (cond-> (update object :children
                                    #(vec (keep-indexed (fn [i child] (slice child (conj path :children i) (or complete? full?))) %)))
                      scoped-wrapper? without-document-provenance
                      (and (:xml object) partial?
                           (or scoped-wrapper?
                               (and (not full?) (not complete?) (not linked-graphic?) (not (bracket-parts (:tag object))))))
                      (update-in [:xml :children]
                                 #(filterv (fn [child] (or (contains? child :object)
                                                          (#{"fonttable" "colortable"} (:name child))))
                                           (filter map? %))))))))
            (clean [object ids graphics]
              (let [refs (remove zero? (references object))
                    missing (remove ids refs)
                    dependencies (definition-dependencies object)
                    cut-definition? (some #(or (not (ids %)) (@incomplete %)) dependencies)
                    properties (reduce-kv
                                (fn [props tag data]
                                  (if (reference-property? tag)
                                    (if-let [data (map-references tag data #(when (or (zero? %) (ids %)) %))]
                                      (assoc props tag data) props)
                                    (assoc props tag data))) {} (:properties object))
                    children (vec (keep #(clean % ids graphics) (:children object)))]
                (when (and cut-definition? (some ids dependencies))
                  (vreset! omitted-definitions? true))
                (when-not (or cut-definition?
                              (and (= 0x800e (:tag object)) (seq missing) (not (retained-steps (:id object))))
                              ;; A partially retained repeat would describe different chemistry.
                              (and (bracket-parts (:tag object))
                                   (or (seq missing) (not= (count children) (count (:children object)))))
                              (and (bracket-graphic? object) (linked-graphics (:id object)) (not (graphics (:id object))))
                              (and (#{0x800d 0x8002 0x8003} (:tag object)) (seq (:children object)) (empty? children))
                              (and (= 0x8007 (:tag object)) (seq refs) (empty? (filter ids refs))))
                  (let [properties (if (cut-tetrahedral-order? object properties)
                                     ;; A tetrahedral ordering records every ligand. A truncated list
                                     ;; no longer represents the source configuration.
                                     (dissoc properties 0x430 0x431 0x437 0x43b)
                                     properties)]
                    (assoc object :properties properties :children children)))))]
      (let [sliced (slice tree [] (not partial?))]
        ;; Removal of a step can invalidate its scheme, then a reference to that
        ;; scheme. Iterate to a fixed point rather than leaving dangling IDs.
        (loop [current sliced]
          (let [next (clean current (set (map :id (objects current))) (bracket-graphics current))]
            (if (= current next)
              (cond-> next @omitted-definitions? (assoc :omitted-native-definitions? true))
              (recur next))))))))

(def ^:private default-palette-entries [[255 255 255 255 255 255] [0 0 0 0 0 0]])

(defn- palette-entries [tree]
  (let [entries (mapv vec (partition 6 (drop 2 (get-in tree [:properties 0x300]))))]
    ;; The table starts at index 2. A missing background or foreground entry
    ;; still resolves to white or black, including when new colours are appended.
    (into entries (drop (count entries) default-palette-entries))))

(defn palette [tree]
  (into ["#000000" "#ffffff"]
        (for [rgb (palette-entries tree)]
          (str "#" (apply str (map (fn [pair]
                                    (.padStart (.toString (js/Math.round (/ (cdx/integer (vec pair) false) 257)) 16) 2 "0"))
                                  (partition 2 rgb)))))))

(defn- with-palette-entries [tree entries]
  (when (> (count entries) 65534)
    (throw (ex-info "The ChemDraw colour table is full" {})))
  (assoc-in tree [:properties 0x300] (into (cdx/bytes (count entries) 2) cat entries)))

(defn append-colors [tree colors]
  (with-palette-entries tree
    (into (palette-entries tree)
          (map (fn [color]
                 (into [] (mapcat #(cdx/bytes (* 257 (js/parseInt % 16)) 2)) (re-seq #".." (subs color 1)))))
          colors)))

(defn- xml-color-rows [tree]
  (let [rows (for [table (get-in tree [:xml :children]) :when (= "colortable" (:name table))
                   row (:children table) :when (= "color" (:name row))]
               row)]
    (into (:copied-xml-colors tree {}) (map-indexed #(vector (+ 2 %1) %2) rows))))

(defn merge-resources [target source]
  (let [fonts (text/read-fonts (get-in target [:properties 0x100]))
        [fonts font-ids] (reduce (fn [[fonts ids] [id font]]
                                  (let [existing (first (for [[i f] fonts :when (= (select-keys f [:name :charset])
                                                                                                (select-keys font [:name :charset]))] i))
                                        i (or existing (inc (reduce max 2 (keys fonts))))]
                                    [(assoc fonts i font) (assoc ids id i)]))
                                [fonts {}] (sort-by key (text/read-fonts (get-in source [:properties 0x100]))))
        target-colors (palette-entries target)
        source-colors (palette-entries source)
        colors (into target-colors (remove (set target-colors)) (distinct source-colors))
        ;; Palette entries start at index 2. Keep the reserved indices intact,
        ;; even when the same black or white appears explicitly in both tables.
        indices (into {} (reverse (map-indexed #(vector %2 (+ %1 2)) colors)))
        color-ids (into {0 0 1 1} (map-indexed #(vector (+ %1 2) (indices %2))) source-colors)
        first-added (+ 2 (count target-colors))
        xml-colors (into {} (for [[id row] (reverse (sort-by key (xml-color-rows source)))
                                  :let [new-id (color-ids id)]
                                  :when (and new-id (<= first-added new-id))]
                              [new-id row]))]
    {:tree (cond-> (assoc-in target [:properties 0x100] (text/write-fonts fonts))
             (not= target-colors colors) (with-palette-entries colors)
             (seq xml-colors) (update :copied-xml-colors merge xml-colors))
     :fonts font-ids :colors color-ids}))

(defn remap-text [data fonts colors]
  (let [n (when (<= 2 (count data)) (cdx/integer (subvec data 0 2) false))]
    (if (and n (<= (+ 2 (* n 10)) (count data)))
      (reduce (fn [data i]
                (reduce (fn [data [offset mapping]]
                          (let [p (+ 2 (* i 10) offset) old (cdx/integer (subvec data p (+ p 2)) false)]
                            (into (into (subvec data 0 p) (cdx/bytes (get mapping old old) 2)) (subvec data (+ p 2)))))
                        data [[2 fonts] [8 colors]])) data (range n))
      data)))

(defn translate [tag data offset & [check-range?]]
  (let [shift (fn [position]
                (let [shifted (mapv + position offset)]
                  (when (and check-range? (not (cdx/point-in-range? shifted)))
                    (throw (ex-info "The translated drawing exceeds ChemDraw's coordinate range. Use editable SVG." {})))
                  shifted))
        point #(cdx/point (shift (cdx/read-point %)))
        point3 #(vec (concat (mapcat cdx/coordinate (shift (mapv cdx/read-coordinate (mapv vec (take 2 (partition 4 %))))))
                             (drop 8 %)))]
    (cond (= tag 0x200) (point data)
          (#{0x201 0x207 0x208 0x20d 0x20e 0x20f} tag) (point3 data)
          (#{0x209 0x20a 0x20b 0x20c} tag) (point data)
          (#{0x204 0x206 0xb00 0xb01} tag) (vec (mapcat #(point (vec %)) (partition 8 data)))
          (= tag 0xa23) (vec (concat (take 2 data) (mapcat #(point (vec %)) (partition 8 (drop 2 data)))))
          (= tag 0xa2e) (vec (concat (take 2 data) (mapcat #(point3 (vec %)) (partition 12 (drop 2 data)))))
          :else data)))

(defn implicit-run-style? [{:keys [tag xml]}]
  (when (and (= tag 0x8006) xml)
    (let [runs (filter #(= "s" (:name %)) (:children xml))]
      (or (empty? runs)
          (some #(not-every? (:attrs %) ["font" "size" "face" "color"]) runs)))))

(defn- page-positioned? [properties]
  (= 3 (cdx/integer (get properties 0xd06 [0]) false)))

(defn translate-tree
  ([tree offset] (translate-tree tree offset false))
  ([tree offset whole-page?]
   (let [page-label? (and (= 0x8011 (:tag tree)) (page-positioned? (:properties tree)))]
     ;; A page-positioned label stays put when moving just its parent atom.
     (if (and page-label? (not whole-page?))
       tree
       (-> tree
           (update :properties #(reduce-kv (fn [properties tag data]
                                             (let [position-tag (if (and page-label? (= tag 0xd08) (= 8 (count data))) 0x200 tag)]
                                               (assoc properties tag (translate position-tag data offset whole-page?))))
                                           {} (or % {})))
           (update :children #(mapv (fn [child] (translate-tree child offset whole-page?)) %)))))))

(defn remap-tree
  "Remap source IDs/resources and every supported absolute position. Opaque data
  stays byte-for-byte; only declared reference properties are interpreted."
  [tree ids fonts colors offset stereo-groups style]
  (letfn [(visit [object]
              (let [id (get ids (:id object) (:id object))
                    local (cond-> (:properties object)
                            (and (= 0x8004 (:tag object)) (get-in object [:properties 0x439])
                                 (not (get-in object [:properties 0x43c])))
                            ;; The original document wrapper is dropped when fragments are combined.
                            (assoc 0x43c (get-in tree [:properties 0x43c] [0]))
                            (and (= 0x8005 (:tag object)) (get-in object [:properties 0x607])
                                 (not (get-in object [:properties 0x60f])))
                            (assoc 0x60f (get-in tree [:properties 0x60f] [1])))
                    ;; Preserve the imported defaults on the styled objects. ChemDraw
                    ;; does not apply these properties from a fragment container.
                    inherited (when (#{0x8004 0x8005 0x8007 0x8008 0x8021 0x8027} (:tag object))
                                (cond-> style
                                  (and (contains? local 0x804) (not (neg? (cdx/integer (local 0x804) true)))
                                       (not (contains? local 0x822))) (dissoc 0x822)))
                    properties (reduce-kv
                                (fn [props tag data]
                                  (assoc props tag
                                         (cond
                                           (reference-property? tag) (map-references tag data #(get ids % %))
                                           (#{0x301 0x302} tag) (cdx/bytes (get colors (cdx/integer data false) 0) 2)
                                           ;; ChemDraw text objects may carry a second styled string.
                                           ;; Its byte offsets and encoding can differ from 0x0700.
                                           (or (#{0x700 0xa2a} tag) (and (= tag 0x709) (= 0x8006 (:tag object))))
                                           (remap-text data fonts colors)
                                           (= tag 0x447) (cdx/bytes (get stereo-groups [(cdx/integer (get-in object [:properties 0x446] [0]) false)
                                                                                       (cdx/integer data false)] (cdx/integer data false)) 2)
                                           ;; Inserting a source displaces its page positions as a whole.
                                           (and (= tag 0xd08) (= 8 (count data)) (page-positioned? local))
                                           (translate 0x200 data offset)
                                           :else (translate tag data offset))))
                                {} (merge inherited local))]
                (cond-> (assoc object :id id :properties properties :children (mapv visit (:children object)))
                  (implicit-run-style? object) (assoc :materialize-runs? true)
                  (:xml object) (assoc-in [:xml :attrs "id"] (str id)))))]
    (visit tree)))

(defn stereo-group-map [target source]
  (let [groups (fn [tree] (set (for [o (objects tree)
                                    :let [kind (cdx/integer (get-in o [:properties 0x446] [0]) false)
                                          group (cdx/integer (get-in o [:properties 0x447] [0]) false)]
                                    :when (and (#{3 4} kind) (pos? group))] [kind group])))
        used (groups target)]
    (first (reduce (fn [[mapping used] [kind _ :as key]]
                     (let [new-group (first (remove #(used [kind %]) (range 1 65536)))]
                       (when-not new-group
                         (throw (ex-info "Too many native stereo groups to merge" {})))
                       [(assoc mapping key new-group) (conj used [kind new-group])])) [{} used] (sort (groups source))))))
