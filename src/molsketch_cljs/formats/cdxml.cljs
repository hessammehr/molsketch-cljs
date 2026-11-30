(ns molsketch-cljs.formats.cdxml
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-anchors :as anchors]
            [molsketch-cljs.formats.cdx-arc :as arc]
            [molsketch-cljs.formats.cdx-arrow-curves :as arrow-curves]
            [molsketch-cljs.formats.cdx-artwork-layers :as artwork-layers]
            [molsketch-cljs.formats.cdx-aromatic :as aromatic]
            [molsketch-cljs.formats.cdx-aromatic-artwork :as aromatic-artwork]
            [molsketch-cljs.formats.cdx-bold-stroke :as bold-stroke]
            [molsketch-cljs.formats.cdx-bond-display :as bond-display]
            [molsketch-cljs.formats.cdx-brackets :as bracket-format]
            [molsketch-cljs.formats.cdx-coordinate-width :as coordinate-width]
            [molsketch-cljs.formats.cdx-double-position :as double-position]
            [molsketch-cljs.formats.cdx-groups :as layout]
            [molsketch-cljs.formats.cdx-label-alignment :as labels]
            [molsketch-cljs.formats.cdx-label-margins :as label-margins]
            [molsketch-cljs.formats.cdx-literal-labels :as literal-labels]
            [molsketch-cljs.formats.cdx-mol-data :as mol-data]
            [molsketch-cljs.formats.cdx-reaction-chords :as chords]
            [molsketch-cljs.formats.cdx-reactions :as reactions]
            [molsketch-cljs.formats.cdx-source :as source-tree]
            [molsketch-cljs.formats.cdx-spacing :as spacing]
            [molsketch-cljs.formats.cdx-stereo :as stereo]
            [molsketch-cljs.formats.cdx-symbols :as symbols]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.formats.cdxml-schema :as schema]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as m]))

(defn element [name attrs children] {:name name :attrs attrs :children (vec children)})
(defn children [node name] (filter #(= name (:name %)) (:children node)))
(defn contents [node]
  (cond (string? node) node (:cdata node) (:cdata node) :else (apply str (map contents (:children node)))))

(defn font-data [root]
  (let [fonts (for [table (children root "fonttable") font (children table "font")]
                [(schema/integer (get-in font [:attrs "id"]) 2 false)
                 {:name (get-in font [:attrs "name"] "Helvetica") :charset 65001}])]
    (text/write-fonts (if (seq fonts) (into {} fonts) {3 {:name "Helvetica" :charset 65001}}))))

(defn color-data [root]
  (let [colors (for [table (children root "colortable") color (children table "color")]
                 (for [component ["r" "g" "b"]]
                   (let [value (schema/number (get-in color [:attrs component] "0"))]
                     (when-not (<= 0 value 1) (throw (ex-info "CDXML colour components must be between zero and one" {:value value})))
                     (cdx/bytes (* 65535 value) 2))))]
    (vec (concat (cdx/bytes (count colors) 2) (mapcat #(mapcat identity %) colors)))))

(def style-attributes #{"LabelFont" "LabelFace" "LabelSize" "CaptionFont" "CaptionFace" "CaptionSize"})

(defn- text-defaults [attrs prefix]
  {"font" (get attrs (str prefix "Font") (get attrs "LabelFont" "3"))
   "face" (get attrs (str prefix "Face") (if (= prefix "Label") "96" "0"))
   "size" (get attrs (str prefix "Size") "10")
   "color" (get attrs "color" "0")})

(defn- text-style [{:strs [font face size color]}]
  {:font-id (schema/integer font 2 false)
   :face (schema/integer face 2 false)
   :size (/ (schema/integer (js/Math.round (* 20 (schema/number size))) 2 false) 20)
   :color-id (schema/integer color 2 false)})

(defn style-data [attrs prefix]
  (let [{:keys [font-id face size color-id]} (text-style (text-defaults attrs prefix))]
    (into [] (mapcat #(cdx/bytes % 2)) [font-id face (js/Math.round (* 20 size)) color-id])))

(defn text-data [node defaults label?]
  (let [prefix (if label? "Label" "Caption")
        defaults (text-defaults defaults prefix)
        runs (children node "s")
        runs (if (seq runs) runs [(element "s" {} [(contents node)])])]
    (text/write-runs
     (mapv (fn [run] (assoc (text-style (merge defaults (:attrs run))) :text (contents run))) runs))))

(def special-attributes
  {"s" #{"font" "face" "size" "color"} "fonttable" #{} "font" #{"id" "name" "charset"}
   "colortable" #{} "color" #{"r" "g" "b"}})

(defn- represented-properties [node]
  (into [] (mapcat (fn [mark]
                     (let [attrs (:attrs mark)]
                       (when-let [[tag] (get schema/by-name (attrs "attribute"))]
                         (concat (cdx/bytes (schema/integer (attrs "object") 4 false) 4)
                                 (cdx/bytes tag 2))))))
        (children node "represent")))

(defn- represent-elements [data]
  (for [entry (partition 6 data)
        :let [id (cdx/integer (vec (take 4 entry)) false)
              tag (cdx/integer (vec (drop 4 entry)) false)]
        :when (get schema/by-tag tag)]
    (element "represent" {"object" (str id) "attribute" (second (get schema/by-tag tag))} [])))

(def chemical-properties #{"NodeType" "Element" "ElementList" "GenericList" "Charge" "Isotope" "Radical" "NumHydrogens" "UnsaturatedBonds"
                           "SubstituentsUpTo" "SubstituentsExactly" "ImplicitHydrogens" "Order" "B" "E" "AS" "BS"
                           "EnhancedStereoType" "EnhancedStereoGroupNum" "Geometry" "BondOrdering" "Attachments"})

(defn special-losses [root]
  (for [node (tree-seq #(seq (:children %)) :children root)
        :let [allowed (get special-attributes (:name node))]
        :when allowed
        :let [unknown (remove allowed (keys (:attrs node)))] :when (seq unknown)]
    {:kind :unsupported-cdxml :element (:name node) :attributes (vec unknown)
     :message "Some CDXML text or table metadata is retained in the source but is not editable."}))

(defn project [root original]
  (let [warnings (atom (vec (special-losses root))) ids (atom #{})]
    (letfn [(visit [node index parent inherited-text]
              (let [attrs (:attrs node)
                    defaults (merge inherited-text (select-keys attrs (conj style-attributes "color")))
                    id (schema/integer (get attrs "id" "0") 4 false)
                    _ (when (and (#{"n" "b"} (:name node)) (zero? id))
                        (throw (ex-info "CDXML atoms and bonds need positive identifiers" {:element (:name node)})))
                    ;; ChemDraw can reuse atom IDs for tags local to a graphic.
                    _ (when (and (pos? id) (not= "objecttag" (:name node)))
                        (when (@ids id) (throw (ex-info "CDXML object identifiers must be unique" {:id id})))
                        (swap! ids conj id))
                    properties (reduce-kv
                                (fn [props name value]
                                  (if-let [entry (when-not (and (= "Closed" name) (= "curve" (:name node)) (contains? attrs "CurveSpacing"))
                                                   (get schema/by-name name))]
                                    (try (if-let [encoded (if (and (= "objecttag" (:name node)) (= "Name" name)
                                                                  (or (#{"enhancedstereo" "stereo"} value)
                                                                      (chemdraw/native-repeat-tag-names value)
                                                                      (= symbols/overall-charge-name value)
                                                                      (text/wrap-tag-name? value)
                                                                      (symbols/circle-tag-name? value)
                                                                      (symbols/triplet-tag-name? value)
                                                                      (anchors/tag-name? value)
                                                                      (mol-data/tag-name? value)
                                                                      (arc/tag-name? value)
                                                                      (arrow-curves/tag-name? value)
                                                                      (artwork-layers/tag-name? value)
                                                                      (aromatic/tag-name? value)
                                                                      (aromatic-artwork/tag-name? value)
                                                                      (bold-stroke/tag-name? value)
                                                                      (bond-display/tag-name? value)
                                                                      (double-position/tag-name? value)
                                                                      (bracket-format/tag-name? value)
                                                                      (coordinate-width/tag-name? value)
                                                                      (layout/tag-name? value)
                                                                      (labels/tag-name? value)
                                                                      (literal-labels/tag-name? value)
                                                                      (label-margins/tag-name? value)
                                                                      (spacing/tag-name? value)
                                                                      (chords/tag-name? value)
                                                                      (reactions/tag-name? value)))
                                                           (text/utf8 value)
                                                           (schema/encode entry value))]
                                           (assoc props (first entry) encoded) props)
                                         (catch :default error
                                           (if (= :unsupported-cdxml-value (:kind (ex-data error)))
                                             (do (swap! warnings conj (merge (ex-data error)
                                                                            {:kind :unsupported-cdxml :element (:name node)
                                                                             :chemical? (contains? chemical-properties name)
                                                                             :feature (when (#{"ElementList" "GenericList"} name) :atom-query)
                                                                             :items (case (:name node) "n" #{[:nodes id]} "b" #{[:bonds id]} nil)
                                                                             :message "An unsupported CDXML property value is retained in the source."})) props)
                                             (throw error)))) props)) {} attrs)
                    tag-value (when (and (= "objecttag" (:name node)) (contains? attrs "Value"))
                                (schema/encode-tag-value properties (attrs "Value")))
                    represented (represented-properties node)
                    properties (cond-> properties
                                 (some? tag-value) (assoc 0xd05 tag-value)
                                 (seq represented) (assoc 0xe represented)
                                 (and (= "curve" (:name node)) (contains? attrs "CurveSpacing")
                                      (= [1] (schema/encode (get schema/by-name "Closed") (get attrs "Closed" "no"))))
                                 (update 0xa08 #(cdx/bytes (bit-or 1 (cdx/integer (or % [0]) false)) 2))
                                 (= "CDXML" (:name node)) (assoc 0x100 (font-data node) 0x300 (color-data node)
                                                                 0x80a (style-data attrs "Label") 0x80b (style-data attrs "Caption"))
                                 (= "t" (:name node)) (assoc 0x700 (text-data node defaults (= parent "n"))))
                    known (filter (fn [[_ child]] (contains? schema/object-tags (:name child))) (map-indexed vector (:children node)))
                    indexes (set (map first known))
                    template (mapv (fn [i child] (if (indexes i) {:object i} child)) (range) (:children node))
                    unknown (remove #(or (= % "id") (contains? schema/by-name %) (style-attributes %)
                                         (and (= % "Value") (some? tag-value))) (keys attrs))]
                (doseq [child (:children node)
                        :when (and (:name child) (not (contains? schema/object-tags (:name child)))
                                   (not (#{"fonttable" "colortable" "s" "represent"} (:name child))))]
                  (swap! warnings conj {:kind :unsupported-cdxml :element (:name child)
                                        :message "An unsupported CDXML object is retained in the source but is not yet editable."}))
                (when (seq unknown)
                  (swap! warnings conj {:kind :unsupported-cdxml :element (:name node) :attributes (vec unknown)
                                        :message "Some CDXML properties are retained in the source but are not yet editable."}))
                {:tag (case (:name node)
                        "arrow" 0x8021
                        "chemicalproperty" source-tree/chemical-property-tag
                        (get schema/object-tags (:name node)))
                 :id id :properties properties
                 :children (mapv (fn [[i child]] (visit child i (:name node) defaults)) known)
                 :xml-index index :xml {:name (:name node) :attrs attrs :children template :properties properties}}))]
      (let [tree (assoc (visit root nil nil {}) :xml-original original)]
        {:tree tree :warnings @warnings}))))

(defn read [source]
  (let [parsed (xml/parse source) root (xml/element-tree (.-documentElement parsed))]
    (when-not (= "CDXML" (:name root)) (throw (ex-info "This is not a CDXML document" {})))
    (let [{:keys [tree warnings]} (project root source)
          tree (assoc tree :xml-surrounding (xml/surrounding-nodes parsed) :xml-losses warnings)
          document (molfile/validate (chemdraw/read tree))
          add-warnings #(into (vec %) warnings)]
      (cond-> document
        (seq warnings) (update :warnings add-warnings)
        (seq warnings) (update-in [:cdx-source :baseline :warnings] add-warnings)))))

(defn tag-name [object]
  (cond
    (source-tree/chemical-property? object) "chemicalproperty"
    (and (#{0x8021 0x8027} (:tag object)) (get-in object [:properties 0x207])) "arrow"
    :else (get (set/map-invert schema/object-tags) (:tag object))))

(defn extend-table [name original entries key-fn]
  (let [old (set (keep key-fn (:children original)))
        new (remove #(old (key-fn %)) entries)]
    (element name (:attrs original {}) (concat (:children original) new))))

(defn font-element [tree original]
  (extend-table "fonttable" original
           (for [[id font] (sort-by key (chemdraw/font-table tree))]
             (element "font" {"id" (str id) "name" (:name font)
                               "charset" (get text/encodings (:charset font) (str (:charset font)))} []))
           #(when (= "font" (:name %)) (schema/number (get-in % [:attrs "id"])))))

(defn color-element [tree original]
  (let [data (get-in tree [:properties 0x300])
        original-count (count (children original "color"))
        colors (map-indexed #(vector (+ 2 %1) %2) (partition 6 (subvec data 2)))]
    (element "colortable" (:attrs original {})
             (concat (:children original)
                     (for [[id color] (drop original-count colors)]
                       (or (get-in tree [:copied-xml-colors id])
                           (element "color" (into {} (map (fn [name component] [name (str (/ (cdx/integer (vec component) false) 65535))])
                                                          ["r" "g" "b"] (partition 2 color))) [])))))))

(defn style-attrs [prefix data]
  {(str prefix "Font") (str (cdx/integer (subvec data 0 2) false))
   (str prefix "Face") (str (cdx/integer (subvec data 2 4) false))
   (str prefix "Size") (str (/ (cdx/integer (subvec data 4 6) false) 20))})

(defn run-elements [tree object]
  (let [runs (text/object-runs object (chemdraw/font-table tree) (chemdraw/color-table tree))
        originals (vec (children (:xml object) "s"))]
    (map-indexed
     (fn [i run]
       (let [original (when (= (count runs) (count originals)) (get originals i))]
         (element "s" (merge (apply dissoc (:attrs original) (get special-attributes "s"))
                              (cond-> {"face" (str (:face run 0))}
                                (:font-id run) (assoc "font" (str (:font-id run)))
                                (:size run) (assoc "size" (str (:size run)))
                                (:color-id run) (assoc "color" (str (:color-id run)))))
                  (concat (filter #(or (:comment %) (:processing-instruction %)) (:children original)) [(:text run)]))))
     runs)))

(defn- source-charset [tree]
  (let [fonts (chemdraw/font-table tree)] (:charset (get fonts (first (sort (keys fonts)))))))

(defn tree-element [tree object]
  (let [source (:xml object) properties (:properties object)
        changed (if source (set (filter #(not= (get properties %) (get-in source [:properties %]))
                                        (concat (keys properties) (keys (:properties source))))) (set (keys properties)))
        original-attrs (cond-> (or (:attrs source) (when (pos? (:id object)) {"id" (str (:id object))}))
                         (and (= 0x8008 (:tag object)) (changed 0xa38)) (dissoc "Closed" "CurveSpacing"))
        charset (source-charset tree)
        attrs (reduce (fn [attrs tag]
                        (if-let [[_ name :as entry] (if (and (= tag 0xa38) (= 0x8008 (:tag object))
                                                          (= 2 (count (get properties tag))))
                                                   (get schema/by-name "CurveSpacing")
                                                   (get schema/by-tag tag))]
                          (if-let [data (get properties tag)]
                            (assoc attrs name (cond
                                                (= 0xa2a tag) (chemdraw/repeat-label object (chemdraw/font-table tree))
                                                (and (= 0x8 tag) (= 0x8011 (:tag object))
                                                     (or (stereo/marker? object) (stereo/descriptor? object)
                                                         (= data chemdraw/bracket-tag-name) (= data chemdraw/repeat-pattern-tag-name)
                                                         (= data symbols/overall-charge-bytes)
                                                         (text/wrap-tag-bytes? data)
                                                         (symbols/circle-tag-bytes? data)
                                                         (symbols/triplet-tag-bytes? data)
                                                         (anchors/tag-bytes? data)
                                                         (mol-data/tag-bytes? data)
                                                         (arc/tag-bytes? data)
                                                         (arrow-curves/tag-bytes? data)
                                                         (artwork-layers/tag-bytes? data)
                                                         (aromatic/tag-bytes? data)
                                                         (aromatic-artwork/tag-bytes? data)
                                                         (bold-stroke/tag-bytes? data)
                                                         (bond-display/tag-bytes? data)
                                                         (double-position/tag-bytes? data)
                                                         (bracket-format/tag-bytes? data)
                                                         (coordinate-width/tag-bytes? data)
                                                         (layout/tag-bytes? data)
                                                         (labels/tag-bytes? data)
                                                         (literal-labels/tag-bytes? data)
                                                         (label-margins/tag-bytes? data)
                                                         (spacing/tag-bytes? data)
                                                         (chords/tag-bytes? data)
                                                         (reactions/tag-bytes? data)))
                                                (text/decode data charset)
                                                :else (schema/decode entry data charset)))
                            (dissoc attrs name)) attrs))
                      original-attrs changed)
        attrs (if (and (= 0x8011 (:tag object)) (or (changed 0xd00) (changed 0xd05)))
                (if-some [value (schema/decode-tag-value properties charset)]
                  (assoc attrs "Value" value) (dissoc attrs "Value"))
                attrs)
        attrs (cond-> attrs (pos? (:id object)) (assoc "id" (str (:id object))))
        attrs (reduce (fn [attrs [tag prefix]]
                        (if (and (changed tag) (get properties tag)) (merge attrs (style-attrs prefix (get properties tag))) attrs))
                      attrs [[0x80a "Label"] [0x80b "Caption"]])
        by-index (into {} (for [child (:children object) :when (some? (:xml-index child))] [(:xml-index child) child]))
        children (vec (concat (keep (fn [child]
                                      (if (and (map? child) (contains? child :object))
                                        (when-let [object (get by-index (:object child))] (tree-element tree object)) child)) (:children source))
                              (map #(tree-element tree %) (remove #(some? (:xml-index %)) (:children object)))))
        children (if (changed 0xe)
                   (into (filterv #(not= "represent" (:name %)) children) (represent-elements (get properties 0xe)))
                   children)
        children (reduce (fn [children [tag name replacement]]
                           (if (and (changed tag) (get properties tag))
                             (let [original (first (filter #(= name (:name %)) children))]
                               (conj (vec (remove #(= name (:name %)) children)) (replacement tree original))) children))
                         children [[0x100 "fonttable" font-element] [0x300 "colortable" color-element]])
        children (if (and (= 0x8006 (:tag object))
                          (or (changed 0x700) (changed 0x709) (:materialize-runs? object)))
                   (into (vec (remove #(or (= "s" (:name %)) (and (string? %) (not (str/blank? %))) (:cdata %)) children))
                         (run-elements tree object)) children)
        ;; ChemDraw resolves text resources as it reads the page. Tables must
        ;; precede their consumers, including when an edit adds a new font.
        children (if (= 0x8000 (:tag object))
                   (let [resource? #(contains? #{"fonttable" "colortable"} (:name %))]
                     (concat (filter resource? children) (remove resource? children))) children)]
    (when-let [name (or (tag-name object) (:name source))] (element name attrs children))))

(defn- serialize [document tree]
  (if (and (:xml-original tree) (identical? tree (get-in document [:cdx-source :tree]))) (:xml-original tree)
    (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
         "<!DOCTYPE CDXML SYSTEM \"http://www.cambridgesoft.com/xml/cdxml.dtd\">\n"
         (apply str (map xml/write-tree (get-in tree [:xml-surrounding :before])))
         (xml/write-tree (tree-element tree tree))
         (apply str (map xml/write-tree (get-in tree [:xml-surrounding :after]))))))

(defn write [document]
  (serialize document (chemdraw/write document)))

(defn- transfer-captions [document]
  (let [source (get-in document [:cdx-source :baseline :objects])]
    (into {} (filter (fn [[id object]]
                       (and (= :text (:kind object))
                            (text/literal-caption-scripts? (captions/runs object))
                            (not= (captions/runs (get source id)) (captions/runs object))
                            (not (m/alternative-definition document [:objects id])))))
          (:objects document))))

(defn- transfer-tree [document converted circles?]
  (-> document
      (update :objects merge (update-vals converted chemdraw/binary-caption))
      chemdraw/place-on-page
      (chemdraw/write-for-transfer nil circles?)))

(defn write-for-transfer [document & [circles?]]
  (serialize document (transfer-tree document (transfer-captions document) circles?)))

(def special-properties #{0xe 0x100 0x300 0x700 0x80a 0x80b})

(defn changed-run-metadata? [object]
  (let [source (:xml object) original (get-in source [:properties 0x700]) current (get-in object [:properties 0x700])
        runs (children source "s")
        regrouped? (not= (count runs) (when current (cdx/integer (subvec current 0 2) false)))]
    (and source original (or (not= original current) (:materialize-runs? object))
         (some (fn [run]
                 (or (some :name (:children run))
                     (and regrouped? (seq (remove (get special-attributes "s") (keys (:attrs run))))))) runs))))

(defn export-warnings [document & [circles?]]
  (let [converted (transfer-captions document)
        tree (transfer-tree document converted circles?)
        objects (tree-seq #(seq (:children %)) :children tree)
        charset (source-charset tree)
        unknown-objects (filter #(nil? (or (tag-name %) (get-in % [:xml :name]))) objects)
        unknown (for [object objects
                      [tag _] (:properties object)
                      :when (and (nil? (:xml object)) (not (get schema/by-tag tag)) (not (special-properties tag))
                                 (not (and (= 0xd05 tag) (= 0x8011 (:tag object))
                                           (some? (schema/decode-tag-value (:properties object) charset)))))] tag)]
    (cond-> (vec (concat (chemdraw/arrow-warnings document) (chemdraw/reaction-warnings document tree) (chemdraw/radical-warnings document)
                         (chemdraw/bond-warnings document tree) (chemdraw/stereo-warnings document tree)
                         (chemdraw/bracket-warnings document tree) (chemdraw/ring-fill-warnings document)
                         (chemdraw/mol-annotation-warnings document) (labels/warnings document)
                         (literal-labels/warnings document tree) (chemdraw/curve-warnings document)
                         (source-tree/definition-warnings tree) (drawing/artwork-placeholder-notice document)))
      (:rebased-page? tree) (conj chemdraw/page-origin-notice)
      (some changed-run-metadata? objects)
      (conj "Reformatting this text omits unsupported inline CDXML metadata. The original remains in the saved drawing.")
      (or (seq unknown) (seq unknown-objects))
      (conj (str "CDXML conversion omits " (count unknown) " unmapped binary properties and "
                 (count unknown-objects) " object types. Save CDX or the drawing to retain the complete source.")))))
