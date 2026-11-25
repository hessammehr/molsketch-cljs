(ns molsketch-cljs.formats.cdx-symbols
  (:require [molsketch-cljs.drawing :as drawing]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-anchors :as anchors]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.label-annotations :as label-annotations]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(def types {0 :lone-pair 1 :electron 4 :circle-plus 5 :circle-minus 8 :plus 9 :minus})
(def codes (into {} (map (fn [[code symbol]] [symbol code])) types))

(def overall-charge-name "/molsketch/overall-charge")
(def overall-charge-bytes (text/utf8 overall-charge-name))

(defn overall-charge? [object]
  (some #(and (= 0x8011 (:tag %))
              (#{overall-charge-bytes (into [0 0] overall-charge-bytes)} (get-in % [:properties 0x8])))
        (:children object)))

(def overall-charge-tag
  {:tag 0x8011 :id 0 :properties {0x8 overall-charge-bytes 0xd00 [3 0] 0xd04 [1]}
   :children []})

(def ^:private circle-tag-prefix "/molsketch/circled-charge/")
(def ^:private circle-tag-prefix-bytes (text/utf8 circle-tag-prefix))

(defn circle-tag-name? [name] (str/starts-with? name circle-tag-prefix))
(defn circle-tag-bytes? [data] (= circle-tag-prefix-bytes (vec (take (count circle-tag-prefix-bytes) data))))

(defn- circle-ratios [object]
  (some (fn [child]
          (let [data (get-in child [:properties 0x8])]
            (when (and (= 0x8011 (:tag child)) (circle-tag-bytes? data))
              (let [ratio (mapv js/Number (str/split (apply str (map char (drop (count circle-tag-prefix-bytes) data))) #"/"))]
                (when (and (= 2 (count ratio)) (every? #(and (js/Number.isFinite %) (pos? %)) ratio)) ratio)))))
        (:children object)))

(defn- circle-tag [ratios]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str circle-tag-prefix (str/join "/" ratios))) 0xd00 [3 0] 0xd04 [1]}})

(def ^:private circle-diameter-ratio (/ 8 9))
(def ^:private circle-border-ratio 0.8)
;; ChemDraw draws an Electron graphic with radius one ninth of its diagonal handle.
(def ^:private electron-handle-ratio 9)

(defn- explicit-radical [node]
  (if (and (pos? (symbols/unpaired-count node)) (not (:abbreviation node)) (atoms/simple-label? node))
    (case (:radical node)
      2 (if (symbols/electron? node) node (-> node symbols/without-inline-electron symbols/with-electron))
      3 (-> node symbols/without-inline-triplet symbols/with-radical-electrons)
      node)
    node))

(defn custom-doublet? [node]
  (and (= 2 (:radical node)) (seq (:label node)) (not (atoms/simple-label? node))
       (not-any? node [:abbreviation :mol-alias :element-list :generic-nickname :attachment-point])))

(defn- explicit-custom-doublet [document id {:keys [label-runs pos] :as node}]
  (let [last-run (last label-runs)
        ;; Earlier exports marked the generated dot as a chemical superscript.
        ;; Literal punctuation elsewhere in the label stays in its text run.
        saved-dot? (and (< 1 (count label-runs)) (:formula? last-run)
                        (= 64 (bit-and (:face last-run 0) 96))
                        (= 2 (symbols/radical-literal (:text last-run))))
        run (cond saved-dot? last-run
                  (empty? label-runs) (last (drawing/atom-runs document id)))
        glyph (when run (last (filter #(= run (:run %)) (drawing/label-glyphs document id symbols/electron-glyph?))))
        mark (when glyph (drawing/glyph-electron node glyph))
        layout (when (and mark (nil? (:label-pos node))) (drawing/label-layout document id))
        updated (cond-> node
                  saved-dot? (assoc :label-runs (vec (butlast label-runs)) :label (apply str (map :text (butlast label-runs))))
                  layout (assoc :label-pos (:pos layout) :label-anchor (keyword (:anchor layout)) :label-alignment (:alignment layout))
                  mark (update :chemical-symbols (fnil conj [])
                               (assoc (select-keys mark [:symbol :span :style]) :offset (v/displacement pos (:pos mark))))
                  (or saved-dot? mark) (dissoc :label-box))
        updated (-> updated symbols/with-electron symbols/identify-electrons)]
    (if mark (label-annotations/keep-label-position document id updated symbols/electron-glyph?) updated)))

(defn project-electrons [document]
  (reduce-kv (fn [converted id node]
               (let [projected (if (and (custom-doublet? node) (not (symbols/electron? node)))
                                 (explicit-custom-doublet document id node)
                                 (explicit-radical node))]
                 (cond-> converted (not (identical? projected node)) (assoc-in [:nodes id] projected))))
             document (:nodes document)))

(def ^:private triplet-prefix "/molsketch/triplet-radical/")
(def ^:private triplet-prefix-bytes (text/utf8 triplet-prefix))

(defn triplet-tag-name? [name] (str/starts-with? name triplet-prefix))
(defn triplet-tag-bytes? [bytes]
  (= triplet-prefix-bytes (vec (take (count triplet-prefix-bytes) bytes))))

(defn- triplet-marker? [object]
  (and (= 0x8011 (:tag object)) (triplet-tag-bytes? (get-in object [:properties 0x8]))))

(defn- triplet-name [document id label]
  (let [{:keys [elem charge isotope abbreviation chemical-symbols] :or {elem :C} :as node} (get-in document [:nodes id])]
    (when (and (not abbreviation) (atoms/simple-label? node)
               (= 2 (count (filter #(= :electron (:symbol %)) chemical-symbols))))
      (str triplet-prefix
           (hash [elem (or charge 0) (or isotope 0) (m/hydrogens document id)
                  (m/bond-order document id) (count (m/incident-bonds document id)) label])))))

(defn- implied-doublet? [document id {:keys [radical hydrogen-count abbreviation chemical-symbols] :as node}]
  (and (nil? radical) (some? hydrogen-count) (not abbreviation) (atoms/simple-label? node)
       (= 1 (count (filter #(= :electron (:symbol %)) chemical-symbols)))
       (let [valence (+ hydrogen-count (m/bond-order document id))
             closed-shell (first (filter #(>= % valence) (m/allowed-valences node)))]
         (= closed-shell (inc valence)))))

(defn restore-radicals [tree document attachments]
  (let [recovered (frequencies (keep #(when (:recovered-electron? %) (:atom %)) (vals attachments)))]
    (reduce-kv
     (fn [document id {:keys [radical label cdx-path] :as node}]
       (cond
         ;; ChemDraw can encode a binary doublet by its H count and leave the dot unlinked.
         (and (= 1 (recovered id)) (implied-doublet? document id node))
         (assoc-in document [:nodes id :radical] 2)

         (or (= 1 radical) (and (= 2 radical) (recovered id)))
         (let [name (triplet-name document id label)
               stored (filter triplet-marker? (:children (get-in tree cdx-path)))]
           (if (and name (= [(text/utf8 name)] (mapv #(get-in % [:properties 0x8]) stored)))
             (assoc-in document [:nodes id :radical] 3)
             document))

         :else document))
     document (:nodes document))))

(defn write-triplets [tree document]
  (let [names (into {} (keep (fn [[id node]]
                               (when (= 3 (:radical node))
                                 (let [label (apply str (map :text (drawing/atom-runs document id)))]
                                   (when-let [name (triplet-name document id label)] [id name])))))
                    (:nodes document))]
    (if (or (seq names) (some triplet-marker? (source/objects tree)))
      (letfn [(visit [{:keys [tag id children] :as object}]
                (if (seq children)
                  (let [name (when (= 0x8004 tag) (names id))]
                    (cond-> (assoc object :children (into [] (comp (remove triplet-marker?) (map visit)) children))
                      name (-> (assoc-in [:properties 0x422] [3])
                               (update :children conj {:tag 0x8011 :id 0 :children []
                                                      :properties {0x8 (text/utf8 name) 0xd00 [3 0] 0xd04 [1]}}))))
                  object))]
        (visit tree))
      tree)))

(defn- property [{:keys [properties]} tag]
  (cdx/integer (get properties tag [0]) false))

(defn- graphic-type [{:keys [tag] :as object}]
  (when (and (= tag 0x8007) (= 7 (property object 0xa00)) (pos? (get-in object [:properties 0x11 0] 1)))
    (types (property object 0xa07))))

(defn- node-position [object]
  (some-> (get-in object [:properties 0x200]) cdx/read-point))

(defn- representation [object tag]
  (some (fn [entry]
          (when (= tag (cdx/integer (vec (drop 4 entry)) false))
            (cdx/integer (vec (take 4 entry)) false)))
        (partition 6 (get-in object [:properties 0xe]))))

(defn- closest-atom [nodes point]
  (first (sort-by (fn [id] [(v/distance-squared point (nodes id)) id]) (keys nodes))))

(defn- hidden-electron-target [children]
  ;; A ChemDraw save can omit Represent on the sole electron in a collapsed
  ;; fragment and restore it on expansion.
  (let [[atom & other-atoms] (filter #(and (= 0x8004 (:tag %)) (= 2 (property % 0x422))) children)
        [electron & other-electrons] (filter #(= :electron (graphic-type %)) children)]
    (when (and atom electron (empty? other-atoms) (empty? other-electrons))
      (:id atom))))

(defn- symbol-position [object symbol a b line-width]
  (let [axis (v/displacement a b)
        midpoint (v/scale (v/translate a b) 0.5)
        extent (v/len axis)
        ratios (when (and (pos? extent) (or (= :electron symbol) (symbols/circled-charges symbol)))
                 (circle-ratios object))]
    (if (symbols/circled-charges symbol)
      (cond
        ratios [a (v/scale ratios extent)]
        ;; The first point is the centre. A zero-length handle uses ChemDraw's default size.
        (or (zero? extent) (some zero? axis))
        (let [diameter (+ (* circle-border-ratio line-width)
                          (if (zero? extent) 6.7 (/ (js/Math.round (* 10 circle-diameter-ratio extent)) 10)))]
          [a [diameter diameter]])
        ;; Historical Molsketch exports stored an ordinary rectangle.
        :else [midpoint (mapv abs axis)])
      (cond
        ratios [a (v/scale ratios extent)]
        (= :lone-pair symbol) [midpoint axis]
        :else [midpoint (mapv abs axis)]))))

(defn attachments [tree]
  (let [owners (anchors/electron-owners tree)
        nodes (into {} (keep (fn [{:keys [id tag] :as object}]
                              (when (= tag 0x8004) (when-let [pos (node-position object)] [id pos]))))
                    (source/objects tree))]
    (letfn [(visit [{:keys [id tag children] :as object} parent-tag fragment hidden-electron line-width out]
              (let [fragment (if (= tag 0x8003)
                               (select-keys nodes (map :id (filter #(= 0x8004 (:tag %)) children))) fragment)
                    hidden-electron (if (= tag 0x8003)
                                      (when (= parent-tag 0x8004) (hidden-electron-target children))
                                      hidden-electron)
                    line-width (if-let [encoded (get-in object [:properties 0x807])] (cdx/read-coordinate encoded) line-width)
                    symbol (graphic-type object)
                    box (get-in object [:properties 0x204])
                    [a b] (when (and symbol (= 16 (count box)))
                            (mapv #(cdx/read-point (vec %)) (partition 8 box)))
                    [pos span] (when a (symbol-position object symbol a b line-width))
                    pair? (= :lone-pair symbol)
                    electron-owner (when (= :electron symbol)
                                     (some #(when (nodes %) %) [(representation object 0x422) hidden-electron]))
                    target (when (and pos (if pair? (> (v/len span) 1e-8) (every? pos? span)))
                             (case symbol
                               :lone-pair (or (representation object 0x422) (closest-atom fragment pos))
                               ;; Native saves can drop ownership when a positioned dot is far from its label.
                               :electron (or electron-owner (owners id))
                               (representation object 0x421)))
                    mark (when-let [anchor (nodes target)]
                           (assoc {:symbol symbol :offset (v/displacement anchor pos)}
                                  (if pair? :separation :span) span))]
                (reduce (fn [out child] (visit child tag fragment hidden-electron line-width out))
                        (cond-> out mark (assoc id (cond-> {:atom target :mark mark :object object}
                                                     (and (= :electron symbol) (nil? electron-owner))
                                                     (assoc :recovered-electron? true))))
                        children)))]
      (visit tree nil nil nil (:line-width m/reference-style) {}))))

(defn groups [attachments read-style]
  (reduce (fn [out {:keys [atom mark object]}]
            (let [style (read-style object)
                  mark (cond-> mark
                         (and (= :lone-pair (:symbol mark)) (pos? (:id object))) (assoc :pair-id (:id object))
                         (and (= :electron (:symbol mark)) (pos? (:id object)) (anchors/tagged-electron? object))
                         (assoc :electron-id (:id object)))]
              (update out atom (fnil conj []) (cond-> mark (seq style) (assoc :style style)))))
          {} (map val (sort-by key attachments))))

(defn graphic [document colour-id id atom {:keys [symbol pair-id electron-id pos span] :as mark}]
  (let [style (drawing/style document mark)
        node (get-in document [:nodes atom])
        property (if (#{:lone-pair :electron} symbol) 0x422 0x421)
        circled? (symbols/circled-charges symbol)
        custom-electron? (and (= :electron symbol) (custom-doublet? node))
        extent (cond
                 circled? (max 0.1 (/ (- (apply min span) (* circle-border-ratio (:line-width style))) circle-diameter-ratio))
                 custom-electron? (* electron-handle-ratio (symbols/electron-radius style)))
        ;; ChemDraw centres a sized mark at the first handle point and uses
        ;; the handle length for its size. The tag retains the authored span.
        points (cond
                 extent (let [diagonal (/ extent (js/Math.sqrt 2))]
                          [pos (v/translate pos [diagonal diagonal])])
                 (= :lone-pair symbol) (symbols/dot-centres mark)
                 :else (symbols/bounds mark))]
    (cond-> {:tag 0x8007 :id id :children (if extent [(circle-tag (v/scale span (/ 1 extent)))] [])
             :properties {0xa00 [7 0] 0xa07 (cdx/bytes (codes symbol) 2)
                          0x204 (into [] (mapcat cdx/point) points)
                          0x807 (cdx/coordinate (:line-width style))
                          0x301 (cdx/bytes (colour-id (:color style)) 2)
                          0xe (into (cdx/bytes atom 4) (cdx/bytes property 2))}}
      (and (= :lone-pair symbol) pair-id) (assoc :anchor-site [:pairs atom pair-id])
      (and (= :electron symbol) electron-id) (assoc :anchor-site [:electrons atom electron-id]))))

(defn write-marks [tree document existing colour-id]
  (let [marked (into #{} (keep (fn [[id node]] (when (seq (:chemical-symbols node)) id))) (:nodes document))
        serial (volatile! (source/maximum-id tree))]
    (if (and (empty? marked) (empty? existing)) tree
      (letfn [(visit [object]
                (let [children (remove #(existing (:id %)) (:children object))
                      annotations (for [{:keys [tag id]} children :when (and (= tag 0x8004) (marked id))
                                        mark (drawing/atom-symbols document id)]
                                    (graphic document colour-id (vswap! serial inc) id mark))]
                  (if (or (seq (:children object)) (seq annotations))
                    (assoc object :children (into (mapv visit children) annotations))
                    object)))]
        (visit tree)))))
