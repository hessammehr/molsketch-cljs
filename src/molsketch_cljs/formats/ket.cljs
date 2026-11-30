(ns molsketch-cljs.formats.ket
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn require! [condition message]
  (when-not condition (throw (ex-info (str "KET: " message) {}))))

(defn check-fields [record fields kind]
  (require! (map? record) (str "Invalid " kind))
  (when-let [unknown (seq (sort (set/difference (set (keys record)) fields)))]
    (require! false (str "Unsupported " kind " fields " (str/join ", " (map name unknown))))))

(defn parse-json [text]
  (js->clj (js/JSON.parse text) :keywordize-keys true))

(defn- point-components [location]
  (cond
    (map? location) ((juxt :x :y :z) location)
    (sequential? location) location))

(defn point [scale location]
  (let [[x y z] (point-components location)]
    (require! (and (js/Number.isFinite x) (js/Number.isFinite y) (or (nil? z) (= 0 z)))
              "Expected a finite 2D coordinate")
    [(* scale x) (* (- scale) y)]))

(def atom-fields {:charge :charge :isotope :isotope :radical :radical :mapping :atom-map
                  :explicitValence :valence :implicitHCount :hydrogen-count :stereoParity :mol-parity})

(def ^:private atom-query-fields #{:ringBondCount :substitutionCount :unsaturatedAtom :hCount})

(defn- atom-kind [{:keys [label type elements notList isotope] :as record}]
  (if (= type "atom-list")
    (let [query (when (and (vector? elements) (every? string? elements)
                           (not (contains? record :label))
                           (or (not (contains? record :notList)) (boolean? notList)))
                  (atoms/element-list (map keyword elements) notList))]
      (require! query "Invalid or unsupported element list")
      {:elem :* :element-list query})
    (let [element (when (string? label) (keyword label))
          hydrogen-isotope ({"D" 2 "T" 3} label)]
      (require! (not-any? #(contains? record %) [:type :elements :notList]) "Unsupported atom type")
      (cond
        (atoms/element-set element) {:elem element}
        hydrogen-isotope (do (require! (or (nil? isotope) (#{0 hydrogen-isotope} isotope))
                                       "Conflicting isotope on hydrogen")
                             {:elem :H :isotope hydrogen-isotope})
        (some #{label} atoms/ctfile-generic-atoms)
        {:elem :* :label label :element-list (assoc (atoms/element-list [] [label] false) :nickname? true)}
        :else (throw (ex-info "KET: Unsupported atom label or query" {:label label}))))))

(defn- query-attributes [{:keys [ringBondCount substitutionCount unsaturatedAtom hCount]
                         :or {ringBondCount 0 substitutionCount 0 unsaturatedAtom false hCount 0}}]
  ;; KET counts 4 and higher are exact, unlike ChemDraw's four-or-more mode.
  (let [ring (when (#{-2 -1 2 3} ringBondCount) (atom-query/mdl-count ringBondCount))
        substitution (cond
                       (= -2 substitutionCount) {:as-drawn true}
                       (= -1 substitutionCount) {:exact 0}
                       (and (js/Number.isInteger substitutionCount) (<= 1 substitutionCount 255))
                       {:exact substitutionCount})]
    (require! (or (= 0 ringBondCount) ring) (str "Unsupported exact ring-bond count " ringBondCount))
    (require! (or (= 0 substitutionCount) substitution) "Invalid substitution count")
    (require! (boolean? unsaturatedAtom) "Invalid unsaturation flag")
    (require! (and (js/Number.isInteger hCount) (<= -1 hCount 5)) "Unsupported hydrogen count query")
    (cond-> {}
      ring (assoc :ring-bond-count ring)
      substitution (assoc :substitution-count substitution)
      unsaturatedAtom (assoc :unsaturation :unsaturated)
      (pos? hCount) (assoc :hydrogen-query (dec hCount)))))

(defn atom-record [scale {:keys [location] :as record}]
  (check-fields record (into #{:label :location :selected :type :elements :notList}
                             (concat (keys atom-fields) atom-query-fields)) "atom")
  (let [kind (atom-kind record)]
    (reduce-kv (fn [atom source target]
                 (if (contains? record source)
                   (let [value (get record source)]
                     (require! (js/Number.isInteger value) "Invalid atom property")
                     (cond
                       (and (= -1 value) (#{:explicitValence :implicitHCount} source)) atom
                       (and (= source :isotope) (:isotope kind)) atom
                       :else (assoc atom target value)))
                   atom))
               (merge kind {:pos (point scale location)} (query-attributes record)) atom-fields)))

(def ^:private bond-topologies {1 :ring 2 :chain})

(defn add-molecule [scale document {:keys [atoms bonds sgroups] :as molecule}]
  (check-fields molecule #{:type :atoms :bonds :sgroups :stereoFlagPosition :selected} "molecule")
  (require! (and (vector? atoms) (or (nil? bonds) (vector? bonds))) "Invalid molecule graph")
  (require! (empty? sgroups) "Structural groups require a separate conversion")
  (let [offset (m/next-id document)
        atoms (mapv #(atom-record scale %) atoms)
        ids (mapv #(+ offset %) (range (count atoms)))
        query? (or (some (some-fn :element-list :ring-bond-count :substitution-count :unsaturation :hydrogen-query) atoms)
                   (some #(or (#{5 6 7 8} (:type %)) (bond-topologies (:topology %))) bonds))
        document (update document :nodes into (map vector ids atoms))]
    (require! (not (and query? (some :hydrogen-count atoms))) "Exact implicit hydrogen queries are not supported")
    (reduce (fn [document {:keys [type atoms stereo topology] :or {stereo 0 topology 0} :as bond}]
              (check-fields bond #{:type :atoms :stereo :topology :selected} "bond")
              (require! (and (= 2 (count atoms)) (every? #(and (int? %) (<= 0 %) (< % (count ids))) atoms)
                             (apply not= atoms)) "Invalid bond endpoints")
              (require! (and (#{1 2 3 4 5 6 7 8} type)
                             (or (= 0 stereo) (and (= type 1) (#{1 4 6} stereo))
                                 (and (= type 2) (= stereo 3)))) "Unsupported bond order or stereo")
              (require! (or (zero? topology) (bond-topologies topology)) "Unsupported bond topology")
              (let [[a b] (map ids atoms)]
                (require! (not ((m/neighbours document a) b)) "Duplicate bond")
                (assoc-in document [:bonds (m/next-id document)]
                          (cond-> (molfile/bond a b type stereo)
                            (bond-topologies topology) (assoc :topology (bond-topologies topology))))))
            document bonds)))

(def text-faces {"BOLD" 1 "ITALIC" 2 "UNDERLINE" 4 "SUPERSCRIPT" 64 "SUBSCRIPT" 32})

(defn text-appearance [font-size style]
  (if-let [face (text-faces style)]
    {:face face}
    (let [[_ px] (re-matches #"CUSTOM_FONT_SIZE_(\d+(?:\.\d+)?)px" style)]
      (require! (some? px) "Unsupported caption formatting")
      ;; Preserve explicit sizes relative to Ketcher's unstyled 14 px text.
      {:size (* font-size (/ (js/Number px) 14))})))

(defn line-runs [font-size {:keys [text type depth inlineStyleRanges entityRanges data]}]
  (require! (and (string? text) (= "unstyled" type) (zero? (or depth 0))
                 (empty? entityRanges) (empty? data)) "Unsupported caption block")
  (let [styles (mapv (fn [{:keys [offset length style]}]
                       (require! (and (int? offset) (int? length) (<= 0 offset (+ offset length) (count text)))
                                 "Invalid caption range")
                       [offset (+ offset length) (text-appearance font-size style)])
                     inlineStyleRanges)
        points (sort (into #{0 (count text)} (mapcat #(take 2 %) styles)))]
    (for [[start end] (partition 2 1 points)]
      (reduce (fn [run [from to {:keys [face size]}]]
                (cond-> run
                  (and (<= from start) (<= end to) face) (update :face (fnil bit-or 0) face)
                  (and (<= from start) (<= end to) size) (assoc :size size)))
              {:text (subs text start end)} styles))))

(defn- caption-box-width [scale position points]
  ;; Ketcher's ReText stores its measured four corners alongside the text anchor.
  (when (and (vector? points) (= 4 (count points)))
    (let [[[l t] [lx b] [r by] [rx ry] :as corners] (mapv point-components points)
          [x y] (point-components position)]
      (when (and (= x l lx) (= y t ry) (= r rx) (= b by)
                 (every? (fn [[px py]] (and (js/Number.isFinite px) (js/Number.isFinite py))) corners))
        (let [width (* scale (- r l))]
          (when (and (js/Number.isFinite width) (pos? width)) width))))))

(defn caption [scale {:keys [content position pos]}]
  (let [{:keys [blocks entityMap]} (parse-json content)
        _ (require! (and (vector? blocks) (empty? entityMap)) "Unsupported caption content")
        {:keys [font-size] :as style} m/default-style
        lines (mapv #(line-runs font-size %) blocks)
        runs (captions/compact (apply concat (interpose [{:text "\n"}] lines)))
        factor (when-let [width (caption-box-width scale position pos)]
                 (let [measured (:width (typography/layout style runs))]
                   (when (pos? measured) (/ width measured))))
        size #(or (:size %) font-size)
        tallest (when-let [line (seq (first lines))] (apply max-key size line))
        {:keys [ascent descent units]} (:metrics (typography/font style tallest))
        ;; Ketcher's ReText centres the first SVG line box at the model position.
        baseline (* (or factor 1) (size tallest) (/ (+ ascent descent) (* 2 units)))
        [x y] (point scale position)
        object (cond-> {:kind :text :pos [x (+ y baseline)]}
                 (next lines) (assoc :style {:line-spacing :auto}))]
    (cond-> (captions/with-runs object runs)
      factor (captions/scale-type font-size factor))))

(defn- clear-caption-labels [document [id object]]
  (let [box (when (and (= :text (:kind object)) (get-in object [:style :font-size]))
              (first (drawing/object-ink-boxes document id)))
        labels (when box (seq (drawing/atom-label-contact document [{:box box}] #{})))]
    (if labels
      (let [[l t r b] box
            [x y xx yy :as label-box] (v/points-box (mapcat #(:box (drawing/label-layout document %)) labels))
            {:keys [bond-length line-width]} (:style document)
            moves [[(- x r line-width) 0] [(+ (- xx l) line-width) 0]
                   [0 (- y b line-width)] [0 (+ (- yy t) line-width)]]
            away (v/displacement (v/box-center label-box) (:pos object))
            rank (fn [move] [(- (v/inner-product away (v/normalize move 1))) (v/len-squared move)])
            other (mapcat #(drawing/object-ink-boxes document %) (remove #{id} (keys (:objects document))))
            clear? (fn [offset]
                     (let [shifted (v/offset-box box offset)
                           ink [{:box shifted}]]
                       (and (<= (v/len offset) (* 0.3 bond-length))
                            (empty? (drawing/atom-label-contact document ink #{}))
                            (empty? (drawing/bond-ink-contact document ink #{}))
                            (not-any? #(v/boxes-intersect? shifted %) other))))]
        ;; Keep the caption on the side of the label where it was authored.
        (if-let [offset (first (filter clear? (sort-by rank moves)))]
          (update-in document [:objects id :pos] v/translate offset)
          document))
      document)))

(def ^:private arrow-modes
  {"open-angle" {:head-type :open}
   "filled-triangle" {:head-type :solid}
   "filled-bow" {:head-type :solid}
   "dashed-open-angle" {:head-type :open :line-type :dash}
   "failed" {:arrow-type :no-go :no-go :cross}
   "retrosynthetic" {:arrow-type :retrosynthetic :head-type :open}
   "both-ends-filled-triangle" {:arrow-type :both}
   "equilibrium-filled-triangle" {:arrow-type :equilibrium :head :full :tail :full}
   "equilibrium-filled-half-bow" {:arrow-type :equilibrium}
   "equilibrium-open-angle" {:arrow-type :equilibrium :head-type :open}
   "elliptical-arc-arrow-filled-bow" {:head-type :solid}
   "elliptical-arc-arrow-filled-triangle" {:head-type :solid}
   "elliptical-arc-arrow-open-angle" {:head-type :open}
   "elliptical-arc-arrow-open-half-angle" {:arrow-type :fishhook :head-type :open}})

(defn- endpoints [scale positions kind]
  (require! (and (vector? positions) (= 2 (count positions))) (str "Expected two " kind " endpoints"))
  (let [[from to :as points] (mapv #(point scale %) positions)]
    (require! (not= from to) (str "Coincident " kind " endpoints"))
    points))

(defn- elliptical-arc [from to height]
  ;; KET elliptical arrows follow half an ellipse, with a signed rise from the chord.
  (let [center (curves/interpolate from to 0.5)
        across (arrows/normal (v/normalize (v/displacement from to) (abs height)))]
    {:center center :major to :minor (v/translate center across)
     :angle (if (pos? height) -180 180)}))

(defn- reaction-arrow [scale {:keys [mode pos] :as data}]
  (let [appearance (arrow-modes mode)
        elliptical? (and appearance (str/starts-with? mode "elliptical-arc-arrow-"))]
    (check-fields data (cond-> #{:mode :pos} elliptical? (conj :height)) "arrow data")
    (require! appearance (str "Unsupported arrow style " mode))
    (let [[from to] (endpoints scale pos "arrow")
          height (if elliptical? (get data :height 1) 0)]
      (require! (js/Number.isFinite height) "Invalid elliptical arrow height")
      (cond-> (merge {:kind :arrow :from from :to to} appearance)
        (not (zero? height)) (assoc :arc (elliptical-arc from to (* scale height)))
        (= :fishhook (:arrow-type appearance)) (assoc :head (if (neg? height) :half-right :half-left))))))

(defn- simple-object [scale {:keys [mode pos] :as data}]
  (check-fields data #{:mode :pos} "shape data")
  (let [shape ({"rectangle" :rectangle "ellipse" :oval} mode)]
    (require! (or shape (= mode "line")) (str "Unsupported shape " mode))
    (let [[from to] (endpoints scale pos "shape")
          outline (when shape (shapes/from-corners shape from to))]
      (require! (or (nil? shape) outline) (str "Degenerate " mode))
      (or outline {:kind :arrow :arrow-type :none :from from :to to}))))

(defn drawing-object [scale {:keys [type data location prop] :as object}]
  (case type
    "arrow" (do (check-fields object #{:type :data :selected} "arrow")
                (reaction-arrow scale data))
    "simpleObject" (do (check-fields object #{:type :data :selected} "shape")
                       (simple-object scale data))
    "plus" (do (check-fields object #{:type :location :prop :selected} "reaction plus")
               (require! (empty? prop) "Unsupported reaction plus properties")
               (m/plus-mark m/blank (point scale location)))
    "text" (do (check-fields object #{:type :data :selected} "text")
               (check-fields data #{:content :position :pos} "text data")
               (caption scale data))
    (throw (ex-info "KET: Unsupported drawing object" {}))))

(defn read [text]
  (let [{:keys [root] :as ket} (parse-json (str/trim text))
        {:keys [nodes connections templates]} root
        _ (check-fields root #{:nodes :connections :templates} "root")
        _ (require! (and (vector? nodes) (empty? connections) (empty? templates))
                    "Unsupported connections or templates")
        entries (mapv (fn [entry]
                        (let [object (if-let [reference (:$ref entry)] (get ket (keyword reference)) entry)]
                          (require! (map? object) "Missing drawing object")
                          object)) nodes)
        groups (group-by :type entries)
        chemistry (reduce #(add-molecule 1 %1 %2) m/blank (get groups "molecule"))
        scale (/ (get-in m/blank [:style :bond-length]) (or (m/median-bond-length chemistry) 1))
        scaled (update chemistry :nodes update-vals #(update % :pos (fn [p] (mapv (partial * scale) p))))
        document (molfile/validate
                  (reduce (fn [document object]
                            (assoc-in document [:objects (m/next-id document)] (drawing-object scale object)))
                          scaled (remove #(= "molecule" (:type %)) entries)))]
    (reduce clear-caption-labels document (sort-by key (:objects document)))))
