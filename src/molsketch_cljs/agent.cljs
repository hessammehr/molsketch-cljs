(ns molsketch-cljs.agent
  "Inspectable, atomic drawing commands shared by the browser and Node."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.alternative-groups :as alternatives]
            [molsketch-cljs.annotations :as annotations]
            [molsketch-cljs.atom-mapping :as atom-mapping]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.circle-style :as circle-style]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formula-text :as formula-text]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.math-formula :as math-formula]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as reaction-edit]
            [molsketch-cljs.reaction-extension :as reaction-extension]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reaction-suggestions :as reaction-suggestions]
            [molsketch-cljs.structure-search :as structure-search]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.reaction-layout :as reaction-layout]
            [molsketch-cljs.repeat-units :as repeat-units]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.util :as v]))

(defn json [value] (.stringify js/JSON (clj->js value) nil 2))
(defn parse [text] (js->clj (.parse js/JSON text) :keywordize-keys true))

(defn canonical [value]
  (cond (map? value) (mapv (fn [[k v]] [k (canonical v)]) (sort-by (comp pr-str key) value))
        (set? value) (mapv canonical (sort-by pr-str value))
        (sequential? value) (mapv canonical value)
        :else value))

(defn selection-context [document selection]
  ;; Sets compare equal even when an explicit member pick changes their scope.
  (let [[member & more] (sort (groups/selected-members selection))]
    (cond more [document selection (into [member] more)]
          member [document selection member]
          :else [document selection])))

(defn revision [document selection]
  ;; Include opaque source data and selection: a plan must never silently target
  ;; a changed drawing, even when only an unsupported source object changed.
  (let [text (pr-str (canonical (selection-context document selection)))]
    (loop [i 0 hash 2166136261]
      (if (= i (count text)) (str "v1-" (.toString (unsigned-bit-shift-right hash 0) 16) "-" (count text))
        (recur (inc i) (js/Math.imul (bit-xor hash (.charCodeAt text i)) 16777619))))))

(defn- inspect-node [document [id node]]
  (let [properties (concat atoms/chemical-keys
                           [:pos :label :mol-alias :generic-nickname :style :label-visibility
                            :label-alignment :hide-hydrogens? :stereo-group :tetrahedral-order
                            :atom-number :atom-number-hidden? :ring-bond-count :unsaturation :substitution-count
                            :hydrogen-query :stereo-label-hidden? :attachment-point :chemical-symbols])
        dot (drawing/inline-doublet document id)]
    (cond-> (assoc (select-keys (symbols/identify-electrons node) properties) :id id)
      (:abbreviation node) (assoc :expandable? true)
      dot (update :chemical-symbols (fnil conj [])
                  (assoc (select-keys dot [:symbol :electron-id :pos]) :inline? true)))))

(defn inspect [document selection]
  (let [[member & more] (sort (groups/selected-members selection))
        descriptors (seq (cip/descriptors document))
        records (filter #(map? (:properties %)) (m/drawing-records document))
        snapshot
        {:version 1 :revision (revision document selection) :selection (vec (sort selection))
         :style (:style document) :bounds (drawing/bounds document)
         :nodes (mapv (partial inspect-node document) (sort-by key (:nodes document)))
         :bonds (mapv (fn [[id bond]] (assoc (select-keys bond [:order :query-order :display :display2 :double-side :topology :hidden?
                                                              :reaction-center :reaction-center-hidden? :reaction-center-explicit? :z-order :style])
                                           :id id :ends (m/ends bond))) (sort-by key (:bonds document)))
         :crossings (drawing/bond-crossings document)
         :objects (mapv (fn [[id object]]
                          (cond-> (assoc (dissoc object :cdx-path) :id id)
                            (= :raster-artwork (:kind object)) (update :artwork dissoc :base64)
                            (= :math-formula (:kind object)) (dissoc :artwork)))
                        (sort-by key (:objects document)))
         :groups (mapv (fn [[id members]] {:id id :members (vec (sort members))}) (sort-by key (:groups document)))
         :r-groups (mapv (fn [{:keys [title queries items query-bonds] :as definition}]
                           (cond-> {:title title :name (get-in document (conj title :text))
                                    :queries (vec (sort queries)) :members (vec (sort items))
                                    :frames (m/alternative-frames document definition)}
                             (seq query-bonds) (assoc :query-bonds (into (sorted-map) query-bonds))))
                         (:alternative-definitions document))
         :schemes (mapv (fn [[id steps]] {:id id :steps steps}) (sort-by key (:schemes document)))
         :aromatic (mapv (fn [{:keys [boundary fused?] :as system}]
                           {:boundary boundary :fused? fused?
                            :circles (mapv (fn [{:keys [face shape]}]
                                             (let [{:keys [cx cy r stroke stroke-width]} (second shape)]
                                               {:face face :centre [cx cy] :radius r :line-width stroke-width :color stroke}))
                                           (drawing/aromatic-circles document system))})
                         (mapcat :systems (m/current-aromatic document)))
         :ring-fills (mapv #(select-keys % [:face :colour]) (ring-fills/layers document))
         :warnings (into [] (comp (keep :message) (distinct)) (:warnings document))}]
    (cond-> snapshot
      more (assoc :selected-members (into [member] more))
      (and member (not more)) (assoc :selected-member member)
      (seq records) (assoc :sdf-records (mapv (fn [{:keys [nodes name properties]}]
                                              {:atoms (vec (sort nodes)) :title (or name "")
                                               :fields (mapv vec (sort-by key properties))}) records))
      descriptors (assoc :stereochemistry (mapv (fn [[item value]] {:item item :value value})
                                               (sort-by key descriptors))))))

(defn require! [condition message]
  (when-not condition (throw (ex-info message {}))))

(defn finite-number [value description]
  (require! (and (number? value) (js/Number.isFinite value)) (str description " must be a finite number")) value)

(defn point [value]
  (require! (and (vector? value) (= 2 (count value))) "A point must contain two coordinates")
  (mapv #(finite-number % "Coordinate") value))

(defn known-keys! [value allowed]
  (require! (map? value) "Properties must be an object")
  (when-let [unknown (seq (remove (set allowed) (keys value)))]
    (throw (ex-info (str "Unknown properties: " (str/join ", " (map name unknown))) {}))) value)

(defn choice [value choices description]
  (let [value (when value (keyword value))]
    (require! (contains? choices value) (str "Unknown " description ": " value)) value))

(def style-keys [:bond-length :line-width :bold-width :bond-spacing :bond-spacing-abs :margin :hash-spacing :font :font-size :color])
(defn style [value]
  (known-keys! value style-keys)
  (doseq [[key value] value]
    (case key
      :font (require! (and (string? value) (not (str/blank? value))) "Font must be a name")
      :color (require! (and (string? value) (re-matches #"#[0-9a-fA-F]{6}" value)) "Colour must be #RRGGBB")
      :bond-spacing (require! (and (m/relative-spacing? value) (pos? value))
                              "Relative bond spacing must be greater than zero and at most 32.767")
      :bond-spacing-abs (require! (or (nil? value) (and (finite-number value "Absolute bond spacing") (pos? value)))
                                 "Absolute bond spacing must be positive or null")
      (require! (and (finite-number value (name key)) (if (= key :margin) (>= value 0) (> value 0)))
                (str (name key) " must be positive")))) value)

(def ^:private shape-fields {:filled :filled? :dashed :dashed? :bold :bold?})

(defn- shape-appearance [document object {:keys [properties] :as command}]
  (let [flags (when (contains? command :properties)
                (known-keys! properties (keys shape-fields))
                (into {} (map (fn [[field value]]
                                (require! (boolean? value) (str (name field) " must be true or false"))
                                [(shape-fields field) value]))
                      properties))
        object (cond-> object
                 (seq flags) (shapes/with-appearance flags)
                 (:style command) (m/restyle (style (:style command))))]
    (if (contains? command :corner-radius)
      (let [radius (finite-number (:corner-radius command) "Corner radius")
            style (drawing/style document object)]
        (require! (= :rectangle (:shape object)) "Only rectangles have a corner radius")
        (require! (not (neg? radius)) "Corner radius must be nonnegative")
        (require! (pos? (:line-width style)) "Corner rounding needs a positive line width")
        (shapes/with-corner-radius object style radius))
      object)))

(defn caption-properties [caption command & [default-formula?]]
  (let [{:keys [text runs text-anchor formula line-spacing wrap-width]} command
        line-spacing (if (string? line-spacing) (keyword line-spacing) line-spacing)
        explicit-runs? (contains? command :runs)]
    (when (contains? command :formula)
      (require! (boolean? formula) "Caption formula must be true or false"))
    (require! (captions/line-spacing? line-spacing) "Caption line spacing must be auto, variable, 0.1–1638.35 pt, or null")
    (require! (or (nil? wrap-width) (captions/wrap-width? wrap-width))
              "Caption wrap width must be a whole number from 1 to 32767 pt or null")
    (when (contains? command :text)
      (require! (and (not explicit-runs?) (string? text) (not (str/blank? text)))
                "Use nonempty caption text or styled runs"))
    (when explicit-runs?
      (require! (and (vector? runs) (seq runs)) "Caption runs must be a nonempty array")
      (doseq [run runs]
        (known-keys! run [:text :font :size :color :face])
        (require! (string? (:text run)) "Caption runs need text")
        (when (contains? run :face)
          (let [face (:face run)]
            (require! (and (js/Number.isInteger face) (<= 0 face 103)
                           (zero? (bit-and face (bit-not 103))) (not= 96 (bit-and face 96)))
                      "Unsupported caption face")))
        (style (cond-> (select-keys run [:font :color]) (contains? run :size) (assoc :font-size (:size run))))))
    (let [edited (cond-> caption
                   (contains? command :text) (captions/with-runs (captions/change-text (captions/editing-runs caption) text))
                   explicit-runs? (captions/with-runs (captions/compact runs))
                   (:style command) (update :style merge (style (:style command)))
                   (some #(contains? (:style command) %) [:font :font-size]) (dissoc :wrap-breaks)
                   (contains? command :line-spacing) (captions/with-line-spacing line-spacing)
                   (and (contains? command :wrap-width) (captions/wrap-width-change? caption wrap-width))
                   (captions/with-wrap-width wrap-width)
                   (some? text-anchor) (assoc :text-anchor (name (choice text-anchor #{:start :middle :end} "text anchor")))
                   (some? formula) (assoc :formula-format? formula))
          edited (cond
                   (or (:formula-format? edited) (and (nil? formula) default-formula?))
                   (let [runs (formula-text/format-runs (captions/runs edited))]
                     (cond-> (captions/with-runs edited runs)
                       (some :auto-script? runs) (assoc :formula-format? true)))
                   (false? formula) (captions/with-runs edited (formula-text/clear-automatic (captions/runs edited)))
                   :else edited)]
      (require! (not (str/blank? (:text edited))) "Caption text must not be empty")
      edited)))

(defn atom-properties [value]
  (known-keys! value (concat (remove #{:element-list} atoms/chemical-keys)
                            [:label :mol-alias :style :label-face :label-visibility :label-alignment :hide-hydrogens?
                             :atom-number :atom-number-hidden? :ring-bond-count :unsaturation :substitution-count :hydrogen-query]))
  (when (contains? value :label) (require! (or (nil? (:label value)) (string? (:label value))) "Label must be text or null"))
  (when (contains? value :atom-number)
    (require! (or (nil? (:atom-number value)) (string? (:atom-number value))) "Atom number must be text or null"))
  (when (contains? value :substitution-count)
    (require! (or (nil? (:substitution-count value)) (string? (:substitution-count value)))
              "Substitution count must be text or null"))
  (when (contains? value :label-face)
    (require! (#{0 1 2 3} (:label-face value)) "Label face must be 0 (regular), 1 (bold), 2 (italic), or 3 (bold italic)"))
  (let [props (cond-> value
                (contains? value :mol-alias) (update :mol-alias atoms/mol-alias)
                (contains? value :atom-number) (update :atom-number #(when-not (str/blank? %) (str/trim %)))
                (:ring-bond-count value) (update :ring-bond-count #(choice % (set (keys atom-query/ring-bond-counts)) "ring-bond count"))
                (:unsaturation value) (update :unsaturation #(choice % (set (keys atom-query/unsaturation-modes)) "unsaturation query"))
                (contains? value :substitution-count) (update :substitution-count atom-query/parse-substitution)
                (contains? value :elem) (update :elem keyword)
                (string? (:label value)) (as-> p (merge (zipmap (conj atoms/chemical-keys :label) (repeat nil))
                                                       (atoms/parse-label (:label value)) (dissoc p :label)))
                (:label-visibility value) (update :label-visibility #(choice % #{:auto :show} "carbon visibility"))
                (:label-alignment value) (update :label-alignment #(choice % atoms/label-alignments "label alignment"))
                (:style value) (update :style style))]
    (when-let [element (:elem props)]
      (if (:element-list props)
        (require! (= :* element) "An atom list replaces the element")
        (require! (atoms/element-set element) "Unknown element")))
    (doseq [[key low high] [[:charge -128 127] [:isotope 1 65535] [:radical 0 3] [:hydrogen-count 0 14] [:hydrogen-query 0 4]]
            :let [value (get props key)] :when (some? value)]
      (require! (and (js/Number.isInteger value) (<= low value high)) (str (name key) " is out of range")))
    (when (contains? props :hide-hydrogens?) (require! (boolean? (:hide-hydrogens? props)) "hide-hydrogens? must be true or false"))
    (when (contains? props :atom-number-hidden?)
      (require! (boolean? (:atom-number-hidden? props)) "atom-number-hidden? must be true or false"))
    props))

(defn bond-properties [value]
  (known-keys! value [:order :query-order :display :display2 :double-side :topology
                     :reaction-center :reaction-center-hidden? :z-order :style])
  (when (contains? value :order) (require! (#{1 1.5 2 3} (:order value)) "Bond order must be 1, 1.5, 2, or 3"))
  (when (contains? value :double-side)
    (require! (contains? #{nil -1 0 1} (:double-side value)) "double-side must be -1, 0, 1, or null"))
  (when (contains? value :reaction-center-hidden?)
    (require! (boolean? (:reaction-center-hidden? value)) "reaction-center-hidden? must be true or false"))
  (when-let [layer (:z-order value)]
    (require! (and (js/Number.isInteger layer) (<= -32768 layer 32767)) "Bond drawing order must be a signed 16-bit integer"))
  (cond-> value
    (some? (:display value)) (update :display #(choice % #{:solid :wedge :wedge-end :hash :hash-end :bold :dash :wavy :hollow :hollow-end
                                                          :dative :dative-end} "bond display"))
    (some? (:display2 value)) (update :display2 #(choice % #{:solid :dash} "secondary bond display"))
    (some? (:topology value)) (update :topology #(choice % m/bond-topologies "bond query topology"))
    (some? (:query-order value)) (update :query-order #(choice % m/bond-order-queries "bond query order"))
    (some? (:reaction-center value)) (update :reaction-center #(choice % m/reacting-centres "reacting-centre type"))
    (:style value) (update :style style)))

(defn reference [context kind id]
  (let [[bound-kind bound-id] (when (string? id) (get-in context [:ids id]))
        id (if (string? id) (do (require! (= kind bound-kind) (str "Unknown " (name kind) " alias: " id)) bound-id) id)]
    (require! (contains? (get-in context [:document kind]) id) (str "Missing " (name kind) " id: " id)) id))

(defn- item-reference [context item]
  (require! (and (vector? item) (= 2 (count item))) "An item is [kind, id]")
  (let [[kind id] item kind (choice kind #{:nodes :bonds :objects :groups} "item kind")]
    [kind (reference context kind id)]))

(defn items [context value]
  (let [result (cond (= value "all") (m/all-items (:document context))
                     (nil? value) (:selection context)
                     :else (do (require! (vector? value) "Items must be an array or all")
                               (into #{} (map (partial item-reference context)) value)))]
    (m/expand-selection (:document context) result)))

(defn targets [context command]
  (let [selection (items context (:items command))]
    (require! (seq selection) "Select items first, or supply explicit items") selection))

(defn- chemical-targets [context command]
  (if (some? (:items command))
    (targets context command)
    (let [selected (:selection context)
          groups (into #{} (filter #(= :groups (first %))) selected)]
      (require! (seq selected) "Select items first, or supply explicit items")
      ;; Matching can select individual atoms or bonds within a group.
      (into selected (m/expand-selection (:document context) groups)))))

(defn bind-id [context name kind id]
  (if (nil? name) context
    (do (require! (and (string? name) (not (str/blank? name))) "An alias must be a nonempty string")
        (require! (not (contains? (:ids context) name)) (str "Alias is already used: " name))
        (assoc-in context [:ids name] [kind id]))))

(defn bind-ids [context names kind ids]
  (if (nil? names) context
    (do (require! (and (vector? names) (= (count names) (count ids))) "Aliases must contain one entry per atom or bond")
        (reduce (fn [context [name id]] (bind-id context name kind id)) context (map vector names ids)))))

(defn placed [context document selection command]
  (let [ids (fn [kind] (sort (keep #(when (= kind (first %)) (second %)) selection)))]
    (cond-> (assoc context :document document :selection selection)
      (contains? command :atoms) (bind-ids (:atoms command) :nodes (ids :nodes))
      (contains? command :bonds) (bind-ids (:bonds command) :bonds (ids :bonds)))))

(defn reaction-step [context step]
  (known-keys! step (conj (vec reactions/roles) :follow-participants))
  (doseq [[_ entries] (dissoc step :follow-participants)] (require! (vector? entries) "Reaction roles must be arrays"))
  (when (contains? step :follow-participants)
    (require! (boolean? (:follow-participants step)) "follow-participants must be true or false"))
  (let [document (:document context)
        following? (:follow-participants step)
        node #(reference context :nodes %)
        object #(reference context :objects %)
        molecule (fn [value]
                   (let [seeds (if (vector? value) value [value])]
                     (require! (seq seeds) "A participant needs at least one atom")
                     (vec (into (sorted-set) (mapcat #(reactions/molecule document (node %))) seeds))))
        condition (fn [item]
                    (require! (and (vector? item) (= 2 (count item))) "A condition is [nodes, atoms] or [objects, id]")
                    (case (choice (first item) #{:nodes :objects} "condition kind")
                      :nodes {:atoms (molecule (second item))}
                      :objects {:object (object (second item))}))
        roles [[m/reaction-molecule-roles molecule] [m/reaction-object-roles object]
               [m/reaction-condition-roles condition]
               [m/reaction-map-roles (fn [pair]
                                       (require! (and (vector? pair) (= 2 (count pair))) "An atom map needs two atom ids")
                                       (mapv node pair))]]
        step (into {} (for [[fields resolve] roles field fields] [field (mapv resolve (get step field))]))]
    (when-let [error (reactions/authored-step-error document step)]
      (throw (ex-info error {})))
    (if following?
      (do (require! (reactions/participant-arrow document step)
                    "Follow participants needs one reaction arrow and at least one molecule")
          (assoc step :follow-participants? true))
      step)))

(defn- arrow-anchor [context {:keys [atom bond pair electron fraction] :as command}]
  (let [atom? (contains? command :atom)
        bond? (contains? command :bond)
        pair? (contains? command :pair)
        electron? (contains? command :electron)]
    (require! (not (and atom? bond?)) "Choose either an atom or a bond")
    (require! (or atom? (not pair?)) "A lone pair needs its atom")
    (require! (or atom? (not electron?)) "An electron needs its atom")
    (require! (not (and pair? electron?)) "Choose one electron mark")
    (require! (or bond? (not (contains? command :fraction))) "A fraction needs a bond")
    (cond
      atom? (let [id (reference context :nodes atom)
                  node (get-in context [:document :nodes id])]
              (when pair?
                (require! (symbols/pair-by-id node pair)
                          "Choose a lone pair present on the atom"))
              (when electron?
                (require! (and (some? electron)
                               (or (symbols/electron-by-id (symbols/identify-electrons node) electron)
                                   (= electron (:electron-id (drawing/inline-doublet (:document context) id)))))
                          "Choose an electron dot present on the atom"))
              (cond-> {:item [:nodes id]}
                pair? (assoc :pair-id pair)
                electron? (assoc :electron-id electron)))
      bond? (let [id (reference context :bonds bond)
                  fraction (finite-number (:fraction command 0.5) "Bond fraction")]
              (require! (<= 0 fraction 1) "Bond fraction must be between zero and one")
              {:item [:bonds id] :fraction fraction}))))

(def command-keys
  {"select" [:items :scope] "invert-selection" [] "select-matching" [:item :scope]
   "select-ring" [:at :atom :scope :add]
   "select-reaction" [:arrow :scope] "find-structure" [:smiles :items :match]
   "add-atom" [:id :pos :properties] "add-bond" [:id :ends :properties]
   "add-branches" [:atom :atoms :bonds :allow-overlap]
   "join" [:from :to :id :fit]
   "fuse-rings" [:from :to :id :fit]
   "copy-branch" [:bond :root :atom :angle :id]
   "move-branch" [:bond :root :atom :angle :id]
   "chain" [:id :at :atom :bonds :angle :flip :join :allow-crossings :allow-overlap :free-angle]
   "bridge" [:ends :length :elements :side :allow-overlap :atoms :bonds]
   "ring" [:at :atom :bond :attach-to :size :angle :side :alternating :allow-crossings :allow-overlap :atoms :bonds :attachment]
   "fill-ring" [:at :color]
   "number-atoms" [:atoms :start]
   "set-atom" [:id :properties] "set-atom-labels" [:items :properties]
   "set-bond-dimensions" [:items :dimensions]
   "format-bonds" [:items :bold :hollow-wedges :double-side]
   "adjust-charge" [:id :delta :circled] "set-bond" [:id :properties] "set-bonds" [:items :properties]
   "crossing-order" [:over :under]
   "lone-pair" [:id :toward :enabled :pair :allow-overlap] "move-electron" [:id :electron :at]
   "overall-charge" [:id :pos :charge :style]
   "invert-stereocentre" [:id]
   "invert-stereocentres" [:items]
   "draw-as-chair" [:id :conformation]
   "mark-stereo-unknown" [:id]
   "stereo-group" [:items :group :show-label]
   "stereochemistry" [:items :show]
   "condense" [:id :items :label :atom] "expand" [:items :allow-overlap] "replace-group" [:id :label]
   "define-r-group" [:id :query :query-bonds :ports :name]
   "caption" [:id :pos :arrow :side :text :runs :style :text-anchor :formula :line-spacing :wrap-width]
   "analysis-caption" [:id :items :pos :fields]
   "set-caption" [:id :text :runs :style :text-anchor :formula :line-spacing :wrap-width :side]
   "format-captions" [:items :properties]
   "match-caption-size" [:items :sample] "match-text-size" [:items :sample]
   "math-formula" [:id :pos :tex :point-size :style] "set-math-formula" [:id :tex :point-size :style]
   "plus" [:id :pos :style :link]
   "shape" [:id :shape :from :to :properties :style :corner-radius] "set-shape" [:id :properties :style :corner-radius]
   "brackets" [:id :shape :from :to :style]
   "move-bracket-annotation" [:id :at]
   "arrow" [:id :from :to :control :control2 :bend :arrow-type :style :equilibrium-ratio :shaft-spacing :head-profile]
   "set-arrow" [:id :properties :allow-overlap]
   "set-arrow-handle" [:id :handle :at :follow-conditions :allow-overlap]
   "attach-arrow" [:id :end :atom :bond :pair :electron :fraction :allow-overlap]
   "link-arrow" [:arrow :reactant :product :scheme :join-schemes]
   "unlink-reaction-step" [:arrow]
   "retarget-reaction-end" [:id :end :atom :participant :scope] "move-reaction-condition" [:id :atom :atoms :arrow :side]
   "copy-reaction-conditions" [:captions :atoms :arrow :side]
   "unlink-reaction-artwork" [:kind :items]
   "set-equilibrium" [:id :equilibrium-ratio :shaft-spacing :allow-overlap]
   "translate" [:items :delta :follow-conditions :allow-overlap :snap-angle] "rotate" [:items :center :angle :allow-overlap]
   "scale" [:items :center :factor :allow-overlap]
   "rotate-branch" [:bond :fixed :angle :allow-overlap]
   "reflect-branch" [:bond :fixed :allow-overlap]
   "resize-bond" [:bond :fixed :length]
   "insert-bond-atom" [:bond :element :fixed :bend :id :allow-overlap]
   "remove-linker" [:atom :fixed :id :allow-overlap]
   "flip-alkene" [:bond :fixed :allow-overlap]
   "transform" [:items :at :angle :factor :pivot-atom :allow-overlap]
   "resize-artwork" [:id :width :height :allow-overlap]
   "group" [:id :items] "ungroup" [:items] "reaction" [:id :scheme :steps]
   "infer-reaction" [:id :items] "layout-reaction" [:scheme] "reverse-reaction" [:scheme :step] "map-reaction" [:scheme :step]
   "extend-reaction" [:id :items :at :arrow :atoms :bonds :side :allow-overlap :snap-angle]
   "insert-intermediate" [:id :arrow :atom]
   "unlink-reaction-participant" [:arrow :atom]
   "repeat-unit" [:items :shape :label :connectivity]
   "remove-repeat-unit" [:items]
   "aromatic" [:mode :items] "style-aromatic-circle" [:at :radius :line-width :color] "restore-aromatic-orders" [:items]
   "template" [:name :at :atom :bond :anchor :edge :side :reverse :angle :atoms :bonds :attachment :share-atom :allow-overlap]
   "hydrogens" [:mode :items]
   "duplicate" [:items :offset] "reflect" [:items :axis :allow-overlap] "align" [:items :mode :to :allow-overlap]
   "distribute" [:items :axis :gap :anchor :allow-overlap]
   "layer-artwork" [:items :direction]
   "orient-bond" [:bond :mode :to :angle :allow-overlap]
   "align-by-atom" [:atom :axis :to :allow-overlap]
   "match-bond-length" [:bond :to :allow-overlap] "match-bond-style" [:bond :to]
   "match-arrow-stroke" [:items :to :allow-overlap]
   "style" [:items :scope :properties] "delete" [:items] "insert" [:text :filename :offset :atoms :bonds :match-style :link-steps]
   "clean" [:items] "clean-branch" [:bond :fixed] "set-sdf-data" [:atom :title :fields]})

(defn- layout-options [{:keys [allow-overlap] :or {allow-overlap false}}]
  (require! (boolean? allow-overlap) "allow-overlap must be true or false")
  {:allow-overlap? allow-overlap})

(defn execute [context {:keys [op id properties] :as command}]
  (let [document (:document context)]
    (require! (contains? command-keys op) (str "Unknown operation: " op))
    (known-keys! command (conj (get command-keys op) :op))
    (case op
      "select" (let [scope (choice (:scope command "group") #{:group :member} "selection scope")
                     requested (:items command)]
                 (assoc context :selection
                        (if (= :member scope)
                          (do (require! (and (vector? requested) (= 1 (count requested))) "Select one atom, bond or object")
                              (let [item (item-reference context (first requested))]
                                (require! (not= :groups (first item)) "Select one atom, bond or object")
                                (groups/item-selection (:groups document) item)))
                          (items context requested))))
      "invert-selection" (assoc context :selection (selection/invert-items document (:selection context)))
      "select-matching" (let [target (item-reference context (:item command))
                              scope (choice (:scope command "drawing") #{:drawing :selection} "matching scope")
                              matches (selection/chemical-matches document target
                                                                    (when (= scope :selection) (:selection context)))]
                          (require! (some? matches) "Choose an atom with an element or a bond")
                          (assoc context :selection matches))
      "select-ring" (let [by-atom? (contains? command :atom)
                          _ (require! (not= by-atom? (contains? command :at)) "Supply either an interior point or an atom")
                          scope (choice (:scope command (if by-atom? "system" "face")) #{:face :system} "ring scope")
                          _ (require! (or (not by-atom?) (= scope :system)) "Use an interior point to select one face")
                          add? (:add command false)
                          _ (require! (boolean? add?) "add must be true or false")
                          face (when-not by-atom? (ring-fills/at document (point (:at command))))
                          seed (if by-atom? (reference context :nodes (:atom command)) (first face))
                          atoms (if (= scope :system) (when seed (ring-fills/ring-system document seed)) face)
                          picked (selection/ring-items document atoms)]
                      (require! (seq picked) (if by-atom? "The atom must belong to a ring" "The point must be inside a bounded ring"))
                      (assoc context :selection (if add? (selection/add-members document (:selection context) picked) picked)))
      "set-sdf-data" (let [atom (reference context :nodes (:atom command))]
                       (assoc context :document (sdf-data/set-record document atom (:title command) (:fields command))))
      "select-reaction" (let [arrow (reference context :objects (:arrow command))
                              scope (choice (:scope command "step") #{:step :route} "reaction selection scope")
                              selection (reactions/linked-items document arrow scope)]
                          (require! selection (str "Choose an arrow that identifies one reaction " (name scope)))
                          (assoc context :selection selection))
      "join" (let [from (reference context :nodes (:from command))
                   to (reference context :nodes (:to command))
                   fit? (:fit command false)
                   _ (require! (boolean? fit?) "fit must be true or false")
                   {joined :document :keys [vertex]} (if fit?
                                                     (templates/fit-atom-join document from to)
                                                     {:document (construction/join-atoms document from to) :vertex to})
                   _ (require! vertex "Choose separate fragments with compatible attachment atoms and room for the join")
                   discarded (if (= vertex from) to from)
                   selection (m/molecular-items joined (m/component joined vertex))]
               (cond-> (-> context (assoc :document joined :selection selection) (bind-id id :nodes vertex))
                 fit? (update :ids update-vals #(if (= [:nodes discarded] %) [:nodes vertex] %))))
      "fuse-rings" (let [from (reference context :bonds (:from command))
                         to (reference context :bonds (:to command))
                         ring (templates/moving-ring document from nil)
                         _ (require! ring "Choose the outside edge of the moving ring")
                         fit? (:fit command false)
                         _ (require! (boolean? fit?) "fit must be true or false")
                         {drawing :document :keys [selection shared]} (templates/fuse-moving-ring document ring to {:fit? fit?})
                         {:keys [document]} (reaction-geometry/reflow-edited-participants document drawing)]
                     (-> context (assoc :document document :selection selection)
                         (update :ids update-vals (fn [[kind :as item]] [kind (get shared item (second item))]))
                         (bind-id id :bonds to)))
      "ring" (let [_ (require! (= 1 (count (filter #(contains? command %) [:at :atom :bond :attach-to])))
                              "Supply one ring position, shared atom, shared bond, or attachment atom")
                   _ (require! (not (and (contains? command :angle) (contains? command :bond))) "A fused ring uses side, not angle")
                   _ (require! (or (not (contains? command :side)) (contains? command :bond)) "Ring side needs a shared bond")
                   _ (require! (or (not (contains? command :attachment)) (contains? command :attach-to))
                               "An attachment alias needs an attachment atom")
                   _ (when (contains? command :alternating) (require! (boolean? (:alternating command)) "alternating must be true or false"))
                   _ (when (contains? command :allow-crossings)
                       (require! (boolean? (:allow-crossings command)) "allow-crossings must be true or false"))
                   _ (when (contains? command :allow-overlap)
                       (require! (boolean? (:allow-overlap command)) "allow-overlap must be true or false"))
                   options (cond-> {:size (:size command 6) :alternating? (:alternating command false)
                                    :allow-crossings? (:allow-crossings command false)
                                    :allow-overlap? (:allow-overlap command false)}
                             (contains? command :at) (assoc :at (point (:at command)))
                             (contains? command :atom) (assoc :atom (reference context :nodes (:atom command)))
                             (contains? command :bond) (assoc :bond (reference context :bonds (:bond command)))
                             (contains? command :attach-to) (assoc :attach-to (reference context :nodes (:attach-to command)))
                             (contains? command :angle) (assoc :angle (finite-number (:angle command) "Angle"))
                             (contains? command :side) (assoc :side (choice (:side command) #{:left :right} "ring side")))
                   {result :document :keys [selection atoms bonds attachment]} (editor/build-ring document options)]
               (-> context (assoc :document result :selection selection)
                   (bind-ids (:atoms command) :nodes atoms) (bind-ids (:bonds command) :bonds bonds)
                   (bind-id (:attachment command) :bonds attachment)))
      "bridge" (let [{:keys [ends elements side allow-overlap]} command
                     _ (require! (and (vector? ends) (= 2 (count ends))) "Choose two atom IDs to connect")
                     _ (when (contains? command :elements)
                         (require! (vector? elements) "Bridge elements must be an array"))
                     _ (when (contains? command :allow-overlap)
                         (require! (boolean? allow-overlap) "allow-overlap must be true or false"))
                     options (cond-> {:ends (mapv #(reference context :nodes %) ends)
                                      :length (:length command 1) :allow-overlap? allow-overlap}
                               elements (assoc :elements (mapv #(choice % atoms/atomic-numbers "bridge element") elements))
                               side (assoc :side (choice side #{:left :right} "bridge side")))
                     {result :document selection :selection atoms :atoms bonds :bonds} (editor/build-bridge document options)]
                 (-> context (assoc :document result :selection selection)
                     (bind-ids (:atoms command) :nodes atoms) (bind-ids (:bonds command) :bonds bonds)))
      "chain" (let [_ (require! (not= (contains? command :at) (contains? command :atom)) "Supply a chain start point or atom, exclusively")
                    _ (when (contains? command :flip) (require! (boolean? (:flip command)) "flip must be true or false"))
                    _ (doseq [key [:allow-crossings :allow-overlap :free-angle] :when (contains? command key)]
                        (require! (boolean? (get command key)) (str (name key) " must be true or false")))
                    options (cond-> {:bonds (:bonds command) :angle (finite-number (:angle command 0) "Angle") :flip? (:flip command)
                                     :allow-crossings? (:allow-crossings command) :allow-overlap? (:allow-overlap command)
                                     :free-angle? (:free-angle command)}
                              (contains? command :at) (assoc :at (point (:at command)))
                              (contains? command :atom) (assoc :atom (reference context :nodes (:atom command)))
                              (contains? command :join) (assoc :join (reference context :nodes (:join command))))
                    {:keys [document selection atoms]} (editor/build-chain document options)]
                (-> context (assoc :document document :selection selection) (bind-id id :nodes (peek atoms))))
      "add-branches" (let [atom (reference context :nodes (:atom command))
                           overlap? (:allow-overlap command false)
                           _ (require! (boolean? overlap?) "allow-overlap must be true or false")
                           {:keys [document atoms bonds]} (editor/build-branches document atom {:allow-overlap? overlap?})
                           selection (into (into #{} (map #(vector :nodes %) atoms))
                                           (map #(vector :bonds %)) bonds)]
                       (-> context
                           (assoc :document document :selection selection)
                           (bind-ids (:atoms command) :nodes atoms)
                           (bind-ids (:bonds command) :bonds bonds)))
      "add-atom" (let [[document atom-id] (m/add-atom document (point (:pos command))
                                                    (atoms/update-node {} (atom-properties (or properties {}))
                                                                       (get-in document [:style :font])))]
                   (-> context (assoc :document document) (bind-id id :nodes atom-id)))
      "add-bond" (let [ends (:ends command)
                       _ (require! (and (vector? ends) (= 2 (count ends))) "A bond needs two atom ids")
                       [a b] (mapv #(reference context :nodes %) ends)
                       _ (require! (and (not= a b) (not-any? #(= #{a b} (set (:nodes %))) (vals (:bonds document))))
                                   "Atoms must be distinct and not already bonded")
                       bond-id (m/next-id document)
                       properties (bond-properties (or properties {}))
                       connect (if (m/dative-bond? properties) construction/draw-bond m/connect)]
                   (-> context (assoc :document (editor/space-around-atom (connect document a b properties) b))
                       (bind-id id :bonds bond-id)))
      "set-atom" (let [properties (atom-properties properties)
                       atom-id (reference context :nodes id)
                       node (atoms/update-atom document atom-id properties)]
                   (assoc context :document (editor/edit-atom-label document atom-id node properties)))
      "set-atom-labels"
      (let [_ (known-keys! properties editor/atom-label-properties)
            _ (when-let [style (:style properties)] (known-keys! style #{:font :font-size :color}))
            ids (m/selection-nodes document (chemical-targets context command))]
        (assoc context :document (editor/edit-atom-labels document ids (atom-properties properties))))
      "replace-group" (let [atom-id (reference context :nodes id)
                            label (:label command)]
                        (require! (string? label) "Enter a replacement group or element")
                        (assoc context :document (editor/replace-group document atom-id (atom-properties {:label label}))))
      "adjust-charge" (let [atom-id (reference context :nodes id)
                            {:keys [delta circled]} command]
                        (require! (or (#{-1 1} delta) (and (= 0 delta) (boolean? circled)))
                                  "Charge delta must be -1 or 1, or 0 with a notation choice")
                        (when (contains? command :circled)
                          (require! (boolean? circled) "circled must be true or false"))
                        (if (zero? delta)
                          (do (require! (= 1 (abs (get-in document [:nodes atom-id :charge] 0)))
                                        "Choose a formal charge of +1 or −1")
                              (update context :document annotations/set-charge-notation atom-id circled))
                          (update context :document annotations/adjust-charge atom-id delta circled)))
      "crossing-order" (update context :document drawing/set-crossing-order
                               (reference context :bonds (:over command))
                               (reference context :bonds (:under command)))
      "lone-pair" (let [atom-id (reference context :nodes id)
                        enabled (:enabled command true)
                        pair (when (contains? command :pair)
                               (let [mark (symbols/pair-by-id (get-in document [:nodes atom-id]) (:pair command))]
                                 (require! mark "Choose a lone pair present on the atom")
                                 mark))]
                    (require! (boolean? enabled) "enabled must be true or false")
                    (let [toward (when (or enabled (nil? pair)) (point (:toward command)))]
                      (update context :document annotations/set-lone-pair atom-id toward enabled pair (layout-options command))))
      "move-electron" (let [atom (reference context :nodes id)
                            document (update-in document [:nodes atom] symbols/identify-electrons)
                            target (when-let [electron (:electron command)]
                                     (annotations/resolve-mark document {:atom atom :symbol :electron :electron-id electron}))]
                        (require! target "Choose an electron dot present on the atom")
                        (assoc context :document
                               (annotations/move-mark document target (v/displacement (:pos target) (point (:at command))))))
      "overall-charge" (let [object-id (m/next-id document)
                             charge (:charge command)
                             _ (require! (and (js/Number.isInteger charge) (<= 1 (abs charge) 127)) "Enter a nonzero overall charge up to 127")
                             mark (annotations/overall-charge document (point (:pos command)) charge)]
                         (-> context
                             (assoc-in [:document :objects object-id]
                                       (cond-> mark (:style command) (assoc :style (style (:style command)))))
                             (bind-id id :objects object-id)))
      "move-bracket-annotation"
      (let [item [:objects (reference context :objects id)]
            bracket (first (brackets/annotation-targets document #{item}))
            mark (annotations/resolve-mark document {:bracket bracket})]
        (require! mark "Choose a bracket with a charge or transition-state mark")
        (require! (contains? command :at) "Give the new drawing position or null to reset it")
        (if (nil? (:at command))
          (update-in context [:document :objects bracket] dissoc :annotation-pos)
          (update context :document annotations/move-mark mark (v/displacement (:pos mark) (point (:at command))))))
      "set-bond" (update context :document editor/edit-bonds [(reference context :bonds id)] (bond-properties properties))
      "set-bonds" (let [ids (m/bonds-in-selection document (chemical-targets context command))]
                    (require! (seq ids) "Select bonds or both endpoints of a bond")
                    (update context :document editor/edit-bonds ids (bond-properties properties)))
      "format-bonds"
      (let [ids (m/bonds-in-selection document (chemical-targets context command))
            fields (select-keys command [:bold :hollow-wedges :double-side])]
        (require! (seq ids) "Select bonds or both endpoints of a bond")
        (require! (seq fields) "Supply a bond format")
        (doseq [key [:bold :hollow-wedges] :when (contains? fields key)]
          (require! (boolean? (fields key)) (str (name key) " must be true or false")))
        (bond-properties (select-keys fields [:double-side]))
        (update context :document editor/format-bond-strokes ids
                (set/rename-keys fields {:bold :bold? :hollow-wedges :wedge-outline?})))
      "set-bond-dimensions"
      (let [ids (m/bonds-in-selection document (chemical-targets context command))
            fields (known-keys! (:dimensions command) (map first editor/bond-dimensions))]
        (require! (seq ids) "Select bonds or both endpoints of a bond")
        (assoc context :document (editor/set-bond-dimensions document ids (update-vals fields str))))
      "number-atoms" (let [ids (:atoms command)]
                       (require! (and (vector? ids) (seq ids)) "List the atoms in numbering order")
                       (assoc context :document
                              (atoms/number-atoms document (mapv #(reference context :nodes %) ids) (:start command 1))))
      "insert-bond-atom" (let [bond (reference context :bonds (:bond command))
                               element (choice (:element command "C") (set arrange/insertion-elements) "inserted element")
                               fixed (when-let [endpoint (:fixed command)] (reference context :nodes endpoint))
                               bend (when-let [bend (:bend command)] (choice bend #{:left :right} "bend"))
                               {:keys [document atom ring-size]} (arrange/insert-atom-into-bond document bond {:element element :fixed fixed :bend bend})]
                           (-> context (assoc :document document :selection #{[:nodes atom]} :ring-resize? (some? ring-size))
                               (bind-id id :nodes atom)))
      "remove-linker" (let [atom (reference context :nodes (:atom command))
                            fixed (when-let [endpoint (:fixed command)] (reference context :nodes endpoint))
                            {:keys [document bond ring-size]} (arrange/remove-linker document atom fixed)]
                        (-> context (assoc :document document :selection #{[:bonds bond]} :ring-resize? (some? ring-size))
                            (bind-id id :bonds bond)))
      "draw-as-chair" (let [conformation (choice (:conformation command "preferred") #{:preferred :opposite} "chair conformation")]
                        (-> (chemistry/draw-as-chair document (reference context :bonds id) conformation)
                            (.then #(assoc context :document %))))
      "invert-stereocentre" (-> (chemistry/invert-stereocentre document (reference context :nodes id))
                               (.then #(assoc context :document %)))
      "invert-stereocentres" (let [ids (m/inversion-targets document (targets context command))]
                                (-> (chemistry/invert-stereocentres document ids)
                                    (.then #(assoc context :document %))))
      "mark-stereo-unknown" (-> (chemistry/mark-stereo-unknown document (reference context :nodes id))
                               (.then #(assoc context :document %)))
      "stereo-group" (let [changes (select-keys command [:group :show-label])
                           ids (m/stereo-targets document (targets context command))]
                       (require! (seq changes) "Supply a group or label visibility")
                       (when (contains? changes :show-label)
                         (require! (boolean? (:show-label changes)) "show-label must be true or false"))
                       (-> (chemistry/edit-stereo document ids changes)
                           (.then #(assoc context :document %))))
      "stereochemistry" (let [show (:show command)]
                          (require! (boolean? show) "show must be true or false")
                          (-> (cip/set-visibility document (targets context command) show)
                              (.then #(assoc context :document %))))
      "condense" (let [label (:label command)
                       _ (require! (string? label) "Condense needs a label")
                       root (when-let [atom (:atom command)] (reference context :nodes atom))
                       [document root] (editor/condense-selection document (targets context command) label root)]
                   (-> context (assoc :document document :selection #{[:nodes root]}) (bind-id id :nodes root)))
      "expand" (let [selection (targets context command) ids (abbreviations/expandable-ids document selection)
                     _ (require! (seq ids) "Select an expandable abbreviation first")
                     expanded (reduce abbreviations/expand document ids)]
                 (assoc context :document expanded :selection (into selection (set/difference (m/all-items expanded) (m/all-items document)))))
      "define-r-group" (let [query (reference context :nodes (:query command))
                             _ (require! (vector? (:ports command)) "Supply an array of alternative attachment atoms")
                             ports (mapv #(reference context :nodes %) (:ports command))
                             order (when-some [order (:query-bonds command)]
                                     (require! (vector? order) "Supply query bonds in attachment order")
                                     (mapv #(reference context :bonds %) order))
                             {:keys [document title]} (alternatives/define-group document query ports (:name command) order)]
                         (-> context (assoc :document document :selection (m/expand-selection document #{title}))
                             (bind-id id :objects (second title))))
      ("copy-branch" "move-branch")
      (let [bond (reference context :bonds (:bond command))
            root (when-let [root (:root command)] (reference context :nodes root))
            target (reference context :nodes (:atom command))
            side (arrange/branch-copy-side document bond root)
            _ (require! side "Choose a single attachment bond and the root atom of the branch")
            template (cond-> (templates/branch-template document bond side)
                       (= op "move-branch") (assoc :relocate {:bond bond :root (:moving side)}))
            angle (when-some [angle (:angle command)] (finite-number angle "Angle"))
            {:keys [document selection attachment]} (editor/template-placement document template nil [:nodes target] angle)]
        (-> context (assoc :document document :selection selection)
            (bind-id id :bonds attachment)))
      "caption" (let [object-id (m/next-id document)
                      arrow (when-let [target (:arrow command)] (reference context :objects target))
                      condition (when arrow (reaction-geometry/condition-target document arrow))
                      _ (require! (if arrow (and condition (not (contains? command :pos)))
                                                 (not (contains? command :side)))
                                  "Place a caption at pos or above or below a reaction arrow")
                      side (when condition (choice (:side command "above") #{:above :below} "condition side"))
                      fresh (if condition {:kind :text :text-anchor "middle" :formula-format? true}
                                {:kind :text :pos (point (:pos command))})
                      caption (caption-properties fresh command)
                      caption (if condition (reaction-geometry/place-condition document arrow side caption nil) caption)
                      document (assoc-in document [:objects object-id] caption)
                      document (if condition (reaction-geometry/add-caption-condition document (assoc condition :side side) object-id)
                                   document)]
                  (-> context (assoc :document document)
                      (bind-id id :objects object-id)))
      "analysis-caption"
      (let [selection (targets context command)
            show (if (contains? command :fields)
                   (do (require! (vector? (:fields command)) "Analysis caption fields must be an array")
                       (mapv #(choice % (set analysis/fields) "analysis caption field") (:fields command)))
                   analysis/fields)
            pos (when (contains? command :pos) (point (:pos command)))]
        (-> (chemistry/molecular-properties document selection)
            (.then (fn [properties]
                     (let [{placed :document object-id :id} (analysis/add-caption document selection properties {:show show :pos pos})]
                       (-> context (assoc :document placed) (bind-id id :objects object-id)))))))
      "set-caption" (let [object-id (reference context :objects id)
                          original (get-in document [:objects object-id])
                          _ (require! (= :text (:kind original)) "Choose an existing caption")
                          default-formula? (and (contains? command :text)
                                                (reactions/condition-caption? document object-id)
                                                (formula-text/format-by-default? original))
                          caption (caption-properties original command default-formula?)
                          condition (reaction-geometry/editable-condition document object-id)
                          side (when (contains? command :side)
                                 (require! condition "Choose a caption assigned to a single reaction arrow to change its side")
                                 (choice (:side command) #{:above :below} "condition side"))]
                      (assoc context :document
                             (cond
                               (and side (not= side (:side condition)))
                               (let [revised (reactions/replace-caption document object-id caption)
                                     moved (reaction-geometry/move-condition revised {:object object-id} (:arrow condition) side)]
                                 (require! moved "Could not place the revised condition on that side")
                                 moved)
                               :else
                               (if-let [definition (m/alternative-definition document [:objects object-id])]
                                 (alternatives/update-title document definition caption)
                                 (reactions/replace-caption document object-id
                                   (if condition (reaction-geometry/refit-caption document object-id caption condition) caption))))))
      "format-captions"
      (let [ids (editor/caption-size-targets document (targets context command))]
        (require! (seq ids) "Select at least one caption to format")
        (known-keys! properties (into [:font :size :text-anchor] (keys captions/emphasis)))
        (doseq [[field value] properties]
          (case field
            :font (require! (or (nil? value) (and (string? value) (not (str/blank? value)))) "Font must be a name or null")
            :size (require! (captions/point-size? value) "Caption size must be from 1 to 3276.75 pt")
            :text-anchor (require! (#{"start" "middle" "end"} value) "Caption alignment must be start, middle, or end")
            (require! (boolean? value) (str (name field) " must be true or false"))))
        (assoc context :document (editor/format-captions document ids properties)))
      ("match-caption-size" "match-text-size")
      (let [sample (:sample command)
            _ (require! (and (vector? sample) (= 2 (count sample))) "Sample must be [kind, id]")
            [kind id] sample
            kind (choice kind #{:nodes :objects} "text size sample")
            id (reference context kind id)
            size (editor/text-sample-size document [kind id])
            items (targets context command)
            captions? (= "match-caption-size" op)
            items (if captions?
                    (into #{} (map #(vector :objects %)) (editor/caption-size-targets document items))
                    (editor/text-size-targets document items))]
        (require! (seq items) (if captions? "Select at least one caption" "Select a printed atom label or caption"))
        (require! size "Sample must be a printed atom label or caption")
        (assoc context :document (editor/match-text-size document items size)))
      ("math-formula" "set-math-formula")
      (let [editing? (= "set-math-formula" op)
            object-id (if editing? (reference context :objects id) (m/next-id document))
            previous (get-in document [:objects object-id])
            _ (when editing? (require! (= :math-formula (:kind previous)) "Choose an existing math formula"))
            center (if editing? (:center previous) (point (:pos command)))
            default-size (:font-size (drawing/style document {}))
            size (:point-size command (:point-size previous default-size))
            properties (when (contains? command :style) (style (:style command)))]
        (-> (math-formula/typeset (:tex command (:tex previous)) size)
            (.then (fn [formula]
                     (let [placed (cond-> (math-formula/placed formula center previous)
                                    properties (update :style merge properties))]
                       (cond-> (assoc-in context [:document :objects object-id] placed)
                         (not editing?) (bind-id id :objects object-id)))))))
      "plus" (let [object-id (m/next-id document)
                   link? (:link command false)
                   _ (require! (boolean? link?) "link must be true or false")
                   object (cond-> (m/plus-mark document (point (:pos command)))
                            (:style command) (assoc :style (style (:style command))))
                   scene (when link?
                           (reaction-suggestions/separator-context document (reaction-geometry/participant-boxes document)))
                   {:keys [mark link error]} (reaction-suggestions/plus-placement document object-id object scene)]
               (require! (nil? error) error)
               (require! (or (not link?) link) "Choose an unambiguous gap beside a linked reaction arrow")
               (-> context
                   (assoc :document (reaction-suggestions/attach-separator document object-id mark link))
                   (bind-id id :objects object-id)))
      "shape" (let [object-id (m/next-id document)
                    shape (choice (:shape command) #{:rectangle :oval} "shape")
                    object (shapes/from-corners shape (point (:from command)) (point (:to command)))]
                (require! object "A shape needs a nonzero width and height")
                (-> context
                    (assoc-in [:document :objects object-id] (shape-appearance document object command))
                    (bind-id id :objects object-id)))
      "set-shape" (let [id (reference context :objects id)
                        object (get-in document [:objects id])]
                    (require! (= :shape (:kind object)) "Choose a shape")
                    (assoc-in context [:document :objects id] (shape-appearance document object command)))
      "brackets" (let [shape (choice (:shape command "square") brackets/shapes "bracket shape")
                       result (brackets/add-pair document shape (point (:from command)) (point (:to command))
                                                 (some-> (:style command) style))]
                   (require! result "Brackets need a nonzero width and height")
                   (let [[document _ group-id] result]
                     (-> context (assoc :document document) (bind-id id :groups group-id))))
      "arrow" (let [object-id (m/next-id document)
                    {:keys [bend control control2]} command
                    _ (require! (or (nil? control2) (some? control)) "A cubic arrow needs both control points")
                    _ (require! (not (and (some? bend) (some? control))) "Choose a circular bend or Bézier control points")
                    object (reduce (fn [o key] (if-let [value (get command key)] (assoc o key (point value)) o))
                                   {:kind :arrow :from (point (:from command)) :to (point (:to command))}
                                   [:control :control2])
                    _ (require! (> (v/distance (:from object) (:to object)) 1e-6) "Arrow endpoints must be distinct")
                    type (choice (:arrow-type command "normal") arrows/arrow-types "arrow type")
                    profile (when (contains? command :head-profile)
                              (choice (:head-profile command) #{:chemdraw} "arrowhead profile"))
                    _ (when profile
                        (require! (and control (#{:normal :both :fishhook} type))
                                  "The ChemDraw profile needs Bézier controls and a normal, resonance or fishhook arrow"))
                    arc (when (some? bend)
                          (let [arc (arrows/arc-through (:from object) (point bend) (:to object))]
                            (require! (and arc (every? js/Number.isFinite (flatten (vals arc))))
                                      "A circular bend needs three non-collinear points")
                            arc))
                    object (merge (editor/arrow-draft type (:from object) (:to object)) object)
                    object (cond-> object
                             arc (assoc :arc arc)
                             profile (arrows/editable-bezier true)
                             (:style command) (assoc :style (style (:style command))))
                    settings (select-keys command [:equilibrium-ratio :shaft-spacing])
                    object (if (seq settings)
                             (arrows/shaft-settings object (drawing/style document object) settings) object)]
                (-> context (assoc-in [:document :objects object-id] object) (bind-id id :objects object-id)))
      "set-arrow" (let [_ (known-keys! properties (cons :arrow-type arrows/appearance-fields))
                        id (reference context :objects id)
                        allow-overlap? (:allow-overlap command false)
                        _ (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                        base document
                        document (if (contains? properties :arrow-type)
                                   (reaction-geometry/set-arrow-type
                                    document id (choice (:arrow-type properties) arrows/arrow-types "arrow type") allow-overlap?)
                                   document)
                        object (get-in document [:objects id])
                        _ (require! (= :arrow (:kind object)) "Select an arrow to edit its appearance")
                        settings (into {} (map (fn [[key value]]
                                                [key (if-let [choices (arrows/appearance-options key)]
                                                       (choice value choices (str "arrow " (name key))) value)]))
                                       (dissoc properties :arrow-type))]
                    (assoc context :document
                           (if (seq settings)
                             (reaction-geometry/update-arrow-appearance
                              document id (arrows/edit-appearance object (drawing/style document object) settings)
                              {:clearance-base base :allow-overlap? allow-overlap?})
                             document)))
      "set-equilibrium" (let [id (reference context :objects id)
                              object (get-in document [:objects id])
                              allow-overlap? (:allow-overlap command false)
                              settings (select-keys command [:equilibrium-ratio :shaft-spacing])]
                          (require! (= :equilibrium (:arrow-type object)) "Select an equilibrium arrow to edit its shafts")
                          (require! (seq settings) "Supply an equilibrium ratio or shaft gap")
                          (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                          (assoc context :document
                                 (reaction-geometry/update-arrow-appearance
                                  document id (arrows/shaft-settings object (drawing/style document object) settings)
                                  {:allow-overlap? allow-overlap?})))
      "set-arrow-handle" (let [id (reference context :objects id)
                               object (get-in document [:objects id])
                               handle (:handle command)
                               handle (cond
                                        (= "outer-controls" (first (when (vector? handle) handle))) (mapv keyword handle)
                                        (vector? handle) (update handle 0 keyword)
                                        :else (keyword handle))
                               follow? (:follow-conditions command true)
                               allow-overlap? (:allow-overlap command false)]
                           (require! (= :arrow (:kind object)) "Choose an arrow")
                           (require! (some #(= handle (:key %)) (arrows/handles object)) "Choose a handle present on this arrow")
                           (require! (boolean? follow?) "follow-conditions must be true or false")
                           (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                           (update context :document reaction-geometry/set-arrow-handle id handle (point (:at command)) follow? allow-overlap?))
      "attach-arrow" (let [id (reference context :objects id)
                            arrow (get-in document [:objects id])
                            end (choice (:end command) #{:from :to} "arrow end")
                            anchor (arrow-anchor context command)
                            allow-overlap? (:allow-overlap command false)]
                        (require! (= :arrow (:kind arrow)) "Choose an arrow")
                        (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                        (cond
                          (= anchor (get-in arrow [:anchors end])) context
                          (nil? anchor) (update-in context [:document :objects id]
                                                   m/with-arrow-anchors (dissoc (:anchors arrow) end))
                          :else
                          (do (require! (and (#{:normal :fishhook :both} (:arrow-type arrow :normal))
                                             (not (reactions/linked-step document id)))
                                        "Choose a normal, fishhook or resonance arrow outside a reaction step")
                              (require! (or (nil? (:electron-id anchor)) (= :fishhook (:arrow-type arrow)))
                                        "Choose a fishhook arrow to attach to a single electron")
                              (let [document (mechanism-arrows/remember-electron-sites document {:anchors {end anchor}})
                                    contact (mechanism-arrows/attached-contact document (arrow end) anchor)
                                    attached (mechanism-arrows/attach-end document arrow end contact)]
                                (require! attached "Leave space between the attachment and the opposite arrow end")
                                (when (and (not allow-overlap?) (get-in attached [:anchors :from]) (get-in attached [:anchors :to]))
                                  (mechanism-arrows/check-neighbouring-arrows! document id attached))
                                (assoc context :document (assoc-in document [:objects id] attached))))))
      "link-arrow" (let [id (reference context :objects (:arrow command))
                         arrow (get-in document [:objects id])
                         scheme (when (contains? command :scheme) (reference context :schemes (:scheme command)))
                         join-schemes? (:join-schemes command false)
                         _ (require! (boolean? join-schemes?) "join-schemes must be true or false")
                         _ (require! (not (and scheme join-schemes?)) "Choose scheme or join-schemes")
                         destination (if join-schemes? :merge scheme)
                         reactant (when-let [atom (:reactant command)] (m/component document (reference context :nodes atom)))
                         product (when-let [atom (:product command)] (m/component document (reference context :nodes atom)))
                         [tail head] (if (reactions/retrosynthetic? arrow) [product reactant] [reactant product])
                         proposal (reaction-edit/preview-existing-link document (reaction-edit/direct-link-context document)
                                                                      id tail head scheme)]
                     (require! (nil? (:error proposal)) (:error proposal))
                     (let [{:keys [document attachment-warning merge-schemes error]} (reaction-edit/apply-direct-link document id proposal destination)]
                       (require! (nil? error) error)
                       (cond-> (assoc context :document document)
                         (or attachment-warning merge-schemes)
                         (update :notices (fnil conj [])
                                 (if merge-schemes
                                   "The schemes were kept separate. Use join-schemes to join both."
                                   "The step shares molecules with multiple schemes and was saved separately. Use scheme to choose a route.")))))
      "unlink-reaction-step" (let [arrow (reference context :objects (:arrow command))
                                   updated (reactions/unlink-step document arrow)]
                               (require! updated "Choose an arrow linked to exactly one reaction step")
                               (assoc context :document updated))
      "retarget-reaction-end" (let [id (reference context :objects id)
                                    end (choice (:end command) #{:from :to} "arrow end")
                                    atom (reference context :nodes (:atom command))
                                    target (reaction-geometry/reaction-end document id end)
                                    _ (require! target "Choose a step with one reaction arrow")
                                    target (if (contains? command :participant)
                                             (let [source (reference context :nodes (:participant command))]
                                               (reaction-geometry/replacement-target document target (m/component document source)))
                                             target)
                                    _ (require! target "Choose an existing participant on that side of the step")
                                    scope (choice (:scope command "step") #{:step :route} "reaction replacement scope")
                                    {:keys [document error cleared-pairs]}
                                    (reaction-geometry/retarget-end document target (m/component document atom) scope)
                                    notice (reaction-geometry/replacement-map-notice cleared-pairs)]
                                (require! (nil? error) error)
                                (cond-> (assoc context :document document)
                                  notice (update :notices (fnil conj []) notice)))
      "move-reaction-condition" (let [seeds (:atoms command)
                                       _ (require! (= 1 (count (keep command [:id :atom :atoms])))
                                                   "Supply a caption id, a reagent atom, or an array of reagent atoms")
                                       entry (cond
                                               id {:object (reference context :objects id)}
                                               (:atom command)
                                               (let [atom (reference context :nodes (:atom command))]
                                                 {:atoms (or (reactions/linked-participant document atom)
                                                             (m/component document atom))})
                                               :else
                                               (do (require! (and (vector? seeds) (seq seeds))
                                                             "Supply a nonempty array of reagent atoms")
                                                   {:atoms (into #{} (mapcat #(m/component document (reference context :nodes %))) seeds)}))
                                       arrow (reference context :objects (:arrow command))
                                       side (choice (:side command) #{:above :below} "condition side")
                                       moved (reaction-geometry/move-condition document entry arrow side)]
                                   (require! moved "Choose a destination arrow and condition artwork that is free or belongs to one condition row")
                                   (assoc context :document moved))
      "copy-reaction-conditions" (let [captions (:captions command [])
                                        seeds (:atoms command [])
                                        _ (require! (and (vector? captions) (vector? seeds) (or (seq captions) (seq seeds)))
                                                    "Supply caption ids, reagent atoms, or both")
                                        entry {:objects (vec (distinct (map #(reference context :objects %) captions)))
                                               :atoms (into #{} (mapcat #(m/component document (reference context :nodes %))) seeds)}
                                        arrow (reference context :objects (:arrow command))
                                        side (choice (:side command) #{:above :below} "condition side")
                                        copied (reaction-geometry/copy-conditions document entry arrow side)]
                                    (require! copied "Choose a destination arrow and artwork assigned to one condition row")
                                    (assoc context :document copied))
      "unlink-reaction-artwork" (let [kind (choice (:kind command) #{:conditions :reagents :pluses} "reaction artwork kind")
                                        picked (targets context command)
                                        attachments (get (editor/selected-reaction-attachments document picked) kind)]
                                    (require! (seq attachments)
                                              "Choose linked captions, complete reagents or plus signs of the requested kind")
                                    (assoc context :document (reaction-geometry/unlink-artwork document kind attachments)))
      "translate" (let [selection (targets context command) delta (point (:delta command))
                        follow? (:follow-conditions command false)
                        allow-overlap? (:allow-overlap command false)
                        snap? (:snap-angle command false)
                        _ (require! (boolean? follow?) "follow-conditions must be true or false")
                        _ (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                        _ (require! (boolean? snap?) "snap-angle must be true or false")
                        selection (cond->> selection follow? (reaction-geometry/with-conditions document))]
                    (update context :document arrange/translate-placement selection delta
                            {:allow-overlap? allow-overlap? :snap-reaction-angle? snap?}))
      "rotate" (let [selection (targets context command)
                     origin (some-> (:center command) point)
                     angle (finite-number (:angle command) "Angle")
                     allow-overlap? (:allow-overlap command false)]
                 (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                 (update context :document arrange/pivot-transform selection {:operation :rotate :value angle :pivot origin}
                         {:allow-overlap? allow-overlap?}))
      "rotate-branch" (let [bond (reference context :bonds (:bond command))
                            fixed (when (contains? command :fixed) (reference context :nodes (:fixed command)))
                            sides (arrange/branch-sides document bond)
                            _ (require! (seq sides) "Choose a single attachment bond that can pivot")
                            side (if fixed (some #(when (= fixed (:fixed %)) %) sides) (first sides))
                            _ (require! side "Choose an eligible fixed atom at one end of the bond")
                            angle (v/signed-angle (finite-number (:angle command) "Angle"))
                            adjusted (arrange/branch-rotation-angle angle (:limits side))
                            allow-overlap? (:allow-overlap command false)]
                        (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                        (require! (<= (abs (v/signed-angle (- adjusted angle))) 1e-6)
                                  "The rotation would cross a stereochemical limit at the fixed atom")
                        (let [{rotated :document :keys [obstacles]}
                              (arrange/branch-rotation document side adjusted {:allow-overlap? allow-overlap?})]
                          (when-let [message (arrange/branch-obstruction-message "Branch" obstacles)]
                            (throw (ex-info (str message
                                                 ". Choose another angle or set allow-overlap to true.") {})))
                          (assoc context :document rotated)))
      "resize-bond" (let [bond (reference context :bonds (:bond command))
                            length (finite-number (:length command) "Bond length")
                            fixed (when (contains? command :fixed) (reference context :nodes (:fixed command)))]
                        (update context :document arrange/resize-bond bond length fixed))
      ("flip-alkene" "reflect-branch")
      (let [bond (reference context :bonds (:bond command))
            fixed (when (contains? command :fixed) (reference context :nodes (:fixed command)))
            allow-overlap? (:allow-overlap command false)
            preview (if (= op "reflect-branch") chemistry/branch-reflections chemistry/alkene-flips)]
        (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
        (-> (preview document bond)
            (.then (fn [sides]
                     (let [side (if fixed (some #(when (= fixed (:fixed %)) %) sides)
                                  (arrange/preferred-branch-preview sides))]
                       (require! side "Choose a fixed end that preserves neighbouring stereochemistry")
                       (when-let [obstruction (when-not allow-overlap? (arrange/branch-obstruction (:obstacles side)))]
                         (throw (ex-info (str (if (= op "flip-alkene") "Alkene flip" "Branch reflection")
                                              " would cross " obstruction ". Choose the other end or set allow-overlap to true.") {})))
                       (assoc context :document (:preview side)))))))
      "scale" (let [selection (targets context command)
                    origin (some-> (:center command) point)
                    factor (finite-number (:factor command) "Scale")
                    allow-overlap? (:allow-overlap command false)]
                (require! (pos? factor) "Scale must be positive")
                (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                (update context :document arrange/pivot-transform selection {:operation :scale :value factor :pivot origin}
                        {:allow-overlap? allow-overlap?}))
      "transform" (let [selection (targets context command)
                        angle (finite-number (:angle command 0) "Angle")
                        factor (finite-number (:factor command 1) "Scale")
                        at (when (contains? command :at) (point (:at command)))
                        pivot-atom (when (contains? command :pivot-atom) (reference context :nodes (:pivot-atom command)))
                        allow-overlap? (:allow-overlap command false)]
                    (require! (pos? factor) "Scale must be positive")
                    (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                    (update context :document arrange/transform selection {:at at :angle angle :factor factor
                                                                          :pivot-atom pivot-atom :allow-overlap? allow-overlap?}))
      "resize-artwork" (let [id (reference context :objects id)
                             size [(finite-number (:width command) "Width") (finite-number (:height command) "Height")]
                             allow-overlap? (:allow-overlap command false)]
                         (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                         (update context :document arrange/resize-artwork id size {:allow-overlap? allow-overlap?}))
      "duplicate" (let [[document selection] (arrange/duplicate document (targets context command)
                                                                (point (:offset command (vec (repeat 2 (get-in document [:style :bond-length]))))))]
                    (assoc context :document document :selection selection))
      "group" (let [[document selection group-id] (m/group-items document (targets context command))]
                (-> context (assoc :document document :selection selection) (bind-id id :groups group-id)))
      "ungroup" (let [[document selection] (m/ungroup-items document (targets context command))]
                  (assoc context :document document :selection selection))
      "reaction" (let [steps (:steps command)
                       _ (require! (and (vector? steps) (seq steps)) "A reaction scheme needs at least one step")
                       steps (mapv #(reaction-step context %) steps)
                       arrows (mapcat :arrows steps)
                       _ (require! (= (count arrows) (count (distinct arrows))) "Each arrow can link one step in a scheme")
                       scheme (when-let [key (:scheme command)] (reference context :schemes key))
                       [document scheme-id] (reactions/save-scheme document scheme steps)]
                   (-> context (assoc :document document) (bind-id id :schemes scheme-id)))
      "infer-reaction" (let [draft (reaction-edit/start document (targets context command))
                             _ (require! (and (seq (:steps draft)) (nil? (:scheme draft)))
                                         "Select arrows that are not already linked")
                             {:keys [steps scheme attachment-warning]}
                             (-> draft reaction-edit/suggest-roles reaction-edit/attach-inferred)
                             _ (require! (nil? attachment-warning)
                                         "New steps touch an existing scheme ambiguously. Specify the intended scheme with explicit steps.")
                             _ (require! (every? reaction-edit/mappable? steps)
                                         "Unclear reaction roles. Select the participants or use explicit steps.")
                             [document scheme-id] (reactions/save-scheme document scheme steps)]
                         (-> context (assoc :document document) (bind-id id :schemes scheme-id)))
      "layout-reaction" (let [id (reference context :schemes (:scheme command))]
                          (assoc context :document (reaction-layout/arrange-reaction document (get-in document [:schemes id]))))
      "reverse-reaction" (let [scheme (reference context :schemes (:scheme command))
                               steps (get-in document [:schemes scheme])
                               step (:step command)
                               _ (when (some? step)
                                   (require! (and (int? step) (<= 1 step (count steps))) "Step number is outside this scheme"))
                               initial {:base document :scheme scheme :steps steps :active (if step (dec step) 0)}
                               draft (if step (reaction-edit/reverse-current-step initial) (reaction-edit/reverse-route initial))
                               error (or (:error draft) (reaction-edit/validation-error draft))]
                           (require! (nil? error) error)
                           (assoc context :document (reactions/apply-draft (reaction-edit/preview-artwork draft) scheme (:steps draft))))
      "extend-reaction" (let [side (when (contains? command :side)
                                    (choice (:side command) #{:precursor :product} "extension side"))
                              overlap? (:allow-overlap command false)
                              snap? (:snap-angle command false)
                              _ (require! (boolean? overlap?) "allow-overlap must be true or false")
                              _ (require! (boolean? snap?) "snap-angle must be true or false")
                              plan (reaction-extension/prepare document (targets context command) side)
                              position (when (contains? command :at) (point (:at command)))
                              {:keys [document selection scheme arrow copy bonds]}
                              (reaction-extension/place plan (reaction-extension/preview plan position snap? overlap?))]
                          (-> context (assoc :document document :selection selection)
                              (bind-id id :schemes scheme)
                              (bind-id (:arrow command) :objects arrow)
                              (bind-ids (:atoms command) :nodes copy)
                              (bind-ids (:bonds command) :bonds bonds)))
      "insert-intermediate" (let [target (reaction-geometry/prepare-step-edit document
                                                                            (reference context :objects (:arrow command)))
                                  molecule (m/component document (reference context :nodes (:atom command)))
                                  {:keys [document arrow error mapping-notice]}
                                  (reaction-geometry/insert-intermediate document target molecule)]
                              (require! (nil? error) error)
                              (cond-> (-> context (assoc :document document) (bind-id id :objects arrow))
                                mapping-notice (update :notices (fnil conj []) mapping-notice)))
      "unlink-reaction-participant" (let [arrow (reference context :objects (:arrow command))
                                           target (reaction-geometry/prepare-step-edit document arrow :unlink-participant)
                                           molecule (m/component document (reference context :nodes (:atom command)))
                                           {:keys [document error]} (reaction-geometry/unlink-participant document target molecule)]
                                       (require! (nil? error) error)
                                       (assoc context :document document))
      "map-reaction" (let [id (reference context :schemes (:scheme command))
                           steps (get-in document [:schemes id])
                           step (:step command)]
                       (if (some? step)
                         (do (require! (and (int? step) (<= 1 step (count steps))) "Step number is outside this scheme")
                             (update-in context [:document :schemes id (dec step)] #(atom-mapping/fill-step document %)))
                         (assoc-in context [:document :schemes id] (mapv #(atom-mapping/fill-step document %) steps))))
      "template" (let [{:keys [at atom bond anchor edge side angle reverse]} command
                       template (templates/find-template (keyword (:name command)) (:style document))
                       _ (require! template (str "Unknown template: " (:name command)))
                       _ (require! (= 1 (count (filter some? [at atom bond]))) "Supply a template position, atom or bond")
                       _ (require! (or atom (not (some #(contains? command %) [:anchor :attachment :share-atom])))
                                   "Template anchor, sharing and attachment alias need a target atom")
                       _ (require! (or (not (contains? command :share-atom)) (boolean? (:share-atom command)))
                                   "Template share-atom must be true or false")
                       share? (:share-atom command (:share-atom? template))
                       _ (require! (or (not share?) (not (:attachment command))) "Sharing an atom does not create an attachment bond")
                       _ (require! (or bond (not (some #(contains? command %) [:edge :side :reverse])))
                                   "Template edge, side and reversal need a target bond")
                       _ (require! (or (not (contains? command :reverse)) (boolean? reverse))
                                   "Template reverse must be true or false")
                       _ (require! (or (not (contains? command :allow-overlap)) (boolean? (:allow-overlap command)))
                                   "Template allow-overlap must be true or false")
                       _ (require! (not (and bond (contains? command :angle))) "Use side to orient a fused template")
                       angle (when (contains? command :angle) (finite-number angle "Angle"))
                       fragment (:fragment template)]
                   (cond
                     bond (let [side (when side (choice side #{:left :right} "fusion side"))
                                result (templates/fuse document fragment (reference context :bonds bond)
                                                       {:edge edge :side side :reverse? reverse
                                                        :allow-overlap? (:allow-overlap command)})]
                            (placed context (:document result) (:selection result) command))
                     atom (let [place (if share? templates/share-atom templates/attach)
                                {:keys [document selection attachment ids]}
                                (place document fragment (reference context :nodes atom)
                                       {:anchor (or anchor (:anchor template)) :angle angle
                                        :allow-overlap? (:allow-overlap command (some? angle))})]
                            (if share?
                              (let [actual-ids (fn [kind] (mapv #(ids [kind %]) (sort (keys (kind fragment)))))]
                                (-> (placed context document selection (dissoc command :atoms :bonds))
                                    (bind-ids (:atoms command) :nodes (actual-ids :nodes))
                                    (bind-ids (:bonds command) :bonds (actual-ids :bonds))))
                              (-> (placed context document selection command)
                                  (bind-id (:attachment command) :bonds attachment))))
                     :else (let [place (if (false? (:allow-overlap command)) templates/place-clear templates/place)
                                 [document selection] (place document fragment (point at) (or angle 0))]
                             (placed context document selection command))))
      "fill-ring" (let [colour (:color command)
                        _ (require! (and (contains? command :color) (or (nil? colour) (ring-fills/colour? colour)))
                                    "Supply a ring colour as #RRGGBB or null to clear the fill")
                        face (ring-fills/at document (point (:at command)))]
                    (require! face "The point must be inside a bounded ring")
                    (update context :document ring-fills/set-fill face colour))
      "style-aromatic-circle"
      (let [face (ring-fills/at document (point (:at command)))
            properties (select-keys command [:radius :line-width :color])]
        (require! (seq properties) "Supply a radius, stroke width or colour")
        (update context :document circle-style/change-circle face properties))
      "aromatic" (let [mode (choice (:mode command) #{:circle :bonds} "aromatic depiction")]
                   (-> (chemistry/aromatic-depiction document (items context (:items command)) mode)
                       (.then (fn [{:keys [document systems unverified]}]
                                (require! (or (pos? systems) (zero? unverified)) "No aromatic systems could be verified in the selected structures")
                                (assoc context :document document)))))
      "restore-aromatic-orders"
      (-> (chemistry/restore-aromatic-orders document (items context (:items command)))
          (.then (fn [{:keys [document count]}]
                   (require! (pos? count) "Choose a flagged ring with its original circle")
                   (assoc context :document document))))
      "reflect" (let [axis (choice (:axis command) #{:x :y} "reflection axis")
                      allow-overlap? (:allow-overlap command false)]
                  (require! (boolean? allow-overlap?) "allow-overlap must be true or false")
                  (update context :document arrange/reflect (targets context command) axis {:allow-overlap? allow-overlap?}))
      "layer-artwork" (update context :document arrange/layer-artwork (targets context command)
                              (choice (:direction command) #{:front :back} "artwork layer"))
      "align" (update context :document arrange/align (targets context command)
                      (choice (:mode command) #{:left :center :right :top :middle :bottom} "alignment")
                      (when (contains? command :to) (items context [(:to command)]))
                      (layout-options command))
      "orient-bond" (let [mode (choice (:mode command) (conj arrange/bond-axis-modes :parallel) "orientation")
                          bond (reference context :bonds (:bond command))]
                      (require! (= (= :parallel mode) (contains? command :to)) "Supply a stationary bond only for parallel orientation")
                      (require! (= (= :angle mode) (contains? command :angle)) "Supply an angle in degrees for exact orientation")
                      (let [target (case mode
                                     :angle (finite-number (:angle command) "Angle")
                                     :parallel (reference context :bonds (:to command))
                                     nil)]
                        (update context :document arrange/align-bond bond mode target (layout-options command))))
      "align-by-atom" (let [atom (reference context :nodes (:atom command))
                            target (reference context :nodes (:to command))
                            axis (choice (:axis command) #{:x :y} "alignment axis")]
                        (update context :document arrange/align-atom atom axis target (layout-options command)))
      "match-bond-length" (let [bond (reference context :bonds (:bond command))
                                target (reference context :bonds (:to command))]
                            (update context :document arrange/align-bond bond :length target (layout-options command)))
      "match-bond-style" (update context :document editor/match-bond-style (reference context :bonds (:bond command))
                                 (reference context :bonds (:to command)))
      "match-arrow-stroke" (let [ids (sort (keep (fn [item] (when (editor/arrow-item? document item) (second item)))
                                               (targets context command)))]
                             (update context :document reaction-geometry/match-arrow-stroke
                                     ids (reference context :objects (:to command)) (layout-options command)))
      "distribute" (update context :document arrange/distribute (targets context command)
                           (choice (:axis command) #{:x :y} "distribution axis")
                           (when (contains? command :gap) (finite-number (:gap command) "Gap"))
                           (when (contains? command :anchor) (choice (:anchor command) arrange/spacing-anchors "spacing anchor"))
                           (layout-options command))
      "style" (let [properties (style properties)]
                (if (= "document" (:scope command))
                  (let [updated (cond-> (m/inherit-style (:style document) properties)
                                  (and (contains? properties :bond-spacing-abs) (nil? (:bond-spacing-abs properties)))
                                  (dissoc :bond-spacing-abs))]
                    (update context :document editor/set-drawing-style updated))
                  (do (require! (or (nil? (:scope command)) (= "selection" (:scope command))) "Style scope must be document or selection")
                      (update context :document editor/style-items (targets context command) properties))))
      "repeat-unit" (update context :document repeat-units/save (targets context command)
                            (cond-> (select-keys command [:label])
                              (contains? command :shape)
                              (assoc :shape (choice (:shape command) repeat-units/shapes "bracket shape"))
                              (contains? command :connectivity)
                              (assoc :connectivity (choice (:connectivity command) repeat-units/connectivities "repeat connectivity"))))
      ("remove-repeat-unit" "delete")
      (let [remove-items (if (= op "remove-repeat-unit") repeat-units/remove-unit construction/delete-items)
            document (remove-items document (targets context command))]
        (-> context (assoc :document document) (update :selection selection/retain-items (m/all-items document))))
      "insert" (let [text (:text command)]
                 (require! (and (string? text) (not (str/blank? text))) "Insert needs chemical text")
                 (when (contains? command :match-style)
                   (require! (boolean? (:match-style command)) "match-style must be true or false"))
                 (when (contains? command :link-steps)
                   (require! (boolean? (:link-steps command)) "link-steps must be true or false"))
                 (-> (transfer/read-text text (:filename command) (:style document) {:link-steps? (:link-steps command)})
                     (.then (fn [fragment]
                              (let [fragment (if (:match-style command) (templates/match-import-style document fragment) fragment)
                                    [document selection] (m/append-document document fragment (point (:offset command [0 0])))]
                                (placed context document selection command))))))
      "find-structure"
      (let [{:keys [smiles match]} command
            selection (if (contains? command :items) (targets context command) (:selection context))]
        (when (contains? command :smiles)
          (require! (and (string? smiles) (not (str/blank? smiles))) "Enter nonempty SMILES")
          (require! (not (contains? command :items)) "Supply SMILES or selected items"))
        (when (contains? command :match)
          (require! (and (int? match) (pos? match)) "Match number starts at 1"))
        (-> (structure-search/find-matches document selection smiles)
            (.then (fn [{:keys [matches]}]
                     (require! (seq matches) "No matching fragments")
                     (require! (or (nil? match) (<= match (count matches))) "Match number is out of range")
                     (assoc context :selection
                            (if match (:items (matches (dec match))) (into #{} (mapcat :items) matches)))))))
      "clean" (let [selection (if (contains? command :items) (targets context command) (:selection context))]
                (-> (chemistry/clean-up document selection)
                    (.then #(assoc context :document %))))
      "clean-branch" (let [bond (reference context :bonds (:bond command))
                           fixed (when (contains? command :fixed) (reference context :nodes (:fixed command)))]
                       (-> (chemistry/branch-cleanups document bond)
                           (.then (fn [sides]
                                    (let [side (if fixed (some #(when (= fixed (:fixed %)) %) sides) (first sides))]
                                      (require! side "Choose the fixed endpoint opposite an eligible branch")
                                      (require! (or (:preview side) (:unchanged? side)) (:error side))
                                      (assoc context :document (or (:preview side) document)))))))
      "hydrogens" (let [mode (choice (:mode command) #{:explicit :collapse} "hydrogen mode")
                        selection (if (contains? command :items) (targets context command) (:selection context))]
                    (-> (chemistry/change-hydrogens document selection mode)
                        (.then (fn [{:keys [document]}]
                                 (-> context (assoc :document document)
                                     (update :selection selection/retain-items (m/all-items document)))))))
      (throw (ex-info (str "Unknown operation: " op) {})))))

(defn- command-error [index error]
  (let [bonds (sort (:unpainted-bonds (ex-data error)))
        shown (take 5 bonds)
        more (- (count bonds) (count shown))]
    (ex-info (str "Command " (inc index) ": " (.-message error)
                  (when (seq shown)
                    (str " Affected bond IDs " (str/join ", " shown)
                         (when (pos? more) (str " and " more " more")) ".")))
             (cond-> {:index index}
               (seq bonds) (assoc :unpainted-bonds (vec bonds)))
             error)))

(defn apply-plan [document selection plan]
  (-> (js/Promise.resolve nil)
      (.then (fn [_]
               (require! (= 1 (:version plan)) "Command version must be 1")
               (require! (= (:base plan) (revision document selection)) "The drawing or selection changed. Read a fresh snapshot and revise the plan.")
               (require! (and (vector? (:commands plan)) (<= (count (:commands plan)) 2000)) "Commands must be an array of at most 2000 operations")
               (reduce (fn [pending [index command]]
                         (.then pending (fn [context]
                                          (-> (js/Promise.resolve nil) (.then #(execute context command))
                                              (.then (fn [result]
                                                       (let [previous (:document context)
                                                             reaction-base (if (= "translate" (:op command)) (:document result) previous)
                                                             document (reactions/retain-compatible-atom-maps (:document result) previous)
                                                             bonds-changed? (not (identical? (:bonds previous) (:bonds document)))
                                                             document (cond-> document bonds-changed?
                                                                        (-> m/retain-brackets m/synchronize-groups m/reconcile-schemes
                                                                            (ring-fills/reconcile previous)))
                                                             document (m/retain-arrow-anchors (annotations/retain-lone-pairs previous document))
                                                             document (mechanism-arrows/reflow-edited-ink
                                                                       previous document
                                                                       {:require-bond-clearance? (#{"set-atom" "set-atom-labels" "replace-group"} (:op command))})
                                                             document (->> (reaction-geometry/follow-edited-participants reaction-base document)
                                                                           (analysis/reconcile previous))]
                                                         (when (#{"join" "fuse-rings"} (:op command))
                                                           (mechanism-arrows/check-arrow-clearance previous document))
                                                         (when-let [[check subject feature] (cond
                                                                                           (:ring-resize? result)
                                                                                           [arrange/ring-resize-obstacles "Ring resize" :ring-resize-clearance]
                                                                                           (= "expand" (:op command))
                                                                                           [arrange/expansion-obstacles "Expansion" :abbreviation-clearance])]
                                                           (when-not (:allow-overlap? (layout-options command))
                                                             (when-let [obstacle (arrange/branch-obstruction (check previous document))]
                                                               (throw (ex-info (str subject " would overlap " obstacle ". Set allow-overlap to true to proceed.")
                                                                               {:feature feature})))))
                                                         (cond-> (assoc (dissoc result :ring-resize?) :document document)
                                                           bonds-changed?
                                                           (update :selection #(m/expand-selection document %))))))
                                              (.catch #(throw (command-error index %)))))))
                       (js/Promise.resolve {:document document :selection selection :ids {}})
                       (map-indexed vector (:commands plan)))))
      (.then (fn [{result :document :as context}]
               (-> (analysis/await-pending (m/retain-warnings result))
                   (.then #(assoc context :document %)))))))

(defn ready? [state]
  (not (editor/editing? state)))

(defn apply-result [state base result]
  (require! (ready? state)
            "Finish or cancel the current edit before applying commands")
  (require! (= base (revision (get-in state [:history :present]) (:selection state)))
            "The drawing or selection changed after preview. Read a fresh snapshot and revise the plan.")
  (let [document (:document result)]
    (-> state (editor/commit document document) (assoc :selection (:selection result) :hover nil))))
