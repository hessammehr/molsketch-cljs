(ns molsketch-cljs.chemistry
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.aromatic-review :as aromatic-review]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.bridges :as bridges]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.chairs :as chairs]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.generic-substituents :as generic-substituents]
            [molsketch-cljs.hydrogens :as hydrogens]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.reaction-geometry :as reaction-geometry]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.stereobonds :as stereobonds]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.mol-sgroups :as sgroups]
            [molsketch-cljs.formats.mol-repeats :as mol-repeats]))

(def ready! rdkit/ready!)
(def with-molecule rdkit/with-molecule)

(defn normalize-display [document length]
  (if-let [actual (m/median-bond-length document)]
    (-> (m/normalize-bonds document length)
        (assoc :mol-scale (molfile/scale-factor document))
        (m/rescale-mol-units (/ length actual))) document))

(defn mol-display-geometry [document]
  (let [brackets (into {} (filter (fn [[_ object]] (= :bracket (:kind object)))) (:objects document))
        data (into {} (filter (comp :mol-data val)) (:objects document))]
    (cond-> (select-keys document [:nodes :bonds :name :mol-chiral :mol-scale])
      (seq brackets) (assoc :brackets brackets)
      (seq data) (assoc :data data))))

(defn- abbreviation-vector-frame [document id]
  (let [{:keys [point]} (abbreviations/placement document id)]
    (v/scale (v/displacement (point [0 0]) (point [1 0])) (/ 1 (molfile/scale-factor document)))))

(defn- attachment-port [document id bond]
  (or (m/bond-port (get-in document [:bonds bond]) id) 0))

(defn- store-abbreviation-vectors [document id vectors]
  (let [axis (abbreviation-vector-frame document id)
        local (v/xform-from-to axis [1 0])
        length (v/len axis)]
    (assoc-in document [:nodes id :abbreviation :mol-display-vectors]
              (into {} (map (fn [[bond [x y z]]]
                              ;; CTfile y increases upwards. Store offsets in the same frame as the hidden atoms.
                              [(attachment-port document id bond) (conj (local [x (- y)]) (/ z length))]))
                    vectors))))

(defn- abbreviation-vectors [document id]
  (when-let [vectors (get-in document [:nodes id :abbreviation :mol-display-vectors])]
    (let [axis (abbreviation-vector-frame document id)
          world (v/xform-from-to [1 0] axis)
          length (v/len axis)]
      (into {} (keep (fn [[bond _]]
                       (when-let [[x y z] (vectors (attachment-port document id bond))]
                         (let [[x y] (world [x y])]
                           [bond [x (- y) (* z length)]]))))
            (abbreviations/external-bonds document id)))))

(defn- display-mol-data [document {:keys [atoms bonds data-field data-lines data-position relative?] :as group}]
  (let [anchor (when relative? (first atoms))
        data (cond-> {:field data-field :atoms (set atoms)}
               (seq bonds) (assoc :bonds (set bonds))
               anchor (assoc :anchor anchor))
        scale (molfile/scale-factor document)
        caption {:kind :text :text (str/join "\n" data-lines) :mol-data data}
        placement (when-not (and anchor (every? zero? data-position)) data-position)
        pos (if-let [[x y] placement]
              (v/translate (get-in document [:nodes anchor :pos] [0 0]) [(* x scale) (* (- y) scale)])
              (let [members (into #{} (mapcat (partial m/component document)) (sgroups/member-atoms document group))
                    others (into #{} (keep (fn [[id {:keys [mol-data]}]]
                                             (when (and mol-data (some members (m/mol-data-atoms document mol-data))) id)))
                                 (:objects document))
                    [left _ _ bottom] (drawing/bounds document members others)]
                [left (+ bottom (get-in document [:style :font-size] 10))]))]
    (assoc-in document [:objects (m/next-id document)] (assoc caption :pos pos))))

(defn- display-mol-groups [document groups]
  (let [[displayed vectors] (reduce (fn [[doc pending] {:keys [type label atoms vectors] :as group}]
                                      (let [id (first atoms)
                                            member (get-in doc [:nodes id])]
                                        (cond
                                          (= "SRU" type) [(mol-repeats/display doc group) pending]
                                          (= "DAT" type) [(display-mol-data doc group) pending]
                                          (and (= :v3000 (:mol-version doc)) (= 1 (count atoms)) (nil? vectors)
                                               (generic-substituents/labels label) (= :* (:elem member))
                                               (or (nil? (:element-list member)) (= "A" (atoms/ctfile-generic-atom (:element-list member)))))
                                          [(update-in doc [:nodes id] atoms/update-node (atoms/parse-label label)) pending]
                                          :else (let [selection (into #{} (map #(vector :nodes %)) atoms)
                                                      [doc id] (abbreviations/condense doc selection label nil)]
                                                  [doc (cond-> pending (seq vectors) (assoc id vectors))]))))
                                    [document {}] groups)]
    (reduce-kv store-abbreviation-vectors displayed vectors)))

(defn- mol-group-batches [document groups]
  (let [members (partial sgroups/member-atoms document)
        parts (m/coalesce-components (m/components document) (map members groups))
        owner (into {} (mapcat (fn [part] (map #(vector % part) part))) parts)
        component #(owner (first (members %)))
        grouped (group-by component groups)]
    (map #(vector % (grouped %)) (distinct (map component groups)))))

(defn display-mol
  ([document] (display-mol document (:bond-length m/default-style)))
  ([document length]
   (let [document (normalize-display document length)
         groups (get-in document [:mol-source :groups])]
     (if (and (seq groups) (not-any? #(and (= :unsupported-mol (:kind %)) (nil? (:items %))) (:warnings document)))
       (let [[displayed represented?]
             (reduce (fn [[doc represented?] [component groups]]
                       (try
                         [(display-mol-groups doc groups) true]
                         (catch ExceptionInfo error
                           (let [warning {:kind :unsupported-mol :feature :mol-sgroups
                                          :items (m/molecular-items doc component)
                                          :message (str "Could not display MOL groups on one structure. " (.-message error))}]
                             [(update doc :warnings conj warning) represented?]))))
                     [document false] (mol-group-batches document groups))]
         (cond-> displayed
           represented? (assoc-in [:mol-source :display-baseline] (mol-display-geometry displayed))))
       document))))

(defn read-mol [text]
  (display-mol (molfile/read text)))

(def ring-parallel-tolerance 0.15)

(defn hexagon-upright-rotation [document ring]
  (when (= 6 (count ring))
    (let [points (mapv #(get-in document [:nodes % :pos]) ring)
          tilts (mapv (fn [[a b]]
                        (let [angle (v/angle (v/displacement a b))]
                          (- (if (neg? angle) -90 90) angle)))
                      (partition 2 1 (conj points (first points))))]
      (some (fn [[a b]]
              (when (and (<= (abs a) 8) (<= (abs b) 8) (<= (abs (- a b)) ring-parallel-tolerance))
                (/ (+ a b) 2)))
            (map vector (take 3 tilts) (drop 3 tilts))))))

(defn orient-generated-rings [document rings]
  (let [corrections (keep (fn [ring]
                            (when-let [angle (hexagon-upright-rotation document ring)]
                              [(first ring) angle])) rings)]
    (if (seq corrections)
      (reduce (fn [doc ids]
                (let [angles (keep (fn [[id angle]] (when (ids id) angle)) corrections)]
                  ;; Conflicting ring axes provide no single upright orientation.
                  (if (and (seq angles) (<= (- (apply max angles) (apply min angles)) ring-parallel-tolerance))
                    (let [rotation (/ (reduce + angles) (count angles))
                          center (v/scale (reduce v/translate [0 0] (map #(get-in doc [:nodes % :pos]) (sort ids)))
                                          (/ 1 (count ids)))]
                      (if (> (abs rotation) 1e-8)
                        (m/transform-selection doc (set (map #(vector :nodes %) ids))
                                               #(v/transform-with-origin (fn [p] (v/rotate-degrees p rotation)) % center))
                        doc))
                    doc)))
              document (m/components document))
      document)))

(defn generated-document [^js molecule length & [wide-maps?]]
  (.set_new_coords molecule true)
  (let [block #(if wide-maps? (.get_v3Kmolblock molecule) (.get_molblock molecule))
        generated (block)
        ;; CoordGen can leave isolated hydrogen ions and H₂ without finite coordinates.
        text (if (re-find #"\s-?nan\s" generated)
               (do (.set_new_coords molecule false) (block)) generated)
        document (-> (molfile/read text) (dissoc :mol-version)
                     ;; RDKit flags unspecified alkenes even in a generated Kekulé drawing.
                     (update :bonds update-vals #(if (m/crossed-double? %) (assoc % :display :solid) %))
                     (normalize-display length))
        data (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true)
        rings (mapv #(mapv inc %) (some :atomRings (get-in data [:molecules 0 :extensions])))
        ring-atoms (into #{} cat rings)]
    ;; RDKit indexes the connection table from zero. MOL files start at one.
    (reduce (fn [doc ids]
              (reduce-kv (fn [result id point] (assoc-in result [:nodes id :pos] point))
                         doc (bridges/regular-layout doc ids (set/intersection ids ring-atoms) length)))
            (orient-generated-rings document rings)
            (m/components document))))

(defn read-smiles [text & [style]]
  (let [style (m/inherit-style m/default-style style)
        wide-maps? (re-find #":[0-9]{4,}\]" text)]
    (with-molecule (str/trim text)
      (fn [^js molecule]
        (let [document (assoc (generated-document molecule (:bond-length style) wide-maps?) :style style)]
          (cond-> document
            (and (str/includes? text "@") (empty? (m/stereo-groups document))) (assoc :mol-chiral 1)))))))

(defn terminal-r-group? [document id node]
  (and (abbreviations/r-group? node)
       (every? #(zero? (or (node %) 0)) [:charge :radical :hydrogen-count])
       (not-any? node [:isotope :valence :mass-difference :mol-parity])
       (= 1 (count (m/neighbours document id)) (m/bond-order document id))))

(defn check-expanded-graph [document mode]
  (when (or (some m/attachment-point? (vals (:nodes document)))
            (some (fn [{:keys [queries]}]
                    (some #(when-let [node (get-in document [:nodes %])]
                             (not (:replace-source-atom? node))) queries))
                  (:alternative-definitions document)))
    (throw (ex-info (case mode
                     :geometry "Select a molecule outside the R-group to clean up its geometry"
                     :properties "Resolve the R-group before calculating molecular properties"
                     :check "This molecule has a named R-group definition or attachment point."
                     "Use CDX or CDXML to retain named R-groups and their attachment points")
                    {:kind :named-r-group})))
  (let [symbols (when (#{:geometry :search} mode)
                  (into #{} (keep (fn [[id node]] (when (terminal-r-group? document id node) id))) (:nodes document)))
        queries (filter (comp :element-list val) (:nodes document))
        aliases (filter (comp :mol-alias val) (:nodes document))
        unexpanded (keep (fn [[id node]]
                           (when-not (or (contains? symbols id) (:element-list node) (atoms/simple-label? node))
                             [id (or (:label node) (:generic-nickname node))])) (:nodes document))]
    (when (some #(= :unsupported-mol (:kind %)) (:warnings document))
      (throw (ex-info "Resolve the unsupported MOL annotations before chemical conversion" {:warnings (:warnings document)})))
    (when (and (seq aliases) (not= :ctfile mode))
      (throw (ex-info (str "Resolve these atom aliases before chemical conversion: "
                           (str/join ", " (distinct (map (comp :mol-alias val) aliases))))
                      {:kind :atom-alias :atoms (mapv key aliases)})))
    (when (and (seq queries) (not= :ctfile mode))
      (throw (ex-info (case mode
                       :geometry "Resolve the atom lists before geometry cleanup"
                       :properties "Resolve the atom lists before calculating molecular properties"
                       :check "Resolve the atom list to check this part of the structure."
                       (if (some (comp atoms/generic-atom-list? val) queries)
                         "Use CDX, CDXML or editable SVG to retain generic groups in atom lists."
                         "Use MOL, SDF, CDX or CDXML to export query atom lists"))
                      {:kind :element-list :atoms (mapv key queries)})))
    (when (not= :ctfile mode)
      (when (some :ring-bond-count (vals (:nodes document)))
        (throw (ex-info (case mode
                         :geometry "Resolve atom ring-bond queries before geometry cleanup"
                         :properties "Resolve atom ring-bond queries before calculating molecular properties"
                         "Use MOL, SDF, CDX or CDXML to retain atom ring-bond queries")
                        {:kind :ring-bond-count})))
      (when (some :unsaturation (vals (:nodes document)))
        (throw (ex-info (case mode
                          :geometry "Resolve atom unsaturation queries before geometry cleanup"
                          :properties "Resolve atom unsaturation queries before calculating molecular properties"
                          "Use a query format such as CDX or CDXML to retain atom unsaturation constraints")
                        {:kind :unsaturation})))
      (when (some :substitution-count (vals (:nodes document)))
        (throw (ex-info (case mode
                          :geometry "Resolve substitution count queries before geometry cleanup"
                          :properties "Resolve substitution count queries before calculating molecular properties"
                          "Use a query format or editable SVG to retain substitution count constraints")
                        {:kind :substitution-count})))
      (when (some :hydrogen-query (vals (:nodes document)))
        (throw (ex-info (case mode
                          :geometry "Resolve hydrogen count queries before geometry cleanup"
                          :properties "Resolve hydrogen count queries before calculating molecular properties"
                          "Use MOL, SDF or editable SVG to retain hydrogen count queries")
                        {:kind :hydrogen-query})))
      (when-let [query (some #(when (some % (vals (:bonds document))) %)
                             [:query-order :topology])]
        (let [description (if (= query :topology) "bond topology queries" "bond order queries")]
          (throw (ex-info (case mode
                            :geometry (str "Resolve the " description " before geometry cleanup")
                            :properties (str "Resolve the " description " before calculating molecular properties")
                            (str "Use MOL, SDF, CDX or CDXML to export " description))
                          {:kind query})))))
    (when (some (comp :hydrogen-count val) queries)
      (throw (ex-info "Use CDX or CDXML to retain explicit hydrogen counts on query atoms"
                      {:kind :element-list})))
    (when (seq unexpanded)
      (throw (ex-info (str (cond
                             (= mode :geometry) "Resolve these labels before geometry cleanup: "
                             (= mode :properties) "Resolve these labels before calculating molecular properties: "
                             (= mode :check) "No chemical graph is defined for "
                             (every? #(get-in document [:nodes (first %) :generic-nickname]) unexpanded)
                             "Resolve generic substituents before chemical export: "
                             :else "Expand these labels before chemical export: ")
                           (str/join ", " (distinct (map second unexpanded))))
                      {:kind :unexpanded-labels :atoms (mapv first unexpanded)})))
    (when-let [warning (first (filter #(or (= :unsupported-chemistry (:kind %)) (:chemical? %)) (:warnings document)))]
      (throw (ex-info (str "Chemical conversion would discard unsupported source chemistry. " (:message warning))
                      {:kind :unsupported-chemistry :warning warning})))
    (when (empty? (:nodes document)) (throw (ex-info "Select or draw a molecular structure first" {})))
    ;; RDKit uses a temporary dummy atom for each declared R attachment.
    (molfile/validate (reduce #(assoc-in %1 [:nodes %2 :elem] :*) document symbols))))

(defn- expand-chemical-site [graph id]
  (let [[expanded members] (abbreviations/expand-with-members graph id)]
    [(vary-meta expanded update ::display-atom (fnil into {}) (map #(vector % id) members)) members]))

(defn- expanded-chemical-graph [document]
  (reduce (fn [graph id] (first (expand-chemical-site graph id)))
          document (abbreviations/expandable-ids document (m/all-items document))))

(defn checked-graph [document mode]
  (check-expanded-graph (expanded-chemical-graph document) mode))

(defn require-chemical-graph [document]
  (checked-graph document :chemical))

(defn smiles-of [^js molecule] (.get_smiles molecule))

(defn enhanced-smiles-of [^js molecule groups]
  (let [[smiles extensions] (str/split (.get_cxsmiles molecule) #" \|" 2)
        stereo (re-seq #"(?:^|,)(([ao&])\d*:\d+(?:,\d+)*)" (or extensions ""))
        kinds {"a" :absolute "o" :or "&" :and}
        expected (sort (map (fn [[[kind] ids]] [kind (count ids)]) groups))
        actual (sort (map (fn [[_ field kind]] [(kinds kind) (count (str/split field #","))]) stereo))]
    (when (and (seq groups) (not= expected actual))
      (throw (ex-info "Some enhanced stereo groups no longer have assigned stereochemistry" {})))
    (if (seq stereo) (str smiles " |" (str/join "," (map second stereo)) "|") smiles)))

(defn graph-smiles-writer [graph]
  (if-let [groups (not-empty (m/stereo-groups graph))]
    #(enhanced-smiles-of % groups)
    smiles-of))

(defn molecule-atoms [^js molecule]
  (get-in (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true) [:molecules 0 :atoms]))

(def ^:private generic-atom-probe
  (delay (molfile/write-v2000
          (assoc m/blank :nodes (into {} (map-indexed (fn [index label]
                                                        [(inc index) {:elem (keyword label) :pos [0 0]}])
                                                      atoms/ctfile-generic-atoms))))))

(defn- query-elements [{:keys [descr negated val children]}]
  (let [listed (case descr
                 "AtomAtomicNum" (if-let [element (get atoms/elements val)] #{element} #{})
                 "AtomOr" (into #{} (mapcat query-elements) children)
                 (throw (ex-info "Could not read the toolkit's generic atom definition" {:predicate descr})))]
    (if negated (set/difference atoms/element-set listed) listed)))

(defn generic-atom-classes [toolkit]
  (rdkit/use-molecule toolkit @generic-atom-probe
    (fn [^js query]
      (let [extensions (get-in (js->clj (js/JSON.parse (.get_json query)) :keywordize-keys true)
                               [:molecules 0 :extensions])
            predicates (:atomQueries (first (filter #(= "rdkitQueries" (:name %)) extensions)))]
        (zipmap atoms/ctfile-generic-atoms (map query-elements predicates))))))

(defn expand-generic-atom-list [classes unsupported-prefix {:keys [elements generic-names exclude?]}]
  (when-let [unsupported (seq (remove classes generic-names))]
    (throw (ex-info (str unsupported-prefix (str/join ", " unsupported)
                         ". Use A, M, Q or X, or list the elements explicitly.")
                    {:kind :generic-atom-list :names (vec unsupported)})))
  (let [listed (into (set elements) (mapcat classes) generic-names)
        complement (set/difference atoms/element-set listed)
        ;; Keep the smaller side of the same set, but CTfiles need at least one element.
        invert? (and (seq complement) (< (count complement) (count listed)))
        selected (if invert? complement listed)]
    (atoms/element-list (filterv selected atoms/elements) (if invert? (not exclude?) exclude?))))

(defn- check-ordered-stereo [graph molecule]
  (when (some :tetrahedral-order (vals (:nodes graph)))
    (let [atoms (molecule-atoms molecule)]
      (doseq [[index id] (map-indexed vector (sort (keys (:nodes graph))))
              :let [order (m/tetrahedral-order graph id)] :when order]
        (when-not (= (stereobonds/toolkit-order order) (get-in atoms [index :stereo]))
          (throw (ex-info "Could not verify this stereocentre with the current bond directions" {:atom id})))))))

(defn- located-parse-error [toolkit graph]
  ;; The original CTfile may use a different atom order. Diagnose using a new
  ;; connection table, whose zero-based indexes follow the sorted drawing IDs.
  (when-let [log (rdkit/parse-error-log toolkit (molfile/write (dissoc graph :mol-source)))]
    (let [ids (vec (sort (keys (:nodes graph))))
          owner (::display-atom (meta graph))
          at-index #(get ids (js/parseInt % 10))]
      (or (when-let [[_ index element valence]
                     (re-find #"Explicit valence for atom #\s*(\d+)\s+([A-Za-z]+),\s*(\d+),\s*is greater than permitted" log)]
            (when-let [id (at-index index)]
              (ex-info (str element (if (get owner id) " inside a condensed label has valence " " has valence ") valence
                            ". Check its bonds, charge and hydrogen count.")
                       {:kind :invalid-valence :atoms [(get owner id id)]})))
          (when-let [[_ indices]
                     (or (re-find #"Unkekulized atoms:\s*([0-9 ]+)" log)
                         (re-find #"non-ring atom (\d+) marked aromatic" log))]
            (when-let [atoms (seq (keep at-index (re-seq #"\d+" indices)))]
              (ex-info "Could not assign aromatic bond orders. Check the aromatic bonds and charges."
                       {:kind :invalid-aromaticity :atoms (vec (distinct (map #(get owner % %) atoms)))})))))))

(defn- use-graph-molecule [toolkit graph f]
  (try
    (rdkit/use-molecule toolkit (molfile/write graph) f)
    (catch :default error
      (throw (or (when (= :rdkit-parse (:kind (ex-data error)))
                   (try (located-parse-error toolkit graph) (catch :default _ nil)))
                 error)))))

(defn- with-graph-molecule [graph f]
  (.then (ready!) #(use-graph-molecule % graph f)))

(defn- with-chemical-graph [graph f]
  (with-graph-molecule graph
    (fn [molecule]
      (check-ordered-stereo graph molecule)
      (f molecule))))

(defn smiles-warnings [document]
  (cond-> (vec (m/native-aromatic-warnings document))
    (some :mol-data (vals (:objects document)))
    (conj "MOL data labels require MOL, SDF or editable SVG.")
    (some :reaction-center (abbreviations/chemical-bonds document))
    (conj "SMILES omits reacting-centre annotations.")
    (some :atom-number (abbreviations/chemical-nodes document))
    (conj "SMILES omits drawing atom numbers.")
    (seq (cip/marked-items document))
    (conj "SMILES stores stereochemical configurations without their drawing labels.")
    (some #(#{1 3} (:radical %)) (abbreviations/chemical-nodes document))
    (conj "SMILES retains radical electron counts but does not distinguish singlet and triplet spin states.")))

(defn write-graph-smiles [graph]
  (with-chemical-graph graph (graph-smiles-writer graph)))

(defn write-smiles [document]
  (write-graph-smiles (require-chemical-graph document)))

(defn- hydrogen-graph [document ids]
  (let [components (filter #(some ids %) (m/components document))
        selection (into #{} (mapcat #(m/molecular-items document %)) components)]
    (require-chemical-graph (m/selected-document document selection))))

(defn- hydrogen-identity [graph ^js molecule]
  (.remove_hs_in_place molecule "{\"removeMapped\":false,\"removeWithWedgedBond\":true,\"removeDefiningBondStereo\":true}")
  ((graph-smiles-writer graph) molecule))

(defn change-hydrogens [document selection mode]
  (let [selected (hydrogens/atom-ids document selection)
        collapse? (= :collapse mode)
        removable (when collapse? (hydrogens/removable document selected))
        ids (if collapse? (set (keys removable)) selected)]
    (if (empty? ids) (js/Promise.resolve {:document document :count 0})
      (let [graph (hydrogen-graph document ids)]
        (with-chemical-graph graph
          (fn [molecule]
            (let [atoms (zipmap (sort (keys (:nodes graph))) (molecule-atoms molecule))
                  counts (update-vals (select-keys atoms ids) #(:impHs % 0))
                  stereo (update-vals (select-keys atoms ids) :stereo)
                  expected (hydrogen-identity graph molecule)
                  {updated :document changes :changes} (if collapse? (hydrogens/collapse-atoms document counts removable)
                                                         (hydrogens/add-atoms document counts))
                  total (reduce + (map #(count (or (:added %) (:removed %))) (vals changes)))
                  verify (fn [repair?]
                           (let [candidate (-> (hydrogens/restore-stereo document updated stereo changes repair?)
                                               hydrogens/complete)
                                 graph (hydrogen-graph candidate ids)]
                             (-> (with-chemical-graph graph #(hydrogen-identity graph %))
                                 (.then #(when (= expected %) candidate)))))]
              (if (zero? total) {:document document :count 0}
                (-> (verify false)
                    (.then #(or % (verify true)))
                    (.then (fn [result]
                             (when-not result (throw (ex-info "Changing the hydrogens would alter the chemistry or stereochemistry" {})))
                             {:document result :count total})))))))))))

(defn- geometry-stereo-table [graph]
  (with-molecule (molfile/write-v3000 graph)
    (fn [^js molecule]
      (select-keys (get-in (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true) [:molecules 0])
                   [:atoms :bonds :stereoGroups]))))

(defn- alkene-signature [document selection ends]
  (let [graph (require-chemical-graph (m/selected-document document selection))
        ;; V3000 numbering is stable for both layouts. Compare each atom and bond in place.
        indices (zipmap (sort (keys (:nodes graph))) (range))
        target (set (map indices ends))]
    (-> (geometry-stereo-table graph)
        (.then (fn [table]
                 (let [index (first (keep-indexed (fn [i b] (when (= target (set (:atoms b))) i)) (:bonds table)))]
                   {:stereo (get-in table [:bonds index :stereo])
                    :table (cond-> table (some? index) (update-in [:bonds index] dissoc :stereo))}))))))

(defn- mirrored-branch-preview [document side preview]
  (assoc side :preview preview :obstacles (arrange/mirrored-branch-obstacles document side preview)))

(defn alkene-flips [document id]
  (let [sides (arrange/alkene-sides document id)
        ends (m/ends (get-in document [:bonds id]))
        selection (into #{} (map #(vector :nodes %)) (mapcat :atoms sides))
        signature #(alkene-signature % selection ends)]
    (when-not (seq sides)
      (throw (ex-info "Choose a non-ring carbon double bond with a substituent at each end" {})))
    (-> (signature document)
        (.then (fn [{:keys [stereo table]}]
                 (if-let [opposite ({"cis" "trans" "trans" "cis"} stereo)]
                   (let [expected {:stereo opposite :table table}
                         verify (fn [side]
                                  (let [mirrored (-> (arrange/flip-alkene-side document side)
                                                     (assoc-in [:bonds id :clear-source-stereo?] true))
                                        preview (:document (reaction-geometry/reflow-edited-participants document mirrored))]
                                    (.then (signature preview)
                                           #(when (= expected %) (mirrored-branch-preview document side preview)))))]
                     (js/Promise.all (into-array (map verify sides))))
                   (throw (ex-info "This bond has no assigned alkene geometry to flip" {})))))
        (.then (fn [verified]
                 (or (not-empty (filterv some? (array-seq verified)))
                     (throw (ex-info "The flip would change neighbouring stereochemistry" {}))))))))

(defn branch-reflections [document id & [fixed]]
  (let [sides (cond->> (arrange/branch-reflection-sides document id)
                fixed (filterv #(= fixed (:fixed %))))]
    (when-not (seq sides)
      (throw (ex-info "Choose a non-ring single bond with a branch off its axis" {})))
    (let [selection (into #{} (map #(vector :nodes %))
                          (m/component document (:fixed (first sides))))
          signature #(geometry-stereo-table (require-chemical-graph (m/selected-document % selection)))]
      (-> (signature document)
          (.then (fn [expected]
                   (let [verify (fn [side]
                                  (let [reflected (arrange/reflect-branch-side document id side)
                                        preview (reaction-geometry/follow-edited-participants document reflected)]
                                    (.then (signature preview)
                                           #(when (= expected %) (mirrored-branch-preview document side preview)))))]
                     (js/Promise.all (into-array (map verify sides))))))
          (.then (fn [verified]
                   (or (not-empty (filterv some? (array-seq verified)))
                       (throw (ex-info "Reflecting this branch would change its stereochemistry" {})))))))))

(defn- tetrahedral-table [document selection & [include-potential?]]
  (let [graph (require-chemical-graph (m/selected-document document selection))
        indices (zipmap (sort (keys (:nodes graph))) (range))]
    (with-chemical-graph (dissoc graph :mol-source)
      (fn [^js molecule]
        (let [table (get-in (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true) [:molecules 0])]
          (when-not (= (count indices) (count (:atoms table)))
            (throw (ex-info "Could not match stereochemistry to the drawing atoms" {})))
          (cond-> {:indices indices :table (select-keys table [:atoms :bonds :stereoGroups])}
            include-potential?
            (assoc :unassigned (into #{} (keep (fn [[index label]] (when (= "(?)" label) index)))
                                     (array-seq (aget (js/JSON.parse (.get_stereo_tags molecule)) "CIP_atoms"))))))))))

(defn- tetrahedral-signature [document selection id]
  (.then (tetrahedral-table document selection)
         (fn [{:keys [indices table]}]
           (let [index (indices id)]
             (when-not (some? index)
               (throw (ex-info "Could not match stereochemistry to this atom" {})))
             {:stereo (get-in table [:atoms index :stereo])
              :table (update-in table [:atoms index] dissoc :stereo)}))))

(defn- normalized-stereo-table [table]
  (update table :bonds #(mapv (fn [bond] (update bond :atoms sort)) %)))

(defn- ring-stereo [{:keys [indices table unassigned]} ring]
  (into {} (keep (fn [atom]
                   (let [index (indices atom)
                         sense (get-in table [:atoms index :stereo])]
                     (cond
                       (#{"cw" "ccw"} sense) [atom sense]
                       (unassigned index) [atom :unknown]))))
        ring))

(defn- require-stereocentre-wedges [document id]
  (let [wedges (m/stereocentre-bonds document id)]
    (or (seq wedges)
        (throw (ex-info "Choose a stereocentre with a wedge or hashed wedge" {})))))

(defn- show-stereocentre-bond [document id]
  (m/retain-tetrahedral-orders (stereobonds/materialize document [id]) [id]))

(defn- rewrite-wedges [document id wedges properties]
  (let [native? (or (:cdx-source document) (seq (:cdx-imports document)))]
    (reduce (fn [drawing [bond-id bond]]
              (m/edit-bond drawing bond-id (cond-> (properties bond)
                                             native? (assoc :clear-source-stereo? true))))
            (update-in document [:nodes id]
                       #(cond-> (dissoc % :mol-parity) native? (assoc :clear-source-stereo? true)))
            wedges)))

(defn- expected-inversions [{:keys [indices table]} ids]
  (reduce (fn [result id]
            (let [path [:atoms (indices id) :stereo]
                  opposite ({"cw" "ccw" "ccw" "cw"} (get-in result path))]
              (when-not opposite
                (throw (ex-info "This atom has no assigned tetrahedral configuration" {:atom id})))
              (assoc-in result path opposite)))
          table ids))

(defn invert-stereocentres [document ids]
  (when (empty? ids)
    (throw (ex-info "Select a stereocentre with a wedge, hashed wedge or assigned configuration" {})))
  (let [ids (set ids)
        before (m/retain-tetrahedral-orders (stereobonds/materialize document ids) ids)
        invert (fn [doc id]
                 (rewrite-wedges doc id (require-stereocentre-wedges doc id)
                                 #(hash-map :display (m/opposite-wedge-face (:display %)))))
        updated (reduce invert before (sort ids))
        checks (for [component (m/components before)
                     :let [centres (set/intersection ids component)]
                     :when (seq centres)
                     :let [selection (m/molecular-items before component)]]
                 (-> (tetrahedral-table before selection)
                     (.then (fn [original]
                              (let [expected (expected-inversions original centres)]
                                (.then (tetrahedral-table updated selection)
                                       (fn [{:keys [table indices]}]
                                         (when-not (and (= indices (:indices original)) (= table expected))
                                           (throw (ex-info "Inversion would change another stereochemical assignment" {}))))))))))]
    (-> (js/Promise.all (into-array checks))
        (.then #(m/retain-warnings updated)))))

(defn invert-stereocentre [document id]
  (invert-stereocentres document [id]))

(defn mark-stereo-unknown [document id]
  (let [document (show-stereocentre-bond document id)
        wedges (require-stereocentre-wedges document id)
        selection (m/molecular-items document (m/component document id))
        signature #(tetrahedral-signature % selection id)
        reference (update-in document [:nodes id] dissoc :stereo-group :stereo-label :stereo-label-hidden?)
        plain (rewrite-wedges reference id wedges
                              (fn [bond]
                                ;; Keep the narrow end first, as in the chemical export of the original wedge.
                                {:display :solid :ends (into [id] (disj (:nodes bond) id))}))
        candidates (sort-by (fn [[bond-id bond]]
                              [(count (m/incident-bonds document (first (disj (:nodes bond) id)))) bond-id])
                            wedges)]
    (letfn [(place-wave [expected [[bond-id] & remaining]]
              (if bond-id
                (let [updated (m/edit-bond plain bond-id {:display :wavy})]
                  (.then (signature updated)
                         #(if (= expected %) (m/retain-warnings updated) (place-wave expected remaining))))
                (throw (ex-info "Marking this centre unknown would change another stereochemical assignment" {}))))]
      (-> (signature reference)
          (.then (fn [{:keys [stereo] :as before}]
                   (when-not (#{"cw" "ccw"} stereo)
                     (throw (ex-info "This atom has no assigned tetrahedral configuration" {})))
                   (place-wave (assoc before :stereo nil) candidates)))))))

(defn mark-stereocentres-unknown [document ids]
  (reduce (fn [pending id] (.then pending #(mark-stereo-unknown % id)))
          (js/Promise.resolve document) (sort ids)))

(defn edit-stereo [document ids changes]
  (when (empty? ids) (throw (ex-info "Select a stereocentre with a wedge or hashed wedge" {})))
  (let [group-change? (contains? changes :group)
        group (when group-change? (atoms/parse-stereo-group (:group changes)))
        visibility-change? (contains? changes :show-label)
        updated (reduce (fn [doc id]
                          (update-in doc [:nodes id]
                                     (fn [node]
                                       (let [node (cond-> node
                                                    (and group-change? group) (assoc :stereo-group group)
                                                    (and group-change? (nil? group))
                                                    (dissoc :stereo-group :stereo-label :stereo-label-hidden?))]
                                         (if (and visibility-change? (:stereo-group node))
                                           (if (:show-label changes) (dissoc node :stereo-label-hidden?)
                                               (assoc node :stereo-label-hidden? true))
                                           node)))))
                        document ids)
        assigned (when group (into #{} (remove #(= group (get-in document [:nodes % :stereo-group]))) ids))]
    (if (empty? assigned) (js/Promise.resolve updated)
      (let [wedged (into #{} (keep m/wedged-atom) (vals (:bonds document)))]
        (when-not (every? #(or (wedged %) (m/tetrahedral-order document %)) assigned)
          (throw (ex-info "Draw a wedge or hashed wedge from each stereocentre first" {})))
        (let [component-ids (into #{} (mapcat identity) (filter #(some assigned %) (m/components document)))
              part (m/selected-document updated (set (map #(vector :nodes %) component-ids)))
              ;; Only the newly assigned atoms determine whether this edit is valid.
              probe (reduce #(update-in %1 [:nodes %2] dissoc :stereo-group) part (set/difference component-ids assigned))]
          (-> (write-smiles probe)
              (.then (fn [_] updated))))))))

(defn geometry-smiles [document]
  (write-graph-smiles (checked-graph document :geometry)))

(defn prepare-chemdraw-stereo
  "Add verified native stereobonds to an export copy."
  [document]
  (let [centres (into #{} (filter #(m/tetrahedral-order document %)) (keys (:nodes document)))]
    (if (empty? centres)
      (js/Promise.resolve document)
      (let [prepared (m/retain-tetrahedral-orders (stereobonds/materialize-for-chemdraw document centres) centres)
            verify (fn [atoms]
                     (let [items (m/molecular-items document atoms)]
                       (-> (js/Promise.all #js [(geometry-smiles (m/selected-document document items))
                                               (geometry-smiles (m/selected-document prepared items))])
                           (.then (fn [[before after]]
                                    (when (not= before after)
                                      (throw (ex-info "The added stereobonds would change molecular identity or stereochemistry"
                                                      {:atoms atoms}))))))))]
        (-> (js/Promise.all (into-array (map verify (filter #(some centres %) (m/components document)))))
            (.then (constantly prepared)))))))

(defn canonical-smiles [text]
  (with-molecule text (if (or (str/includes? text " |") (str/includes? text "BEGIN COLLECTION"))
                        #(enhanced-smiles-of % nil) smiles-of)))

(defn validate-molecule [document]
  (with-graph-molecule (require-chemical-graph document)
    (fn [^js molecule] {:smiles (.get_smiles molecule) :atoms (.get_num_atoms molecule) :bonds (.get_num_bonds molecule)})))

(def ^:private subscript (zipmap "0123456789" "₀₁₂₃₄₅₆₇₈₉"))
(def ^:private superscript (zipmap "0123456789+-" "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻"))

(defn charge-sign [charge]
  (str (when (> (abs charge) 1) (abs charge)) (cond (neg? charge) "-" (pos? charge) "+")))

(defn- molecular-formula [composition charge]
  (let [carbon? (some (fn [[[element] _]] (= :C element)) composition)
        alphabet (fn [[[element isotope]]]
                   [(if carbon? (get {:C 0 :H 1} element 2) 0) (name element) isotope])]
    (str (apply str (for [[[element isotope] n] (sort-by alphabet composition)]
                      (str (when (pos? isotope) (str/escape (str isotope) superscript))
                           (name element)
                           (when (> n 1) (str/escape (str n) subscript)))))
         (str/escape (charge-sign charge) superscript))))

(defn- measured-molecule [^js molecule component-count]
  (let [data (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true)
        defaults (get-in data [:defaults :atom])
        structure (map #(merge defaults %) (get-in data [:molecules 0 :atoms]))
        composition (reduce (fn [counts {:keys [z isotope impHs]}]
                              (let [element (get atoms/elements z)]
                                (when-not element
                                  (throw (ex-info "Replace attachment or query atoms with specific elements first" {})))
                                (cond-> (update counts [element isotope] (fnil inc 0))
                                  (pos? impHs) (update [:H 0] (fnil + 0) impHs))))
                            {} structure)
        charge (reduce + (map :chg structure))
        {:keys [amw exactmw]} (js->clj (js/JSON.parse (.get_descriptors molecule)) :keywordize-keys true)]
    (when-not (every? js/Number.isFinite [amw exactmw])
      (throw (ex-info "Mass could not be calculated for this structure" {})))
    {:formula (molecular-formula composition charge)
     :average-mass amw :exact-mass exactmw :charge charge :components component-count}))

(defn- rdkit-representation [^js molecule]
  (let [data (js->clj (js/JSON.parse (.get_json molecule)) :keywordize-keys true)]
    (some #(when (= "rdkitRepresentation" (:name %)) %) (get-in data [:molecules 0 :extensions]))))

(defn- molblock-bond-orders [^js molecule atoms]
  (let [printed (molfile/read (.get_v3Kmolblock molecule))]
    (into {} (map (fn [bond] [(into #{} (map atoms) (:nodes bond)) (:order bond)]))
          (vals (:bonds printed)))))

(defn aromatic-component [document ids]
  (let [part (m/selected-document document (into #{} (map #(vector :nodes %)) ids))
        graph (require-chemical-graph part)
        atoms (vec (sort (keys (:nodes graph))))
        bonds (vec (sort (keys (:bonds graph))))
        bond-ids (into {} (map (fn [[id bond]] [(:nodes bond) id])) (:bonds graph))]
    (with-molecule (molfile/write graph)
      (fn [^js molecule]
        (let [perception (rdkit-representation molecule)
              systems (aromatic/systems (mapv #(mapv atoms %) (:atomRings perception))
                                        (set (map atoms (:aromaticAtoms perception)))
                                        (set (map bonds (:aromaticBonds perception))) bond-ids)
              visible (filterv #(and (every? ids (:boundary %)) (every? (:bonds part) (:bonds %))) systems)
              ids (vec (sort ids))]
          (when (seq visible) {:atoms ids :signature (m/aromatic-signature document ids) :systems visible}))))))

(defn- reaction-aromatic-evidence [document atoms]
  (let [bonds (into #{} (keep (fn [[id bond]]
                               (when (every? atoms (:nodes bond)) id))) (:bonds document))]
    (when (and (seq atoms) (>= (count bonds) (count atoms)))
      (-> (js/Promise.resolve nil)
          (.then #(aromatic-component document atoms))
          (.then (fn [entry] {:aromatic (into #{} (mapcat :bonds) (:systems entry))}))
          (.catch (fn [_] {:unchecked bonds}))))))

(defn reaction-bond-changes-for-steps [document steps]
  (let [participants (mapv (fn [step] (into #{} (map set) (concat (:reactants step) (:products step)))) steps)
        ;; A shared intermediate needs one aromaticity check per review.
        evidence (into {} (map (fn [atoms] [atoms (reaction-aromatic-evidence document atoms)]))
                       (distinct (mapcat seq participants)))
        compare-step (fn [step ids]
                       (-> (js/Promise.all (into-array (keep evidence ids)))
                           (.then #(reactions/bond-changes document step
                                                           (reduce (partial merge-with set/union) {} (array-seq %))))))]
    (js/Promise.all (into-array (map compare-step steps participants)))))

(defn- select-aromatic-systems [entries match?]
  (keep (fn [entry]
          (when-let [systems (not-empty (filterv match? (:systems entry)))]
            (assoc entry :systems systems))) entries))

(defn- aromatic-circle-style [system]
  (select-keys system [:circle-style :face-styles]))

(defn- hide-aromatic-circles [entries]
  (let [styled (select-aromatic-systems entries (comp seq aromatic-circle-style))]
    (map #(update % :systems (partial mapv (fn [system] (assoc system :hidden? true)))) styled)))

(defn- show-aromatic-circles [prior verified]
  (let [saved (into {} (map (juxt :bonds aromatic-circle-style)) (mapcat :systems prior))
        seen (into #{} (mapcat :bonds) (mapcat :systems verified))
        unmatched (select-aromatic-systems prior #(not-any? seen (:bonds %)))
        restore (fn [system] (merge system (saved (:bonds system))))]
    (concat unmatched (map #(update % :systems (partial mapv restore)) verified))))

(defn aromatic-depiction [document selection mode & [at]]
  (let [selected (if (seq at) (set at) (m/selection-nodes document selection))
        all? (and (empty? selection) (empty? at))
        targets (filterv #(or all? (some selected %)) (m/components document))
        touched (into #{} cat targets)
        entries (m/aromatic-entries document)
        at-system? (fn [{:keys [boundary seams]}] (every? (into seams boundary) at))
        [prior untouched] (if (seq at)
                            [(select-aromatic-systems entries at-system?)
                             (select-aromatic-systems entries (complement at-system?))]
                            ((juxt filter remove) #(some touched (:atoms %)) entries))
        visible (remove :hidden? (mapcat :systems prior))
        mode (if (= mode :toggle) (if (seq visible) :bonds :circle) mode)]
    (-> (if (= mode :circle)
          (js/Promise.all (into-array (for [ids targets]
                                       (-> (js/Promise.resolve nil) (.then #(aromatic-component document ids))
                                           (.catch (constantly :unverified))))))
          (js/Promise.resolve #js []))
        (.then (fn [values]
                 (let [results (array-seq values)
                       verified (cond-> (filter map? results) (seq at) (select-aromatic-systems at-system?))
                       systems (if (= mode :circle) (count (mapcat :systems verified)) (count visible))
                       revised (when (pos? systems)
                                 (vec (concat untouched
                                              (if (= mode :circle)
                                                (show-aromatic-circles prior verified)
                                                (hide-aromatic-circles prior)))))]
                   {:document (cond (nil? revised) document
                                    (seq revised) (assoc document :aromatic revised)
                                    :else (dissoc document :aromatic))
                    :mode mode :systems systems
                    :unverified (count (filter #{:unverified} results))}))))))

(defn- aromatic-repair-graph [document ids]
  (require-chemical-graph (m/selected-document document (m/molecular-items document ids))))

(defn- checked-aromatic-orders [document ids bonds]
  (let [graph (aromatic-repair-graph document ids)
        ring-atoms (into #{} (mapcat #(get-in graph [:bonds % :nodes])) bonds)
        written-h (into {} (keep (fn [id]
                                   (when (= 1 (get-in graph [:nodes id :hydrogen-count])) [id 1]))) ring-atoms)
        input (reduce #(assoc-in %1 [:bonds %2 :order] 1.5) graph bonds)
        ;; Use a temporary explicit H for a written NH. Fractional bond
        ;; orders alone cannot express its valence in an MDL atom record.
        {probe :document expanded :changes} (hydrogens/add-atoms input written-h)
        probe (reduce #(update-in %1 [:nodes %2] dissoc :hydrogen-count :valence) probe (keys expanded))
        atoms (vec (cons nil (sort (keys (:nodes probe)))))
        bond-order (vec (sort (keys (:bonds probe))))]
    (with-chemical-graph probe
      (fn [^js molecule]
        (let [perceived (into #{} (map bond-order) (:aromaticBonds (rdkit-representation molecule)))
              by-pair (molblock-bond-orders molecule atoms)
              orders (into {} (map (fn [id] [id (by-pair (get-in graph [:bonds id :nodes]))])) bonds)]
          (when-not (and (set/subset? bonds perceived) (every? #{1 2} (vals orders)))
            (throw (ex-info "The marked rings could not all be verified as aromatic" {})))
          {:orders orders :identity (hydrogen-identity probe molecule) :atoms ids})))))

(defn- verify-aromatic-orders [updated {:keys [atoms identity]}]
  (let [graph (aromatic-repair-graph updated atoms)]
    (-> (with-chemical-graph graph #(hydrogen-identity graph %))
        (.then (fn [actual]
                 (when-not (= identity actual)
                   (throw (ex-info "The alternating bonds would change the proposed molecule" {})))
                 (aromatic-component updated atoms))))))

(defn- finish-aromatic-repair [before updated candidates bonds entries]
  (let [recovered (select-aromatic-systems entries #(some bonds (:bonds %)))
        systems (mapcat :systems recovered)
        drawn (into #{} (mapcat :bonds) systems)
        faces (into #{} (comp (mapcat (partial drawing/aromatic-face-bonds updated)) (map :bonds)) systems)
        kept (select-aromatic-systems (m/aromatic-entries before) #(not-any? drawn (:bonds %)))
        existing (mapv #(assoc % :signature (m/aromatic-signature updated (:atoms %))) kept)
        styles (into {} (map (juxt :bonds :style)) candidates)
        style-system (partial aromatic-review/apply-circle-styles updated styles)
        styled (map #(update % :systems (partial mapv style-system)) recovered)]
    (when-not (and (set/subset? bonds drawn) (every? faces (keys styles)))
      (throw (ex-info "The marked rings do not form a supported aromatic depiction" {})))
    {:count (count candidates) :inspection-aromatic existing
     :document (-> updated
                   (m/delete-selection (into #{} (map #(vector :objects (:circle %))) candidates))
                   (aromatic-review/clear-reviewed bonds)
                   (assoc :aromatic (into existing styled)))}))

(defn restore-aromatic-orders [document selection]
  (let [candidates (aromatic-review/candidates document selection)
        bonds (into #{} (mapcat :bonds) candidates)
        affected (into #{} (mapcat #(get-in document [:bonds % :nodes])) bonds)
        components (filter #(some affected %) (m/components document))
        component-bonds (fn [ids] (into #{} (filter #(every? ids (get-in document [:bonds % :nodes]))) bonds))]
    (if (empty? candidates) (js/Promise.resolve {:document document :count 0})
      (-> (js/Promise.all (into-array (map #(checked-aromatic-orders document % (component-bonds %)) components)))
          (.then (fn [results]
                   (let [results (array-seq results)
                         updated (reduce (fn [doc {:keys [orders]}]
                                           (reduce-kv #(m/edit-bond %1 %2 {:order %3}) doc orders)) document results)]
                     (-> (js/Promise.all (into-array (map #(verify-aromatic-orders updated %) results)))
                         (.then #(finish-aromatic-repair document updated candidates bonds (array-seq %)))))))))))

(defn centroid [points]
  (v/scale (reduce v/translate [0 0] points) (/ 1 (count points))))

(defn fitted-angle [from to]
  ;; Fit a proper rotation in the y-down drawing coordinates.
  (v/angle
   (reduce v/translate [0 0]
           (map (fn [[x y :as a] [u w :as b]]
                  [(v/inner-product a b) (- (* x w) (* y u))]) from to))))

(defn cleanup-bond-length [document]
  (let [lengths (sort (map #(:bond-length (drawing/style document %)) (vals (:bonds document))))]
    (nth lengths (quot (count lengths) 2))))

(defn- place-cleaned-atoms [document ids position]
  (reduce (fn [doc id]
            (let [{:keys [abbreviation-axis pos]} (get-in doc [:nodes id])
                  target (position id)
                  turn (if abbreviation-axis
                         (let [neighbours (sort (m/neighbours document id))]
                           (fitted-angle (map #(v/displacement pos (get-in document [:nodes % :pos])) neighbours)
                                         (map #(v/displacement target (position %)) neighbours)))
                         0)
                  pose #(v/translate target (v/rotate-degrees (v/displacement pos %) turn))]
              (if (and (< (v/distance pos target) 1e-4) (< (abs turn) 1e-4))
                doc
                (update-in doc [:nodes id] m/transform-node pose)))) document ids))

(defn place-cleaned-component [document generated ids]
  (let [old #(get-in document [:nodes % :pos])
        center (centroid (mapv old ids))
        new-center (centroid (mapv generated ids))
        angle (fitted-angle (map #(v/displacement new-center (generated %)) ids)
                            (map #(v/displacement center (old %)) ids))
        ;; Use the closest orientation on the drawing's 30-degree grid.
        snapped (* 30 (js/Math.round (/ angle 30)))
        position #(v/translate center (v/rotate-degrees (v/displacement new-center (generated %)) snapped))
        placed (place-cleaned-atoms document ids position)
        labelled (drawing/reflow-imported-labels document placed ids)
        spaced (reduce drawing/space-abbreviation labelled ids)
        delta (v/displacement (centroid (mapv #(get-in spaced [:nodes % :pos]) ids)) center)]
    (if (< (v/len delta) 1e-4) spaced
        (m/transform-selection spaced #{} #(v/translate % delta)))))

(defn cleanup-stereobond [bond {:keys [ends mol-stereo]}]
  (cond
    (= :wavy (:display bond)) bond
    (#{1 6} mol-stereo)
    (let [forward? (= (first ends) (first (m/ends bond)))
          display (cond
                    (= 6 mol-stereo) (if forward? :hash :hash-end)
                    (#{:hollow :hollow-end} (:display bond)) (if forward? :hollow :hollow-end)
                    :else (if forward? :wedge :wedge-end))]
      (assoc bond :display display :mol-stereo mol-stereo))
    (or (m/wedged-atom bond) (#{1 6} (:mol-stereo bond)))
    (assoc bond :display :solid :mol-stereo 0)
    :else bond))

(defn verified-cleanup [geometry identity graph stereo & [movable-bonds]]
  (-> (geometry-smiles geometry)
      (.then (fn [smiles]
               (if (= identity smiles)
                 geometry
                 ;; Keep the original endpoints and line styles unless a wedge needs to change.
                 (let [rewedged (update geometry :bonds
                                         (fn [bonds]
                                           (into {} (map (fn [[id bond]]
                                                           [id (if (or (nil? movable-bonds) (movable-bonds id))
                                                                 (cleanup-stereobond bond (stereo (get-in graph [:bonds id :nodes])))
                                                                 bond)]))
                                                 bonds)))]
                   (-> (geometry-smiles rewedged)
                       (.then (fn [verified]
                                (when-not (= identity verified)
                                  (throw (ex-info "Cleanup would change molecular identity or stereochemistry" {})))
                                rewedged)))))))))

(defn- cleanup-template [document]
  (let [graph (checked-graph document :geometry)
        index (vec (cons nil (sort (keys (:nodes graph)))))]
    (with-chemical-graph graph
      (fn [^js molecule]
        (let [identity ((graph-smiles-writer graph) molecule)
              arranged (generated-document molecule (cleanup-bond-length document))
              positions (into {} (map (fn [[id node]] [(get index id) (:pos node)])) (:nodes arranged))
              bonds (into {} (map (fn [bond]
                                    [(set (map #(get index %) (:nodes bond)))
                                     (assoc bond :ends (mapv #(get index %) (m/ends bond)))])) (vals (:bonds arranged)))]
          (when-not (and (= (set (rest index)) (set (keys positions)))
                         (= (set (map :nodes (vals (:bonds graph)))) (set (keys bonds))))
            (throw (ex-info "Cleanup could not match the original atoms and bonds" {})))
          {:graph graph :identity identity :positions positions :stereo bonds})))))

(defn cleaned-component [document]
  (-> (cleanup-template document)
      (.then (fn [{:keys [identity graph positions stereo]}]
               (let [geometry (place-cleaned-component document positions (sort (keys (:nodes document))))]
                 (verified-cleanup geometry identity graph stereo))))))

(defn- cleanup-stroke [document bond]
  (let [style (drawing/style document bond)
        radius (/ (or (drawing/bond-clearance-width bond style) (:line-width style)) 2)
        axis (mapv #(get-in document [:nodes % :pos]) (m/ends bond))]
    {:axis axis :box (v/segment-box axis radius) :radius radius}))

(defn- chemical-ink [document atoms bonds]
  (into {}
        (concat
         (for [id atoms :let [[l t r b :as box] (drawing/bounds document [id] [])]
               :when (and (< l r) (< t b))]
           [[:nodes id] [{:box box}]])
         (for [id bonds]
           [[:bonds id] [(cleanup-stroke document (get-in document [:bonds id]))]]))))

(defn- cleanup-followers [document atoms]
  (into #{}
        (concat
         (for [[id {:keys [anchors]}] (:objects document)
               :when (some #(some atoms (m/selection-nodes document [(:item %)])) (vals anchors))]
           id)
         (mapcat m/step-objects
                 (filter (fn [step]
                           (and (:follow-participants? step) (reactions/participant-arrow document step)
                                (some atoms (mapcat identity (mapcat step m/reaction-molecule-roles)))))
                         (mapcat val (:schemes document)))))))

(defn- clear-ink? [before after before-obstacle after-obstacle]
  (let [touches? (fn [marks regions]
                   (some (fn [mark] (some #(drawing/ink-contact? mark %) regions)) marks))]
    (or (not (touches? after after-obstacle)) (touches? before before-obstacle))))

(defn- geometry-clearance [document atoms bonds caption-ids]
  (let [following (into (cleanup-followers document atoms) caption-ids)
        stationary (chemical-ink document (remove atoms (keys (:nodes document)))
                                 (remove bonds (keys (:bonds document))))
        obstacles (into (vec (vals stationary))
                        (keep (fn [[id object]]
                                (when-not (or (following id) (m/background-artwork? document id))
                                  (not-empty (if (= :arrow (:kind object))
                                               (drawing/arrow-paint-regions document object)
                                               (drawing/object-ink-regions document id))))))
                        (:objects document))
        captions (into #{} (comp (remove #(m/background-artwork? document %)) (map #(vector :objects %))) caption-ids)
        ink (fn [drawing]
              (into (chemical-ink drawing atoms bonds)
                    (map (fn [[_ id :as item]] [item (drawing/object-ink-regions drawing id)])) captions))
        before (ink document)]
    (fn [candidate]
      (let [after (ink candidate)]
        ;; Keep existing contacts. Treat the strips of an arrow or graphic as one object.
        (and (every? (fn [[item marks]]
                       (every? #(clear-ink? (before item) marks % %) obstacles))
                     after)
             (every? (fn [caption]
                       (every? (fn [[other marks]]
                                 (or (= other caption)
                                     (clear-ink? (before caption) (after caption) (before other) marks)))
                               after))
                     captions))))))

(defn- fit-edited-geometry [before candidate & [{:keys [reclip-anchors?]}]]
  (try
    (let [moved (m/reposition-anchored-arrows before candidate)
          fitted (if reclip-anchors?
                   (mechanism-arrows/refit-transformed-anchors before moved {:require-clearance? true})
                   moved)
          {:keys [document blocked? separator-blocked? separator-artwork]}
          (reaction-geometry/reflow-edited-participants before fitted)]
      (when-not (or blocked? separator-blocked? (seq separator-artwork))
        (mechanism-arrows/check-arrow-clearance before document)
        document))
    (catch cljs.core.ExceptionInfo error
      (when-not (= :mechanism-clearance (:feature (ex-data error))) (throw error)))))

(defn- merge-cleaned-geometry [document candidate]
  (-> document (update :nodes merge (:nodes candidate)) (update :bonds merge (:bonds candidate))))

(defn- cleanup-placement [document atoms bonds & [options]]
  (let [anchors (into {} (keep (fn [[id caption]]
                                (let [anchor (get-in caption [:mol-data :anchor])]
                                  (when (atoms anchor) [id anchor]))))
                      (:objects document))
        clear? (geometry-clearance document atoms bonds (keys anchors))]
    (fn [candidate]
      (let [candidate (reduce-kv (fn [drawing id anchor]
                                   (let [path [:nodes anchor :pos]
                                         offset (v/displacement (get-in document path) (get-in drawing path))]
                                     (if (= [0 0] offset) drawing
                                       (update-in drawing [:objects id :pos] v/translate offset))))
                                 (merge-cleaned-geometry document candidate) anchors)]
        (when (clear? candidate) (fit-edited-geometry document candidate options))))))

(defn- verified-chair [layouts items expected]
  (let [verify (fn [{:keys [document] :as candidate}]
                 (-> (tetrahedral-table document items)
                     (.then #(when (= expected (normalized-stereo-table (:table %))) candidate))
                     (.catch (constantly nil))))]
    (-> (js/Promise.all (into-array (map verify layouts)))
        (.then #(some identity (array-seq %))))))

(defn chair-conformers [document id include-opposite?]
  (let [site (chairs/site document id)]
    (when-not site
      (throw (ex-info "Choose a saturated six-membered ring with separate substituents" {:bond id})))
    (let [ring (:ring site)
          atoms (m/component document (first ring))
          items (m/molecular-items document atoms)
          bonds (into #{} (keep (fn [[kind id]] (when (= :bonds kind) id))) items)
          clear? (geometry-clearance document atoms bonds #{})
          place #(when (clear? %) (fit-edited-geometry document % {:reclip-anchors? true}))]
      (-> (tetrahedral-table document items true)
          (.then (fn [{:keys [table] :as baseline}]
                   (let [stereo (ring-stereo baseline ring)
                         candidates (chairs/candidates document site stereo place)
                         expected (normalized-stereo-table table)]
                     (when (empty? candidates)
                       (throw (ex-info "No chair fits without new overlaps. Make more space around the ring." {:bond id})))
                     (-> (verified-chair candidates items expected)
                         (.then (fn [preferred]
                                  (when-not preferred
                                    (throw (ex-info "No chair layout retained the assigned stereochemistry" {:bond id})))
                                  (let [result [(:document preferred)]]
                                    (if include-opposite?
                                      (-> (verified-chair (chairs/candidates document site stereo place preferred) items expected)
                                          (.then #(cond-> result % (conj (:document %)))))
                                      result))))))))))))

(defn draw-as-chair [document id & [conformation]]
  (let [opposite? (= conformation :opposite)]
    (-> (chair-conformers document id opposite?)
        (.then (fn [conformers]
                 (or (get conformers (if opposite? 1 0))
                     (throw (ex-info "The opposite chair does not fit while retaining stereochemistry" {:bond id}))))))))

(defn- clear-cleanup-placement [document cleaned]
  (let [fit (cleanup-placement document (set (keys (:nodes cleaned))) (set (keys (:bonds cleaned))))]
    (or (fit cleaned)
        (let [center (centroid (map :pos (vals (:nodes cleaned))))]
          (some #(fit (arrange/rotate cleaned #{} % center))
                [-30 30 -60 60 -90 90 -120 120 -150 150 180])))))

(defn- place-cleaned-branch [document positions {:keys [fixed moving atoms]}]
  (let [old #(get-in document [:nodes % :pos])
        root (old moving)
        direction #(v/angle (v/displacement (% fixed) (% moving)))
        angle (- (direction old) (direction positions))
        mobile (disj atoms moving)
        position (fn [id]
                   (if (mobile id)
                     (v/translate root (v/rotate-degrees (v/displacement (positions moving) (positions id)) angle))
                     (old id)))
        placed (place-cleaned-atoms document mobile position)
        labels (drawing/reflow-imported-labels document placed atoms)]
    (reduce drawing/space-abbreviation labels mobile)))

(defn branch-cleanups [document id]
  (let [sides (arrange/branch-cleanup-sides document id)]
    (when-not (seq sides) (throw (ex-info "Choose a single bond attaching a branch outside a ring" {})))
    (let [items (m/molecular-items document (m/component document (:fixed (first sides))))
          original (m/selected-document document items)]
      (-> (cleanup-template original)
          (.then (fn [{:keys [positions graph identity stereo]}]
                   (let [preview (fn [{:keys [atoms] :as side}]
                                   (let [bonds (into #{} (keep (fn [[id bond]] (when (every? atoms (:nodes bond)) id)))
                                                     (:bonds original))
                                         fit (cleanup-placement document atoms bonds {:reclip-anchors? true})]
                                     (-> (js/Promise.resolve nil)
                                         (.then (fn [_]
                                                  (verified-cleanup (place-cleaned-branch original positions side)
                                                                    identity graph stereo bonds)))
                                         (.then (fn [candidate]
                                                  (if-let [placed (fit candidate)]
                                                    (if (= document placed)
                                                      (assoc side :unchanged? true :error "This branch is already clean")
                                                      (assoc side :preview placed))
                                                    (assoc side :error "The cleaned branch would overlap nearby artwork"))))
                                         (.catch #(assoc side :error (.-message %))))))]
                     (js/Promise.all (into-array (map preview sides))))))
          (.then vec)))))

(defn cleanup-result
  "Clean complete molecules independently and report any that could not be placed or checked."
  [document selection]
  (let [selected (m/selection-nodes document (m/expand-selection document selection))
        targets (filter #(or (empty? selection) (some selected %)) (m/components document))]
    (when-not (seq targets) (throw (ex-info "Select or draw a molecular structure first" {})))
    (-> (js/Promise.all
         (into-array
          (for [ids (sort-by #(apply min %) targets) :when (> (count ids) 1)
                :let [part (m/selected-document document (m/molecular-items document ids))]]
            (-> (js/Promise.resolve nil)
                (.then #(cleaned-component part))
                (.then #(when (not= part %) {:part %}))
                (.catch (fn [error] {:error (.-message error) :atoms (vec (sort ids))}))))))
        (.then (fn [results]
                 (reduce (fn [{:keys [document] :as result} {:keys [part error] :as entry}]
                           (cond
                             error (update result :skipped conj entry)
                             part (if-let [placed (clear-cleanup-placement document part)]
                                    (if (= document placed) result
                                      (assoc (update result :cleaned inc) :document placed))
                                    (update result :skipped conj {:atoms (vec (sort (keys (:nodes part))))
                                                                  :error "Cleaned geometry would overlap nearby artwork"}))
                             :else result))
                         {:document document :cleaned 0 :skipped []} (array-seq results)))))))

(defn clean-up
  "Apply cleanup atomically. Use cleanup-result to report separately on unchecked components."
  ([document] (clean-up document #{}))
  ([before selection]
   (-> (cleanup-result before selection)
       (.then (fn [{:keys [document skipped]}]
                (when-let [{:keys [error] :as details} (first skipped)]
                  (throw (ex-info error details)))
                (reaction-geometry/follow-edited-participants before document))))))

(defn combine-records [documents]
  (if (= 1 (count documents))
    (first documents)
    ;; A batch containing generated structures uses their receiving drawing's
    ;; style. Copies of styled sources keep their own artwork through both placements.
    (let [style (some #(when (m/import-style-mode %) (:style %)) documents)
          canvas (cond-> m/blank style (assoc :style style))
          reactions? (some (comp seq :schemes) documents)
          painted-bounds? (some #(or (seq (drawing/embedded-artwork-items %))
                                     (some :mol-data (vals (:objects %)))) documents)
          [combined] (reduce (fn [[canvas cursor] document]
                               (let [positions (map :pos (vals (:nodes document)))
                                     [left top right bottom] (if (or reactions? painted-bounds?)
                                                              (drawing/bounds document)
                                                              [(reduce min 0 (map first positions)) (reduce min 0 (map second positions))
                                                               (reduce max 0 (map first positions)) nil])
                                     [offset span] (if reactions? [[(- left) (- cursor top)] (- bottom top)]
                                                       [[(- cursor left) (- top)] (- right left)])
                                     [canvas _] (m/append-document canvas document offset nil {:keep-drawing-style? (some? style)})]
                                 [canvas (+ cursor span (* 2 (get-in canvas [:style :bond-length])))]))
                             [canvas 0] documents)]
      (cond-> (m/with-import-notices combined (mapcat m/import-notices documents)) style
        (m/with-import-style-mode (if (every? #(= :generated (m/import-style-mode %)) documents) :generated :combined))))))

(defn sdf-record-parts [document]
  (let [records (filterv #(map? (:properties %)) (m/drawing-records document))
        parts (m/coalesce-components (m/components document)
                                     (concat (map :nodes records) (m/correlated-stereo-groups document)
                                             (map (partial sgroups/member-atoms document) (:mol-sgroups document))))]
    (mapv (fn [ids] [ids (filterv #(some ids (:nodes %)) records)])
          (sort-by #(apply min %) parts))))

(defn sdf-documents [document]
  (mapv (fn [[ids records]]
          (let [record (or (first records)
                           (some #(when (set/subset? ids (:nodes %)) %) (m/drawing-records document)))
                title (or (:name record) (when-not (map? (:properties document)) (:name document)) "molsketch")
                graph-scale (molfile/scale-factor document)
                record-scale (or (when (<= (count records) 1) (:mol-scale record)) graph-scale)
                coordinate-ratio (/ graph-scale record-scale)]
            (cond-> (-> (m/selected-document document (into #{} (map #(vector :nodes %)) ids))
                        (assoc :objects {} :mol-chiral (m/component-chiral-flag document ids) :mol-scale record-scale
                               :name title
                               :properties (apply merge (map :properties (rseq records)))))
              (seq (:mol-sgroups document))
              (assoc :mol-sgroups (into [] (comp (filter #(set/subset? (sgroups/member-atoms document %) ids))
                                                (map #(sgroups/rescale-coordinates % coordinate-ratio)))
                                         (:mol-sgroups document))))))
        (sdf-record-parts document)))

(defn mol-label-supported? [document id]
  (and (sgroups/display-label? (get-in document [:nodes id :label]))
       (every? (comp m/plain-single-bond? val) (abbreviations/external-bonds document id))
       ;; CTfile writes explicit hydrogen counts as valence. These fields
       ;; stay on the expanded graph when the group cannot be condensed.
       (not-any? #(some % [:hydrogen-count :mass-difference :valence :mol-parity :atom-map])
                 (vals (get-in document [:nodes id :abbreviation :nodes])))))

(defn original-mol? [document]
  (= (mol-display-geometry document) (get-in document [:mol-source :display-baseline])))

(defn- untouched-mol-with-unsupported-groups [document]
  (when (and (original-mol? document) (some #(= :mol-sgroups (:feature %)) (:warnings document)))
    (get-in document [:mol-source :text])))

(defn mol-warnings [document format & [explicit-stereo?]]
  (let [ids (abbreviations/expandable-ids document (m/all-items document))
        joined (when (= :sdf format) (filter #(> (count %) 1) (map second (sdf-record-parts document))))]
    (cond-> (vec (m/native-aromatic-warnings document))
      (and (= :mol format) (sdf-data/data-present? document))
      (conj "MOL omits SDF data fields and per-record titles. Save SDF or editable SVG to retain them.")
      (some :atom-number (abbreviations/chemical-nodes document))
      (conj "MOL/SDF omit drawing atom numbers. CDX, CDXML and editable SVG retain them.")
      (seq (cip/marked-items document))
      (conj "MOL/SDF retain stereochemistry without its displayed descriptors. CDX, CDXML and editable SVG retain the labels.")
      (some #(#{:hollow :hollow-end} (:display %)) (abbreviations/chemical-bonds document))
      (conj "MOL/SDF retain hollow wedge stereochemistry using a solid wedge. CDX, CDXML, and editable SVG retain its hollow appearance.")
      (some #(= :ring-or-chain (:topology %)) (abbreviations/chemical-bonds document))
      (conj "MOL/SDF store Ring or chain as unrestricted. CDX, CDXML and editable SVG retain the explicit query.")
      (some #(and (:query-order %) (not= :solid (:display % :solid))) (abbreviations/chemical-bonds document))
      (conj "MOL/SDF retain query orders and use a solid stroke for those bonds.")
      (some #(= :unmapped (:reaction-center %)) (abbreviations/chemical-bonds document))
      (conj "CTfiles store an Unmapped reacting centre as unmarked. CDX, CDXML and editable SVG retain the distinction.")
      (some :reaction-center-hidden? (abbreviations/chemical-bonds document))
      (conj "CTfiles retain reacting-centre types without the drawing's visibility settings.")
      (some #(not (mol-label-supported? document %)) ids)
      (conj "Some abbreviations were exported as expanded atoms and bonds. Their labels or attachment bonds could not be retained.")
      (and (some #(= :mol-sgroup-display (:kind %)) (:warnings document))
           (or (= :sdf format) (not (original-mol? document))))
      (conj "Rewriting the connection table replaces the original abbreviation bond vectors.")
      (some :shape-changed? (mol-repeats/export-groups document))
      (conj "MOL/SDF use square brackets for curly or mixed bracket styles. The repeat membership and crossing bonds are retained.")
      (some #(or (:bracket-charge %) (:transition-state? %)) (vals (:objects document)))
      (conj "MOL/SDF omit overall bracket charges and transition-state marks. CDX, CDXML and editable SVG retain them.")
      (seq joined)
      (conj "Joined SDF records use the first imported title and any conflicting property values. Other fields are retained.")
      (and (not explicit-stereo?) (some #(> (count (set (map :mol-chiral %))) 1) joined))
      (conj "Joined SDF records had different chiral flags. Their combined record uses the cleared flag.")
      explicit-stereo?
      (conj "V3000 stereo groups preserve the legacy chiral flags of the combined source records."))))

(defn- mol-data-groups [document]
  (let [scale (molfile/scale-factor document)]
    (into []
          (keep (fn [[_ {:keys [mol-data pos] :as caption}]]
                  (when-let [{:keys [field atoms bonds anchor]} mol-data]
                    (let [[x y] (if anchor (v/displacement (get-in document [:nodes anchor :pos]) pos) pos)
                          lines (str/split (captions/text (captions/runs caption)) #"\n" -1)]
                      (when-not (and (or (seq atoms) (seq bonds)) (every? (:nodes document) atoms)
                                     (every? (:bonds document) bonds))
                        (throw (ex-info "Expand the atoms or bonds associated with the MOL data label before saving the connection table" {})))
                      (when-not (and (some (complement str/blank?) lines) (every? sgroups/data-text? lines))
                        (throw (ex-info "Enter plain text for the MOL data label" {})))
                      (cond-> {:type "DAT" :atoms atoms :data-field field :data-lines lines
                               :data-position [(/ x scale) (/ (- y) scale)]}
                        anchor (assoc :data-anchor anchor)
                        (seq bonds) (assoc :bonds bonds))))))
          (sort-by key (:objects document)))))

(defn- mol-substituents [document]
  (reduce (fn [[graph groups] [id node]]
            (if-let [label (atoms/substituent-name (:element-list node))]
              (if (<= (count (m/neighbours document id)) 1)
                [(update-in graph [:nodes id] assoc :label nil :element-list (atoms/element-list [] ["A"] false))
                 (conj groups {:type "SUP" :label label :atoms #{id} :generic-substituent? true})]
                (throw (ex-info "A V3000 generic substituent requires a terminal attachment" {:atom id})))
              [graph groups])) [document []] (sort-by key (:nodes document))))

(defn mol-graph [document]
  (let [[record & other] (m/drawing-records document)
        document (cond-> document
                   (and (empty? other) (:mol-scale record) (= (:nodes record) (set (keys (:nodes document)))))
                   (assoc :mol-scale (:mol-scale record)))
        ids (abbreviations/expandable-ids document (m/all-items document))
        supported (set (filter #(mol-label-supported? document %) ids))
        [expanded groups] (reduce (fn [[doc groups] id]
                                    (let [label (get-in doc [:nodes id :label])
                                          vectors (when (supported id) (abbreviation-vectors document id))
                                          [doc members] (abbreviations/expand-with-members doc id)]
                                      [doc (cond-> groups
                                             (supported id) (conj (cond-> {:atoms members :label (str/trim label)}
                                                                    (seq vectors) (assoc :vectors vectors))))]))
                                  [document []] ids)
        repeats (mol-repeats/export-groups expanded)
        _ (when-not (mol-repeats/represented? expanded repeats)
            (throw (ex-info "MOL/SDF cannot retain this bracketed chemistry. Check the repeat's brackets and crossing bonds, or use the drawing format." {})))
        expanded (update expanded :warnings #(filterv (fn [warning] (not= :bracketed-group (:feature warning))) %))
        graph (check-expanded-graph expanded :ctfile)
        [graph substituents] (mol-substituents graph)
        groups (into (mapv #(assoc % :bonds (sgroups/crossing-bonds graph (:atoms %))) (into groups substituents))
                     (concat repeats (mol-data-groups graph)))]
    (cond-> graph
      (seq groups) (assoc :mol-sgroups groups))))

(defn write-mol [document]
  (or (untouched-mol-with-unsupported-groups document)
      (let [graph (mol-graph document)]
        (if (original-mol? document)
          (get-in document [:mol-source :text])
          (molfile/write graph)))))

(defn write-sdf [document]
  (molfile/write-sdf (sdf-documents (mol-graph document))))

(defn legacy-record? [graph {:keys [mol-version mol-chiral properties nodes]}]
  (and (#{0 1} mol-chiral)
       (or (= :v2000 mol-version)
           ;; SDF records in older editable drawings predate source-version metadata.
           (and (nil? mol-version) (map? properties)
                (not-any? #(get-in graph [:nodes % :stereo-group]) nodes)))))

(defn- molecule-tetrahedra [ids molecule]
  (let [states (molecule-atoms molecule)]
    (when-not (= (count ids) (count states))
      (throw (ex-info "Could not match CTfile stereochemistry to the drawing atoms" {})))
    (into #{} (keep (fn [[id atom]] (when (#{"cw" "ccw"} (:stereo atom)) id))) (map vector ids states))))

(defn assigned-tetrahedra [graph]
  ;; Force connection-table order to match the sorted drawing IDs.
  (with-graph-molecule (dissoc graph :mol-source)
    (partial molecule-tetrahedra (sort (keys (:nodes graph))))))

(defn- resolve-isotopes [graph use-molecule resolved]
  (let [relative (filter (fn [[_ node]] (and (:mass-difference node) (nil? (:isotope node)))) (:nodes graph))
        signature #(select-keys % [:elem :mass-difference])
        types (vec (distinct (map (comp signature val) relative)))]
    (if (empty? types) (resolved graph)
      (let [probe (assoc m/blank :nodes
                         (into {} (map-indexed (fn [i node] [(inc i) (assoc node :pos [0 0])]) types)))]
        ;; V3000 needs absolute isotope numbers. Interpret the legacy fields
        ;; in a small V2000 table even when the combined structure exceeds its limits.
        (use-molecule (molfile/write-v2000 probe)
          (fn [molecule]
            (let [masses (zipmap types (map :isotope (molecule-atoms molecule)))]
              (reduce (fn [result [id node]]
                        (if-let [mass (masses (signature node))]
                          (assoc-in result [:nodes id :isotope] mass)
                          (throw (ex-info "Could not interpret a V2000 relative isotope mass" {:atom id}))))
                      graph relative))))))))

(defn resolve-relative-isotopes [graph]
  (resolve-isotopes graph with-molecule #(js/Promise.resolve %)))

(defn property-components [document selection]
  (let [seeds (m/selection-nodes document selection)
        components (m/components document)]
    (if (seq selection) (filterv #(some seeds %) components) components)))

(defn- check-placeholder? [graph [id {:keys [element-list] :as node}]]
  (when (and (or (abbreviations/r-group? node)
                 (and (seq (:elements element-list)) (not (:exclude? element-list))
                      (empty? (:generic-names element-list))))
             (every? #(zero? (or (node %) 0)) [:charge :radical :hydrogen-count])
             (not-any? node [:isotope :valence :mass-difference :mol-parity :mol-alias :attachment-point
                             :stereo-group :tetrahedral-order :ring-bond-count :substitution-count
                             :hydrogen-query :unsaturation]))
    (let [[bond & others] (m/incident-bonds graph id)
          peer (get-in graph [:nodes (first (disj (:nodes bond) id))])]
      (and peer (empty? others) (m/plain-single-bond? bond) (nil? (:topology bond))
           (atoms/element-set (:elem peer :C)) (atoms/simple-label? peer)))))

(defn- check-component [toolkit document ids]
  (let [items (m/molecular-items document ids)
        display-sites (volatile! nil)]
    (letfn [(sites [atoms]
              (into #{} (comp (map #(get @display-sites % %)) (filter ids) (map #(vector :nodes %))) atoms))
            (finding [error skipped?]
              (let [{:keys [kind atoms atom]} (ex-data error)
                    affected (sites (cond-> (vec atoms) atom (conj atom)))]
                {:kind kind :message (.-message error) :items (if (seq affected) affected items) :skipped? skipped?}))]
      (try
        (let [expanded (expanded-chemical-graph (m/selected-document document items))
              _ (vreset! display-sites (::display-atom (meta expanded)))
              placeholders (into [] (comp (filter (partial check-placeholder? expanded)) (map key)) (:nodes expanded))
              ;; Retain the real single bond so its valence contribution still
              ;; counts. This probe never becomes part of the editable drawing.
              probe (reduce (fn [graph id]
                              (update-in graph [:nodes id] #(assoc (select-keys % [:pos]) :elem :*)))
                            expanded placeholders)
              graph (check-expanded-graph probe :check)]
          (try
            (if (seq placeholders)
              (do (use-graph-molecule toolkit (dissoc graph :mol-source) (constantly nil))
                  (let [n (count placeholders)]
                    {:kind :unspecified-attachment :partial? true :items (sites placeholders)
                     :message (str "Known atom valences checked. " n
                                   (if (= n 1) " terminal position remains unspecified."
                                       " terminal positions remain unspecified."))}))
              (use-graph-molecule toolkit graph #(check-ordered-stereo graph %)))
            (catch :default error (finding error false))))
        (catch :default error (finding error true))))))

(defn check-structures
  "Check each complete molecule touched by the selection, or all molecules with no selection."
  [document selection]
  (let [components (property-components document selection)]
    (-> (ready!)
        (.then (fn [toolkit]
                 (let [findings (into [] (keep #(check-component toolkit document %)) components)]
                   {:count (count components)
                    :findings (vec (sort-by #(cond (:skipped? %) 2 (:partial? %) 1 :else 0) findings))}))))))

(defn- properties-graph [document selection]
  (let [components (property-components document selection)
        ids (into #{} cat components)]
    (when (empty? ids) (throw (ex-info "Select or draw a molecular structure first" {})))
    (let [part (m/selected-document document (m/molecular-items document ids))]
      (when (some :bracket-members (vals (:objects part)))
        (throw (ex-info "A structural repeat unit does not specify a single molecular formula" {})))
      [(checked-graph part :properties) (count components)])))

(defn molecular-properties
  "Measure the complete molecules touched by selection, or the full drawing with no selection."
  [document selection]
  (let [[graph components] (properties-graph document selection)]
    (-> (resolve-relative-isotopes graph)
        (.then (fn [graph] (with-graph-molecule graph #(measured-molecule % components)))))))

(defn measure-properties [toolkit document selection]
  (let [[graph components] (properties-graph document selection)
        use-molecule (partial rdkit/use-molecule toolkit)]
    (use-graph-molecule toolkit (resolve-isotopes graph use-molecule identity)
                        #(measured-molecule % components))))

(defn explicit-legacy-groups [graph records assigned]
  (let [existing (m/stereo-group-keys graph)
        fresh (remove #(existing [:and %]) (iterate inc 1))
        assignments
        (first (reduce (fn [[groups available] {:keys [nodes mol-chiral]}]
                         (let [ids (set/intersection nodes assigned)
                               number (first available)
                               group (if (= mol-chiral 1) [:absolute] [:and number])
                               groups (reduce (fn [result id]
                                                (when-let [other (result id)]
                                                  (when (not= other group)
                                                    (throw (ex-info "Overlapping legacy stereo records need an explicit group for their shared centre"
                                                                    {:atom id}))))
                                                (assoc result id group)) groups ids)]
                           [groups (if (and (seq ids) (= mol-chiral 0)) (rest available) available)]))
                       [{} fresh] records))]
    (if (seq assignments)
      (let [graph (reduce-kv #(assoc-in %1 [:nodes %2 :stereo-group] %3) graph assignments)]
        (assoc graph :mol-chiral (if (every? #{[:absolute]} (keys (m/stereo-groups graph))) 1 0)))
      graph)))

(defn retain-legacy-stereo [graph format]
  (let [records (vec (m/drawing-records graph))
        legacy (filterv #(legacy-record? graph %) records)
        one-scope? (and (= 1 (count records)) (= (set (keys (:nodes graph))) (:nodes (first records))))
        marked (into #{} (keep m/wedged-atom) (vals (:bonds graph)))
        to-check? (fn [id]
                    (let [node (get-in graph [:nodes id])]
                      (and (nil? (:stereo-group node)) (or (marked id) (#{1 2} (:mol-parity node))))))
        candidates (filter #(some to-check? (:nodes %)) legacy)
        ;; SMILES has no counts line. A single mixture also needs a group.
        promote? (if (= format :smiles)
                   (some #(= 0 (:mol-chiral %)) candidates)
                   (and (seq candidates) (not one-scope?)))]
    (if promote?
      (-> (resolve-relative-isotopes graph)
          (.then (fn [resolved]
                   (-> (assigned-tetrahedra resolved)
                       (.then (fn [assigned]
                                (let [unassigned (into #{} (remove #(get-in graph [:nodes % :stereo-group])) assigned)
                                      explicit (explicit-legacy-groups resolved legacy unassigned)]
                                  (if (= explicit resolved) graph explicit))))))))
      (js/Promise.resolve graph))))

(defn export-smiles [document]
  (-> (retain-legacy-stereo (require-chemical-graph document) :smiles)
      (.then write-graph-smiles)))

(defn- smiles-output-order [^js molecule ids]
  (let [order (when (.has_prop molecule "_smilesAtomOutputOrder")
                (vec (js/JSON.parse (.get_prop molecule "_smilesAtomOutputOrder"))))]
    (when-not (and (= (count order) (count ids)) (= (set order) (set (range (count ids)))))
      (throw (ex-info "Could not match SMILES output to the drawing atoms" {})))
    (mapv ids order)))

(defn- stereo-in-smiles-order [molecule ids order groups original]
  (when-not (every? (molecule-tetrahedra ids molecule) (mapcat val groups))
    (throw (ex-info "Some enhanced stereo groups no longer have assigned stereochemistry" {})))
  (let [positions (zipmap order (range))]
    (mapv (fn [[group members]]
            {:group group :indices (mapv positions members) :inferred? (not (original group))}) groups)))

(defn- expand-reaction-fragments [document owners]
  (reduce (fn [[graph owners] id]
            (let [[expanded atoms] (expand-chemical-site graph id)]
              [expanded (into owners (map #(vector % (owners id))) atoms)]))
          [document owners]
          (abbreviations/expandable-ids document (m/all-items document))))

(defn- reaction-fragments [graph owners]
  (mapv (fn [atoms]
          (let [members (set (map owners atoms))]
            (when (or (not= 1 (count members)) (members nil))
              (throw (ex-info "A connected molecule belongs to more than one reaction participant" {})))
            {:atoms atoms :participant (first members)}))
        (m/components graph)))

(defn- groups-in-fragment-order [fragments order]
  (let [by-atom (into {} (for [fragment fragments id (:atoms fragment)] [id fragment]))
        ordered (distinct (map by-atom order))]
    (->> ordered
         (map-indexed (fn [i fragment] [(:participant fragment) i]))
         (reduce (fn [groups [owner i]] (update groups owner (fnil conj []) i)) {})
         vals (filter next) (sort-by first) vec)))

(defn export-indexed-smiles
  "Write a reaction role and index any annotations against the emitted SMILES."
  [document owners]
  (let [[expanded owners] (expand-reaction-fragments document owners)
        graph (check-expanded-graph expanded :chemical)
        original (m/stereo-group-keys graph)
        fragments (reaction-fragments graph owners)
        grouped? (> (count fragments) (count (set (map :participant fragments))))]
    (-> (retain-legacy-stereo graph :smiles)
        (.then (fn [graph]
                 (let [stereo (m/stereo-groups graph)
                       annotated? (or (seq stereo) grouped?)
                       ids (vec (sort (keys (:nodes graph))))]
                   (with-chemical-graph (cond-> graph annotated? (dissoc :mol-source))
                     (fn [molecule]
                       (let [text (smiles-of molecule)
                             order (when annotated? (smiles-output-order molecule ids))]
                         (cond-> {:text text :atom-count (count ids) :fragment-count (count fragments)}
                           (seq stereo) (assoc :groups (stereo-in-smiles-order molecule ids order stereo original))
                           grouped? (assoc :fragment-groups (groups-in-fragment-order fragments order))))))))))))

(defn- preserve-absolute-ctfile-stereo [graph]
  (if (and (not= 1 (:mol-chiral graph))
           (empty? (m/stereo-groups graph))
           (not-any? #(legacy-record? graph %) (m/drawing-records graph))
           (or (some m/wedged-atom (vals (:bonds graph)))
               (some :tetrahedral-order (vals (:nodes graph)))
               (some #(#{1 2} (:mol-parity %)) (vals (:nodes graph)))))
    ;; Drawn tetrahedral assignments are absolute unless the source declares a legacy scope.
    (-> (assigned-tetrahedra graph)
        (.then #(if (seq %) (assoc graph :mol-chiral 1) graph)
               (constantly graph)))
    (js/Promise.resolve graph)))

(defn- prepare-ctfile-graphs [graphs]
  (-> (js/Promise.all (into-array (map preserve-absolute-ctfile-stereo graphs)))
      (.then (fn [prepared]
               (-> (js/Promise.all
                    (into-array (for [graph (array-seq prepared)
                                      :when (some :tetrahedral-order (vals (:nodes graph)))]
                                  (with-chemical-graph graph (constantly true)))))
                   (.then #(vec prepared)))))))

(defn- mixed-generic-list? [node]
  (and (atoms/generic-atom-list? node) (not (atoms/ctfile-generic-atom (:element-list node)))))

(defn- expand-ctfile-queries [graph]
  (let [nodes (filter (comp mixed-generic-list? val) (:nodes graph))]
    (if (seq nodes)
      (-> (ready!)
          (.then (fn [toolkit]
                   (let [classes (generic-atom-classes toolkit)
                         expand-list (partial expand-generic-atom-list classes "CTfile export cannot encode these generic groups: ")]
                     (reduce (fn [result [id node]]
                               (assoc-in result [:nodes id :element-list] (expand-list (:element-list node))))
                             graph nodes)))))
      (js/Promise.resolve graph))))

(defn- compatible-ctfile-graph [{:keys [graph v3000?]}]
  ;; ChemDraw 18 and RDKit disagree on V3000 NOT quoting. A positive
  ;; list is readable by both and contains the same set of real elements.
  (if v3000?
    (-> (reduce-kv (fn [result id {{:keys [elements exclude?]} :element-list}]
                     (if exclude?
                       (let [members (set/difference atoms/element-set (set elements))]
                         (when (empty? members)
                           (throw (ex-info "This atom list excludes every element. Save CDX, CDXML or editable SVG to retain it."
                                           {:atom id :kind :empty-atom-list})))
                         (assoc-in result [:nodes id :element-list]
                                   (atoms/element-list (filterv members atoms/elements) false)))
                       result))
                   graph (:nodes graph))
        resolve-relative-isotopes)
    (js/Promise.resolve graph)))

(defn- v3000-records? [records]
  ;; V3000 avoids conflicting V2000 atom-list readers. Legacy aliases
  ;; can only be written in V2000.
  (or (some :requires-v3000? records)
      (and (some :atom-lists? records) (not-any? :atom-aliases? records))))

(defn- ctfile-aromatic-components [{:keys [nodes bonds] :as graph}]
  (when (some #(= 1.5 (:order %)) (vals bonds))
    (keep (fn [ids]
            (let [members (select-keys nodes ids)
                  edges (into {} (filter (fn [[_ bond]] (every? ids (:nodes bond)))) bonds)
                  aromatic (into #{} (keep (fn [[id bond]] (when (= 1.5 (:order bond)) id))) edges)]
              (when (and (seq aromatic)
                         (not-any? #(some % [:element-list :mol-alias :ring-bond-count :unsaturation
                                              :substitution-count :hydrogen-query]) (vals members))
                         (not-any? #(or (:query-order %) (:topology %)) (vals edges)))
                {:probe (assoc m/blank :nodes members :bonds edges) :aromatic aromatic})))
          (m/components graph))))

(defn- apply-ctfile-aromatic [graph {:keys [orders hydrogens]}]
  (let [updated (reduce-kv #(assoc-in %1 [:bonds %2 :order] %3) graph orders)]
    (reduce-kv #(assoc-in %1 [:nodes %2 :hydrogen-count] %3) updated hydrogens)))

(defn- ctfile-aromatic-proposal [toolkit {:keys [probe aromatic]}]
  (let [atoms (vec (cons nil (sort (keys (:nodes probe)))))
        bonds (vec (sort (keys (:bonds probe))))
        by-pair (into {} (map (fn [[id bond]] [(:nodes bond) id])) (:bonds probe))
        {:keys [orders identity] :as proposal}
        (use-graph-molecule toolkit probe
          (fn [molecule]
            (let [perceived (into #{} (map bonds) (:aromaticBonds (rdkit-representation molecule)))
                  rings (aromatic/joined-by-vertex (map #(get-in probe [:bonds % :nodes]) perceived))
                  affected (into #{} (comp (map #(map by-pair %)) (filter #(some aromatic %)) cat) rings)
                  ends (into #{} (mapcat #(get-in probe [:bonds % :nodes])) affected)
                  printed (molblock-bond-orders molecule atoms)
                  orders (into {} (map (fn [id] [id (printed (get-in probe [:bonds id :nodes]))])) affected)
                  ;; Imported CTfiles may store a total valence calculated
                  ;; with fractional orders. Preserve the H count it meant.
                  hydrogens (into {} (keep (fn [[id state]]
                                             (let [node (get-in probe [:nodes id])]
                                               (when (and (ends id) (pos? (:valence node 0))
                                                          (nil? (:hydrogen-count node)))
                                                 [id (:impHs state 0)]))))
                                  (map vector (rest atoms) (molecule-atoms molecule)))]
              {:orders orders :hydrogens hydrogens :identity (smiles-of molecule)})))]
    (when (and (every? orders aromatic) (every? #{1 2} (vals orders))
               (= identity (use-graph-molecule toolkit (apply-ctfile-aromatic probe proposal) smiles-of)))
      proposal)))

(defn- prepare-ctfile-aromatic [graph]
  (if-let [components (seq (ctfile-aromatic-components graph))]
    (-> (ready!)
        (.then (fn [toolkit]
                 (reduce (fn [result component]
                           (if-let [proposal (try (ctfile-aromatic-proposal toolkit component)
                                                  (catch :default _ nil))]
                             (update result :graph apply-ctfile-aromatic proposal)
                             (assoc result :unresolved-aromatic? true)))
                         {:graph graph} components)))
        (.catch (fn [_] {:graph graph :unresolved-aromatic? true})))
    (js/Promise.resolve {:graph graph})))

(defn- prepare-ctfile-encoding [records]
  (-> (js/Promise.all (into-array (map compatible-ctfile-graph records)))
      (.then #(prepare-ctfile-graphs (vec (array-seq %))))
      (.then #(js/Promise.all (into-array (map prepare-ctfile-aromatic %))))
      (.then (fn [prepared]
               {:graphs (mapv :graph (array-seq prepared))
                :warnings (cond-> []
                            (some :unresolved-aromatic? (array-seq prepared))
                            (conj "Kept aromatic bond orders where alternating bonds could not be verified. Some readers may flag those rings.")
                            (some :lists-expanded? records)
                            (conj "Generic atom queries were saved as equivalent element lists. Use CDX, CDXML or editable SVG to keep the class names.")
                            (some (every-pred :v3000? :exclusions?) records)
                            (conj "Atom exclusions were saved as equivalent lists of allowed elements. Use CDX, CDXML or editable SVG to keep NOT labels.")
                            (some #(and (:atom-lists? %) (not (:v3000? %))) records)
                            (conj "Saved V2000 to retain atom aliases. ChemDraw 18 may display its atom lists as L. Editable SVG retains both."))}))))

(defn- encode-ctfile [records format base-warnings]
  (let [records (mapv #(assoc % :v3000? (v3000-records? [%])) records)]
    (-> (prepare-ctfile-encoding records)
        (.then (fn [{:keys [graphs warnings]}]
                 (let [mols (map (fn [{:keys [v3000?]} graph]
                                   ((if v3000? molfile/write-v3000 molfile/write) graph))
                                 records graphs)]
                   {:text (if (= format :sdf) (apply str (map molfile/sdf-record graphs mols)) (first mols))
                    :warnings (into base-warnings warnings)}))))))

(defn- prepare-ctfile-record [format graph]
  (-> (expand-ctfile-queries graph)
      (.then (fn [expanded]
               (-> (retain-legacy-stereo expanded format)
                   (.then (fn [retained]
                            (let [lists-expanded? (not= expanded graph)
                                  nodes (vals (:nodes retained))]
                              {:graph retained
                               :requires-v3000? (or lists-expanded? (molfile/v3000-required? retained))
                               :atom-lists? (some (comp seq :elements :element-list) nodes)
                               :atom-aliases? (some :mol-alias nodes)
                               :lists-expanded? lists-expanded?
                               :exclusions? (some #(and (not (atoms/generic-atom-list? %))
                                                        (get-in % [:element-list :exclude?])) (vals (:nodes graph)))
                               :stereo-promoted? (not= retained expanded)}))))))))

(defn- prepare-ctfile-records [format graphs]
  (-> (js/Promise.all (into-array (map (partial prepare-ctfile-record format) graphs)))
      (.then #(vec (array-seq %)))))

(defn prepare-rxn-ctfiles
  "Prepare participant tables for the single version shared by an RXN file."
  [graphs force-v3000?]
  (-> (prepare-ctfile-records :rxn graphs)
      (.then (fn [records]
               (let [v3000? (or force-v3000? (v3000-records? records))]
                 (-> (prepare-ctfile-encoding (mapv #(assoc % :v3000? v3000?) records))
                     (.then #(assoc % :v3000? v3000?))))))))

(defn export-ctfile [document format]
  (if-let [text (when (= :mol format) (untouched-mol-with-unsupported-groups document))]
    (js/Promise.resolve {:text text :warnings ["Saved the original MOL, including its unsupported Sgroup annotations."]})
    (let [graph (mol-graph document)
          graphs (if (= format :sdf) (sdf-documents graph) [graph])]
      (-> (prepare-ctfile-records format graphs)
          (.then (fn [records]
                   (let [promoted? (some :stereo-promoted? records)
                         warnings (mol-warnings document format promoted?)]
                     (if-let [original (when (and (= format :mol) (not promoted?))
                                         (if (original-mol? document)
                                           (get-in document [:mol-source :text])
                                           (molfile/original-text (:graph (first records)))))]
                       {:text original :warnings warnings}
                       (encode-ctfile records format warnings)))))))))
