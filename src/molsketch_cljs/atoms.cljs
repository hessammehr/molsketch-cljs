(ns molsketch-cljs.atoms
  "Atom definitions and edits shared by the editor and interchange codecs."
  (:require [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.generic-substituents :as generic-substituents]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.typography :as typography]))

(def elements
  [nil :H :He :Li :Be :B :C :N :O :F :Ne :Na :Mg :Al :Si :P :S :Cl :Ar :K :Ca
   :Sc :Ti :V :Cr :Mn :Fe :Co :Ni :Cu :Zn :Ga :Ge :As :Se :Br :Kr :Rb :Sr :Y :Zr
   :Nb :Mo :Tc :Ru :Rh :Pd :Ag :Cd :In :Sn :Sb :Te :I :Xe :Cs :Ba :La :Ce :Pr :Nd
   :Pm :Sm :Eu :Gd :Tb :Dy :Ho :Er :Tm :Yb :Lu :Hf :Ta :W :Re :Os :Ir :Pt :Au :Hg
   :Tl :Pb :Bi :Po :At :Rn :Fr :Ra :Ac :Th :Pa :U :Np :Pu :Am :Cm :Bk :Cf :Es :Fm
   :Md :No :Lr :Rf :Db :Sg :Bh :Hs :Mt :Ds :Rg :Cn :Nh :Fl :Mc :Lv :Ts :Og])
(def element-set (set (rest elements)))
(def atomic-numbers (into {} (keep-indexed #(when %2 [%2 %1]) elements)))

(defn generic-list-name? [value]
  (and (string? value) (not= value "NOT") (boolean (re-matches #"[A-Za-z][A-Za-z0-9_+*-]*" value))))

(defn element-list
  ([elements exclude?] (element-list elements [] exclude?))
  ([elements generic-names exclude?]
   (when (and (or (seq elements) (seq generic-names))
              (every? element-set elements) (every? generic-list-name? generic-names))
     (cond-> {:elements (vec (distinct elements)) :exclude? (boolean exclude?)}
       (seq generic-names) (assoc :generic-names (vec (distinct generic-names)))))))

(defn element-list-text [{:keys [elements generic-names exclude?]}]
  (str (when exclude? "NOT ") "[" (str/join "," (concat (map name elements) generic-names)) "]"))

(defn display-element-list [{:keys [generic-names exclude? nickname?] :as query}]
  (if (and (> (count (:elements query)) (/ (count element-set) 2))
           (not (or exclude? nickname? (seq generic-names))))
    ;; CTfiles often spell out nearly the entire periodic table. The canvas
    ;; and text field can show the short complement without changing the query.
    (let [excluded (remove (set (:elements query)) (rest elements))
          compact (element-list excluded true)]
      (if (and compact (< (count (element-list-text compact)) (count (element-list-text query))))
        compact query))
    query))

(defn generic-atom-list? [node]
  (boolean (seq (get-in node [:element-list :generic-names]))))

(defn- list-parts [text]
  (when-let [[_ negated symbols] (re-matches #"(?i)(NOT\s+)?\[([^\[\]]*)\]" (str/trim text))]
    [(boolean negated) (mapv str/trim (str/split symbols #"," -1))]))

(def ctfile-generic-atoms ["A" "M" "Q" "X"])
(def ^:private ctfile-generic-atom-set (set ctfile-generic-atoms))

(defn- single-generic-name [{:keys [elements generic-names exclude?]}]
  (when (and (not exclude?) (empty? elements) (= 1 (count generic-names)))
    (first generic-names)))

(defn ctfile-generic-atom [query]
  (ctfile-generic-atom-set (single-generic-name query)))

(def native-generic-names (into ctfile-generic-atom-set generic-substituents/labels))

(defn native-generic-atom [query]
  (native-generic-names (single-generic-name query)))

(defn substituent-name [query]
  (generic-substituents/labels (single-generic-name query)))

(defn- split-list-symbols [symbols]
  (let [{elements true generics false} (group-by #(contains? element-set (keyword %)) symbols)]
    [(mapv keyword elements) generics]))

(defn ctfile-atom-list [symbols exclude?]
  (let [[elements generics] (split-list-symbols symbols)]
    (when (every? ctfile-generic-atom-set generics)
      (element-list elements generics exclude?))))

(defn parse-ctfile-atom-list [text]
  (when-let [[exclude? symbols] (list-parts text)]
    (ctfile-atom-list symbols exclude?)))

(def chemical-keys [:elem :charge :isotope :radical :hydrogen-count :element-list])
(def label-cache [:label-runs :label-pos :label-box :label-anchor :label-reverse?])

(defn valid-mol-alias? [text]
  (and (string? text) (not (str/blank? text)) (not (re-find #"[\r\n\u0000]" text))
       (not (str/starts-with? text "M  END"))))

(defn mol-alias [text]
  (when (some? text)
    (when-not (valid-mol-alias? text)
      (throw (ex-info "Enter a single line of alias text" {})))
    text))

(def ^:private subscript-digits "₀₁₂₃₄₅₆₇₈₉")
(def ^:private superscript-digits "⁰¹²³⁴⁵⁶⁷⁸⁹")
(def ^:private plain-subscripts (zipmap subscript-digits "0123456789"))
(def ^:private plain-numbers
  (merge plain-subscripts (zipmap superscript-digits "0123456789") {"⁺" "+" "⁻" "-" "−" "-"}))

(defn linker-formula [text]
  (when text
    (let [label (str/escape text plain-subscripts)]
      (when-let [formula (abbreviations/linker-formula label)]
        (assoc formula :label label)))))

(def ^:private atom-formula
  (let [mass-or-charge (str "[0-9" superscript-digits "]")
        hydrogen-count (str "[0-9" subscript-digits "]")]
    (re-pattern (str "(" mass-or-charge "+)?([A-Z][a-z]?)(H(" hydrogen-count "*))?"
                     "(?:(" mass-or-charge "*)([+−⁺⁻-])(" mass-or-charge "*))?"))))

(def ^:private leading-hydrogen-formula
  (re-pattern (str "H([0-9" subscript-digits "]*)([" superscript-digits "]*)([A-Z][a-z]?)([0-9"
                   superscript-digits "+−⁺⁻-]*)")))

(defn- atom-formula-parts [text]
  (or (re-matches atom-formula text)
      (when-let [[_ count mass element charge] (re-matches leading-hydrogen-formula text)]
        (re-matches atom-formula (str mass element "H" count charge)))))

(defn integer [text low high description]
  (let [text (str/escape (str/trim (str text)) plain-numbers) value (js/Number text)]
    (when-not (and (re-matches #"[+-]?[0-9]+" text) (js/Number.isInteger value) (<= low value high))
      (throw (ex-info (str description " must be an integer from " low " to " high) {}))) value))

(defn parse-stereo-group [text]
  (case text
    "none" nil
    "abs" [:absolute]
    (if-let [[_ prefix number] (and (string? text) (re-matches #"(or|&)([0-9]+)" text))]
      [(if (= prefix "or") :or :and) (integer number 1 65535 "Group number")]
      (throw (ex-info "Enter abs, or followed by a group number, & followed by a group number, or none" {})))))

(defn- parse-body
  "Parse one atom or retain a display label.
  Recognised groups receive their graph when the label is applied."
  [text formula-parts]
  (let [text (str/trim text)
        text (if (and (str/starts-with? text "[") (str/ends-with? text "]")) (subs text 1 (dec (count text))) text)
        alias (abbreviations/canonical-label (str/escape text plain-subscripts))
        display {:elem :C :label (if (abbreviations/known-label? alias) alias text)}]
    (when (or (str/blank? text) (> (count text) 80) (re-find #"[\r\n]" text))
      (throw (ex-info "Enter one atom or a label of up to 80 characters" {})))
    (cond
      (#{"D" "T"} text) {:elem :H :isotope (if (= text "D") 2 3)}
      (= text "R") (assoc abbreviations/r-group :elem :C)
      :else
      (if-let [[_ mass element h count before sign after] (formula-parts text)]
        (if-not (element-set (keyword element)) display
          (let [magnitude (or (not-empty before) (not-empty after) "1")]
            (when (and (seq before) (seq after))
              (throw (ex-info "Write the charge as 2+ or +2" {})))
            (cond-> {:elem (keyword element)}
              mass (assoc :isotope (integer mass 1 65535 "Isotope mass"))
              h (assoc :hydrogen-count (integer (or (not-empty count) "1") 0 14 "Hydrogen count"))
              sign (assoc :charge (* (if (#{"+" "⁺"} sign) 1 -1) (integer magnitude 1 127 "Charge magnitude"))))))
        display))))

(defn- parse-text-label [text formula-parts]
  (let [text (str/trim text)
        suffix (re-find #"(?:••|[:•·])$" text)
        radical (symbols/radical-literal suffix)
        body (subs text 0 (- (count text) (count suffix)))]
    (cond-> (parse-body body formula-parts) radical (assoc :radical radical))))

(def ^:private singleton-generic-names (conj native-generic-names "R"))

(defn- parse-query-list [text]
  (when-let [[exclude? symbols] (list-parts text)]
    (let [[elements generics] (split-list-symbols symbols)]
      (when (or (empty? generics) exclude? (< 1 (count symbols))
                (singleton-generic-names (first generics)) (str/starts-with? (first generics) "@"))
        (element-list elements (map #(str/replace-first % #"^@" "") generics) exclude?)))))

(defn- editable-list-text [{:keys [elements generic-names exclude?] :as query}]
  ;; A generic name can also be a real element symbol or look like a single-atom formula.
  (element-list-text
   (assoc query :generic-names
          (map (fn [group]
                 (if (or (element-set (keyword group))
                         (and (not exclude?) (empty? elements) (= 1 (count generic-names))
                              (not (singleton-generic-names group))))
                   (str "@" group) group)) generic-names))))

(defn parse-label [text]
  (let [text (str/trim text)]
    (cond
      (generic-substituents/labels text)
      {:elem :* :label text :element-list (assoc (element-list [] [text] false) :nickname? true)}
      :else
      (if-let [query (parse-query-list text)]
        {:elem :* :element-list query}
        (if (or (re-find #"(?i)^NOT\s+\[" text)
                (and (str/starts-with? text "[") (or (str/includes? text ",") (str/starts-with? text "[@"))))
          (throw (ex-info "Enter elements as [F,Cl], or include generic groups as [F,X] or NOT [F,X]" {}))
          (parse-text-label text atom-formula-parts))))))

(defn- hydrogen-first-formula? [{:keys [label elem hydrogen-count label-runs] :or {elem :C}}]
  ;; A native label stored in reading order must agree with the atom's own hydrogen count.
  (when (and (seq label-runs) (every? :formula? label-runs))
    (when-let [[_ count element] (re-matches #"H([0-9]*)([A-Z][a-z]?)" (str/trim label))]
      (and (= elem (keyword element))
           (= hydrogen-count (js/parseInt (or (not-empty count) "1") 10))))))

(defn simple-label? [{:keys [label elem] :or {elem :C} :as node}]
  (and (not (:generic-nickname node))
       (not (:element-list node))
       (or (str/blank? label)
           (hydrogen-first-formula? node)
           (try (let [parsed (parse-text-label label (partial re-matches atom-formula))]
                  (and (nil? (:label parsed)) (= elem (:elem parsed))))
                (catch :default _ false)))))

(defn- display-label? [{:keys [label element-list generic-nickname]}]
  (and (seq label)
       (let [linker (linker-formula label)]
         (not (or element-list generic-nickname (abbreviations/known-label? label)
                  (and linker (not (:oxos linker))))))))

(defn literal-label-runs [{:keys [label label-runs] :as node}]
  (when (and (seq label-runs) (= label (captions/text label-runs))
             (not-any? node [:abbreviation :element-list :generic-nickname :mol-alias])
             (not-any? :formula? label-runs)
             (try (display-label? (parse-label label)) (catch :default _ false)))
    label-runs))

(defn- literal-label-edit? [source parsed]
  (and (literal-label-runs source) (nil? (:radical parsed)) (display-label? parsed)))

(defn editable-formula [{:keys [elem isotope hydrogen-count charge radical] :or {elem :C} :as node}]
  (let [charge (or charge 0)]
    (when (and node (element-set elem) (simple-label? node)
               (or (nil? isotope) (<= 1 isotope 65535))
               (or (nil? hydrogen-count) (<= 0 hydrogen-count 14))
               (<= -127 charge 127))
      (str isotope (name elem)
           (when (some? hydrogen-count) (str "H" (when (not= 1 hydrogen-count) hydrogen-count)))
           (when-not (zero? charge) (str (if (pos? charge) "+" "-")
                                         (when (> (abs charge) 1) (abs charge))))
           (case radical 1 ":" 2 "•" 3 "••" "")))))

(defn fields [node]
  (cond-> {:label (if-let [query (:element-list node)]
            (editable-list-text (display-element-list query))
            (if (simple-label? node) (name (:elem node :C)) (:label node)))
   :charge (str (:charge node 0)) :isotope (str (:isotope node ""))
   :radical (str (:radical node 0)) :hydrogens (str (:hydrogen-count node ""))
   :visibility (name (or (:label-visibility node) :auto))
   :show-hydrogens (not (:hide-hydrogens? node))
   :alignment (name (or (:label-alignment node) :auto))
   :atom-number (:atom-number node "") :show-atom-number (not (:atom-number-hidden? node))
   :ring-bond-count (or (some-> (:ring-bond-count node) name) "")
   :unsaturation (or (some-> (:unsaturation node) name) "")
   :substitution-count (atom-query/substitution-text (:substitution-count node))
   :hydrogen-query (str (:hydrogen-query node))
   :label-font "" :label-size "" :typeface ""}
    (:mol-alias node) (assoc :mol-alias (:mol-alias node))))

(defn label-fields [fields text & [source]]
  (let [parsed (parse-label text)
        atom (if (literal-label-edit? source parsed) source parsed)]
    (merge fields {:label text :charge (str (:charge atom 0)) :isotope (str (:isotope atom ""))
                   :radical (str (:radical atom 0)) :hydrogens (str (:hydrogen-count atom ""))})))

(def label-alignments #{:left :center :right :above :below})

(defn properties [{:keys [label charge isotope radical hydrogens visibility alignment show-hydrogens
                          atom-number show-atom-number ring-bond-count unsaturation substitution-count hydrogen-query]}
                  & [source]]
  (let [parsed (parse-label label)
        parsed (cond-> parsed (literal-label-edit? source parsed) (dissoc :elem))
        props (assoc parsed :label (:label parsed) :charge (integer charge -128 127 "Charge")
                            :radical (integer radical 0 3 "Radical type")
                            :isotope (when-not (str/blank? isotope) (integer isotope 1 65535 "Isotope mass"))
                            :hydrogen-count (when-not (str/blank? hydrogens) (integer hydrogens 0 14 "Hydrogen count"))
                            :label-visibility (keyword visibility)
                            :hide-hydrogens? (not show-hydrogens)
                            :atom-number (when-not (str/blank? atom-number) (str/trim atom-number))
                            :atom-number-hidden? (when (and (not (str/blank? atom-number)) (false? show-atom-number)) true)
                            :ring-bond-count (some-> (not-empty ring-bond-count) keyword)
                            :unsaturation (some-> (not-empty unsaturation) keyword)
                            :substitution-count (atom-query/parse-substitution substitution-count)
                            :hydrogen-query (when-not (str/blank? hydrogen-query) (integer hydrogen-query 0 4 "Query hydrogen count"))
                            :label-alignment (when-not (= alignment "auto") (keyword alignment)))]
    (when-not (and (#{:auto :show} (:label-visibility props))
                   (or (nil? (:label-alignment props)) (label-alignments (:label-alignment props))))
      (throw (ex-info "Unknown label placement" {})))
    (when (and (:ring-bond-count props) (not (atom-query/ring-bond-counts (:ring-bond-count props))))
      (throw (ex-info "Unknown ring-bond count" {})))
    (when (and (:unsaturation props) (not (atom-query/unsaturation-modes (:unsaturation props))))
      (throw (ex-info "Unknown unsaturation query" {})))
    props))

(defn number-atoms [document order start]
  (when-not (and (js/Number.isSafeInteger start) (pos? start)
                 (js/Number.isSafeInteger (+ start (max 0 (dec (count order)))))
                 (= (count order) (count (set order)))
                 (every? (:nodes document) order))
    (throw (ex-info "Use a positive whole start number and distinct atoms in the drawing" {})))
  (reduce-kv (fn [doc index id]
               (update-in doc [:nodes id] #(-> %
                                               (assoc :atom-number (str (+ start index)))
                                               (dissoc :atom-number-hidden?))))
             document order))

(defn typography-properties [{:keys [label-font label-size typeface]}]
  (let [size (when-not (str/blank? label-size)
               (let [value (js/Number label-size)]
                 (when-not (and (js/Number.isFinite value) (<= 0.05 value 3276.75))
                   (throw (ex-info "Enter a label size between 0.05 and 3276.75 pt" {})))
                 (/ (js/Math.round (* 20 value)) 20)))
        style (cond-> {} (not (str/blank? label-font)) (assoc :font label-font) size (assoc :font-size size))]
    (cond-> {} (seq style) (assoc :style style)
      (not (str/blank? typeface)) (assoc :label-face (integer typeface 0 3 "Typeface")))))

(defn set-typeface [node face inherited-font]
  (let [set-face #(bit-or (bit-and (or % 0) (bit-not 3)) face)
        family #(-> (typography/font {:font %} {}) :family)
        font (or (get-in node [:style :font]) inherited-font)
        style-run (fn [{:keys [text] :as run}]
                    (cond-> (update run :face set-face)
                      (:font run) (update :font family)
                      (symbols/radical-literal text) (update :face bit-or 1)))]
    (cond-> (-> node (update :label-face set-face) (dissoc :label-pos :label-box))
      (and font (not= font (family font))) (assoc-in [:style :font] (family font))
      (seq (:label-runs node)) (update :label-runs #(mapv style-run %)))))

(defn- replacement-properties [node properties]
  (if (and (contains? properties :elem)
           (or (not= (:elem node :C) (:elem properties))
               (and (contains? properties :label) (nil? (:label properties)) (not (simple-label? node)))))
    (merge {:label nil :charge nil :isotope nil :radical nil :hydrogen-count nil :element-list nil} properties)
    properties))

(defn update-node
  "Apply explicit property changes and invalidate only derived label data.
  Untouched imported labels retain their original runs and placement."
  [node properties & [inherited-font draft-runs]]
  (let [{:keys [style label-face]} properties
        properties (cond-> (dissoc properties :style :label-face) (contains? properties :elem) (update :elem #(or % :C)))
        properties (cond-> properties
                     (and (:mol-alias node) (not (contains? properties :mol-alias))
                          (or (contains? properties :elem) (contains? properties :label)))
                     (assoc :mol-alias nil))
        properties (replacement-properties node properties)
        changed (cond-> (into #{} (filter (fn [key]
                                          (let [before (get node key) after (get properties key)]
                                            (if (#{:charge :radical} key)
                                              (not= (or before 0) (or after 0))
                                              (not= before after)))))
                              (keys properties))
                  (and (contains? properties :isotope) (:mass-difference node)) (conj :isotope))
        chemical? (some changed chemical-keys)
        label? (some changed (concat chemical-keys [:generic-nickname :label :mol-alias :label-visibility :hide-hydrogens?]))
        abbreviation (when (changed :label) (abbreviations/group (:label properties)))
        edited-runs (when (and (changed :label) (not chemical?) (display-label? properties))
                      (when-let [runs (literal-label-runs node)]
                        (captions/change-text (or (not-empty draft-runs) runs) (:label properties))))
        rebuild-label? (and label? (empty? edited-runs))
        run (first (or (seq (remove #(pos? (bit-and 96 (:face % 0))) (:label-runs node))) (:label-runs node)))
        run-style (when run (cond-> {} (:font run) (assoc :font (:font run))
                                             (:size run) (assoc :font-size (:size run))
                                             (:color run) (assoc :color (:color run))))
        result (cond-> node
                 rebuild-label? (-> (as-> n (apply dissoc n label-cache))
                     (assoc :label-face (bit-and 31 (:face run (:label-face node 0))))
                     (update :style merge run-style))
                 (seq edited-runs) (-> (assoc :label-runs edited-runs) (dissoc :label-box))
                 (and label? (simple-label? node)) (dissoc :label)
                 (or (changed :elem) (changed :generic-nickname) (changed :element-list)
                     (and (changed :label) (not (simple-label? node)) (empty? edited-runs))) (assoc :replace-source-atom? true)
                 (or (changed :elem) (changed :label) (changed :element-list)) (dissoc :abbreviation :abbreviation-axis :generic-nickname)
                 abbreviation (assoc :abbreviation abbreviation :replace-source-atom? true)
                 (changed :label-alignment) (dissoc :label-pos :label-box :label-anchor :label-reverse?)
                 chemical? (dissoc :mass-difference)
                 (some changed (remove #{:isotope} chemical-keys)) (dissoc :valence))
        result (if (empty? changed) node
                 (reduce-kv (fn [node key value]
                              (if (or (nil? value) (and (#{:charge :radical} key) (zero? value))
                                      (and (= key :label-visibility) (= value :auto)))
                                (dissoc node key) (assoc node key value))) result properties))]
    (cond-> result
      (and (pos? (symbols/unpaired-count result)) (not= (:radical result) (:radical node))
           (not (seq (:label-runs result)))) symbols/with-radical-electrons
      (seq style) (m/restyle style)
      (some? label-face) (set-typeface label-face inherited-font))))

(defn labelled? [node]
  (or (not= :C (:elem node :C)) (= :show (:label-visibility node))
      (not (zero? (:charge node 0))) (pos? (:radical node 0))
      (some node [:label :label-runs :mol-alias :abbreviation :generic-nickname :element-list
                  :isotope :mass-difference :hydrogen-count])))

(defn clear-label [node]
  (-> (update-node node {:elem :C :label nil :label-visibility :auto :charge nil :isotope nil
                         :radical nil :hydrogen-count nil :element-list nil :generic-nickname nil})
      (as-> n (apply dissoc n label-cache))
      (dissoc :abbreviation :abbreviation-axis :chemical-symbols :valence :mass-difference :mol-alias)
      (assoc :replace-source-atom? true)))

(defn choose-element [node element]
  (if (and (= element (:elem node :C)) (not (:abbreviation node)) (not (:mol-alias node)) (simple-label? node))
    node
    (update-node node {:elem element :label nil :generic-nickname nil})))

(defn replace-abbreviation [node {:keys [label generic-nickname] :as properties} inherited-font]
  (when (and label (not generic-nickname) (not (abbreviations/known-label? label)))
    (throw (ex-info "Enter an element or a supported group such as CN, NO2, OMe, Boc or Cbz" {:label label})))
  (let [atom (-> node
                 (dissoc :abbreviation :abbreviation-axis :generic-nickname :valence :mass-difference
                         :mol-parity :tetrahedral-order :stereo-group :stereo-label :stereo-label-hidden?)
                 ;; Force a new layout even when the replacement uses the same name.
                 (assoc :label "")
                 (update-node (assoc properties :label label) inherited-font))]
    (assoc atom :replace-source-atom? true :clear-source-stereo? true)))

(defn- ordinary-hydrogens [node order]
  (let [{:keys [elem charge] :or {elem :C charge 0}} node]
    (when (or (zero? charge) (contains? m/charged-valences [elem charge]))
      (when-let [valence (first (filter #(>= % order) (m/allowed-valences node)))]
        (- valence order (m/radical-valence node))))))

(defn charge-properties
  "Adjust an ordinary explicit hydrogen count when changing formal charge."
  [{:keys [charge hydrogen-count valence radical abbreviation] :or {charge 0} :as node} order charge-after]
  (let [target (or charge-after 0)
        changed {:charge charge-after}
        hydrogens (when (and (not= charge target) (some? hydrogen-count) (nil? valence) (nil? abbreviation)
                             (zero? (or radical 0)) (simple-label? node))
                    (let [before (ordinary-hydrogens node order)
                          after (ordinary-hydrogens (assoc node :charge target) order)]
                      (when (and (= before hydrogen-count) (int? after)) after)))]
    (cond-> changed (some? hydrogens) (assoc :hydrogen-count hydrogens))))

(defn- radical-hydrogens [node order radical]
  (when (and (nil? (:valence node)) (simple-label? node))
    (ordinary-hydrogens (assoc node :radical radical) order)))

(defn- radical-available? [node order radical]
  (or (zero? radical)
      (and (not (:abbreviation node))
           (not (neg? (or (radical-hydrogens node order radical) 0))))))

(defn radical-properties
  "Adjust a conventional written hydrogen count when changing radical state."
  [node order radical]
  (let [current (:radical node 0)
        target (or radical 0)
        after (radical-hydrogens node order target)]
    (when (and (not= current target) (not (radical-available? node order target)))
      (throw (ex-info (if (:abbreviation node)
                        "Expand the abbreviation before choosing a radical site"
                        "This radical state needs room in the atom's valence") {})))
    (cond-> {:radical radical}
      (and (not= current target) (int? after) (<= 0 after)
           (= (:hydrogen-count node) (radical-hydrogens node order current)))
      (assoc :hydrogen-count after))))

(defn with-valence-hydrogens [node order properties]
  (let [charge (when (contains? properties :charge) (charge-properties node order (:charge properties)))
        radical (when (contains? properties :radical)
                  (radical-properties (merge node charge) order (:radical properties)))]
    (merge properties charge radical)))

(defn update-atom
  ([document id properties]
   (update-atom document id (get-in document [:nodes id]) properties))
  ([document id node properties]
   (let [properties (if (and (some #(contains? properties %) [:charge :radical])
                             (not-any? #(contains? properties %) [:elem :label :hydrogen-count]))
                      (with-valence-hydrogens node (m/covalent-bond-order document id node) properties)
                      properties)]
     (update-node node properties (get-in document [:style :font])))))

(defn cycle-radical [document id]
  (let [node (get-in document [:nodes id])
        order (m/covalent-bond-order document id node)
        next-state #(get {0 2 2 3 3 1 1 0} % 0)
        candidates (take 3 (rest (iterate next-state (:radical node 0))))
        radical (or (first (filter #(radical-available? node order %) candidates)) 2)]
    (update-atom document id {:radical radical})))

(defn adjust-charge [document id delta]
  (let [charge (get-in document [:nodes id :charge] 0)]
    (update-atom document id {:charge (max -128 (min 127 (+ charge delta)))})))
