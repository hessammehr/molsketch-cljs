(ns molsketch-cljs.formats.molfile
  (:require [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.formats.mol-sgroups :as sgroups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.stereobonds :as stereobonds]))

(defn fail [message data] (throw (ex-info message data)))
(defn number-field [value]
  (let [n (js/Number (str/trim (or value "")))]
    (if (js/Number.isFinite n) n (fail "Invalid number in MOL file" {:value value}))))
(defn field [line start end] (number-field (subs line (min start (count line)) (min end (count line)))))
(defn pad [value width] (.padStart (str value) width " "))
(defn scale-factor [document] (:mol-scale document 20))

(def ^:private topology-by-code {1 :ring 2 :chain})
(def ^:private topology-code {:ring 1 :chain 2})
(def ^:private query-orders {5 :single-or-double 6 :single-or-aromatic 7 :double-or-aromatic 8 :any})
(def ^:private query-order-codes {:single-or-double 5 :single-or-aromatic 6 :double-or-aromatic 7 :any 8})
(def ^:private reacting-centre-codes {:not-centre -1 :centre 1 :unchanged 2
                                    :made-or-broken 4 :order-changed 8 :made-or-changed 12})
(def ^:private reacting-centres {-1 :not-centre 1 :centre 2 :unchanged 4 :made-or-broken 5 :made-or-broken
                                8 :order-changed 9 :order-changed 12 :made-or-changed 13 :made-or-changed})

(defn- reacting-centre-code [bond]
  (let [code (reacting-centre-codes (:reaction-center bond) 0)]
    (if (and (#{4 8 12} code) (:reaction-center-explicit? bond)) (inc code) code)))

(defn bond [a b order stereo]
  (let [query-order (query-orders order)]
    (cond-> {:nodes #{a b} :ends [a b] :order (case order 4 1.5 9 1 order)
             :display (cond (= order 9) :dative
                            (and (= order 2) (= stereo 3)) :wavy
                            :else (get {1 :wedge 6 :hash 4 :wavy} stereo :solid))
             :mol-stereo stereo}
      query-order (assoc :order 1 :display :solid :mol-stereo 0 :query-order query-order))))

(defn- read-bond [document id bond code centre-code]
  (let [topology (topology-by-code code)
        centre (reacting-centres centre-code)
        bond (cond-> bond
               topology (assoc :topology topology)
               centre (assoc :reaction-center centre)
               (#{5 9 13} centre-code) (assoc :reaction-center-explicit? true))]
    (cond-> (assoc-in document [:bonds id] bond)
      (not (or (zero? code) topology))
      (update :warnings (fnil conj [])
              {:kind :unsupported-mol :feature :bond-topology
               :message "A bond has an unsupported MOL topology value. Its code is retained in the original file."})
      (not (or (zero? centre-code) centre))
      (update :warnings (fnil conj [])
              {:kind :unsupported-mol :feature :reaction-center
               :message "A bond has an unsupported reacting-centre value. Its code is retained in the original file."}))))

(defn validate [document]
  (doseq [[id node] (:nodes document)]
    (when-not (and (= 2 (count (:pos node))) (every? js/Number.isFinite (:pos node)))
      (fail "An atom has invalid coordinates" {:atom id})))
  (doseq [[id b] (:bonds document)]
    (when-not (and (= 2 (count (:nodes b))) (every? (:nodes document) (:nodes b)))
      (fail "A bond refers to a missing atom" {:bond id})))
  document)

(defn- query-warning [id]
  (cond-> {:kind :unsupported-mol :feature :atom-query
           :message "An atom list in the MOL file contains unsupported entries."}
    id (assoc :items #{[:nodes id]})))

(defn- query-warnings [text]
  (when (or (re-find #"(?m)^M  (?:RGP|LOG|LIN)\b" text)
            (re-find #"\b(?:ENDPTS|ATTCHPT|RGROUPS)=" text))
    [{:kind :unsupported-mol :message "Some query information is not yet represented in the editor."}]))

(defn- read-ring-bond-count [document id code]
  (if (and (contains? (:nodes document) id) (or (zero? code) (atom-query/mdl-count code)))
    (if-let [mode (atom-query/mdl-count code)]
      (assoc-in document [:nodes id :ring-bond-count] mode)
      (update-in document [:nodes id] dissoc :ring-bond-count))
    (update document :warnings (fnil conj [])
            {:kind :unsupported-mol :feature :ring-bond-count :items #{[:nodes id]}
             :message "A MOL ring-bond count is unsupported. The original file retains its value."})))

(defn- warn-atom-query [document id feature description]
  (update document :warnings (fnil conj [])
          (cond-> {:kind :unsupported-mol :feature feature
                   :message (str "A MOL atom " description " query is unsupported. The original file retains its value.")}
            (contains? (:nodes document) id) (assoc :items #{[:nodes id]}))))

(defn- read-unsaturation [document id code]
  (if (and (contains? (:nodes document) id) (#{0 1} code))
    (if (= 1 code)
      (assoc-in document [:nodes id :unsaturation] :unsaturated)
      (update-in document [:nodes id] dissoc :unsaturation))
    (warn-atom-query document id :unsaturation "unsaturation")))

(defn- read-substitution [document id code]
  (let [query (atom-query/mdl-substitution code)]
    (if (and (contains? (:nodes document) id) (or query (zero? code)))
      (if query (assoc-in document [:nodes id :substitution-count] query)
          (update-in document [:nodes id] dissoc :substitution-count))
      (warn-atom-query document id :substitution-count "substitution count"))))

(defn- read-hydrogen-query [document id code]
  (cond
    (= 0 code) document
    (= -1 code) (assoc-in document [:nodes id :hydrogen-query] 0)
    (and (js/Number.isInteger code) (<= 1 code 4))
    (assoc-in document [:nodes id :hydrogen-query] code)
    :else (warn-atom-query document id :hydrogen-query "hydrogen count")))

(defn- v2000-hydrogen-query [line]
  (let [count-code (field line 42 45)
        legacy (field line 51 54)]
    (cond
      (= 1 count-code) -1
      (not (zero? count-code)) (if (<= 2 count-code 5) (dec count-code) js/NaN)
      (= 1 legacy) -1
      (= 0 legacy) 0
      :else js/NaN)))

(defn- v2000-properties [document lines]
  ;; Alias and legacy group labels occupy a whole line, even if the text
  ;; resembles a property record.
  (loop [doc document, lines (seq lines), properties []]
    (if-let [line (first lines)]
      (cond
        (str/starts-with? line "M  END") [doc properties]
        (re-matches #"A\s+\d+\s*" line)
        (let [id (number-field (subs line 1))
              alias (second lines)
              has-text-line? (and alias (not (str/starts-with? alias "M  END")))
              valid? (and has-text-line? (atoms/valid-mol-alias? alias)
                          (contains? (:nodes doc) id) (nil? (get-in doc [:nodes id :mol-alias])))]
          (recur (if valid?
                   (assoc-in doc [:nodes id :mol-alias] alias)
                   (update doc :warnings (fnil conj [])
                           {:kind :unsupported-mol :feature :atom-alias
                            :message "A MOL atom alias is incomplete or has an invalid or repeated atom number."}))
                 (if has-text-line? (nnext lines) (next lines))
                 properties))
        (re-matches #"G  [ \d]{6}\s*" line)
        (recur doc (nnext lines) properties)
        :else
        (if-let [[_ n] (re-matches #"S  SKP\s*(\d+)\s*" line)]
          (recur doc (drop (inc (number-field n)) lines) properties)
          (recur doc (next lines) (conj properties line))))
      (fail "The MOL file is incomplete" {}))))

(defn- read-v2000-lists [document legacy-lines property-lines]
  (let [legacy (map (fn [line]
                     (let [[_ id flag size entries] (re-matches #"\s*(\d+)\s+([TF])\s+(\d)\s+([\d\s]+)" line)
                           numbers (when entries (str/split (str/trim entries) #"\s+"))]
                       [(some-> id number-field)
                        (when (= (number-field size) (count numbers))
                          (atoms/element-list (map #(get atoms/elements (number-field %)) numbers) (= flag "T")))]))
                   legacy-lines)
        properties (for [line property-lines :when (str/starts-with? line "M  ALS ")]
                     (let [[_ id size flag entries] (re-matches #"M  ALS ([ \d]{3})([ \d]{3}) ([TF])\s+(.*)" line)
                           symbols (when entries (str/split (str/trim entries) #"\s+"))]
                       [(some-> id number-field)
                        (when (= (number-field size) (count symbols))
                          (atoms/ctfile-atom-list symbols (= flag "T")))]))
        placeholders (into {} (for [[id node] (:nodes document) :when (= :L (:elem node))] [id nil]))]
    ;; An M ALS property supersedes the obsolete atom-list block.
    (reduce-kv (fn [doc id query]
                 (if (contains? (:nodes doc) id)
                   (if query
                     (update-in doc [:nodes id] assoc :elem :* :element-list query)
                     (-> doc (assoc-in [:nodes id :elem] :L)
                         (update :warnings (fnil conj []) (query-warning id))))
                   (update doc :warnings (fnil conj []) (query-warning nil))))
               document (into (into placeholders legacy) properties))))

(defn- generic-atom-fields [element]
  (when (some #{element} atoms/ctfile-generic-atoms)
    {:elem :* :element-list (atoms/element-list [] [element] false)}))

(defn read-v2000 [lines]
  (let [counts (nth lines 3 "") na (field counts 0 3) nb (field counts 3 6)
        scale (scale-factor m/blank)
        atom-lines (subvec lines 4 (+ 4 na))
        doc (assoc m/blank :name (first lines) :mol-chiral (field counts 12 15)
                   :nodes (into {} (for [i (range na) :let [line (nth atom-lines i)
                                                         element (str/trim (subs line (min 31 (count line)) (min 34 (count line))))]]
                                     [(inc i) (cond-> (merge {:pos [(* scale (field line 0 10)) (* (- scale) (field line 10 20))]
                                                              :elem (keyword element)}
                                                             (generic-atom-fields element))
                                                (not (zero? (field line 34 36))) (assoc :mass-difference (field line 34 36))
                                                (not (zero? (field line 36 39))) (assoc :charge (get {1 3 2 2 3 1 5 -1 6 -2 7 -3} (field line 36 39) 0))
                                                (= 4 (field line 36 39)) (assoc :radical 2)
                                                (pos? (field line 39 42)) (assoc :mol-parity (field line 39 42))
                                                (pos? (field line 48 51)) (assoc :valence (if (= 15 (field line 48 51)) 0 (field line 48 51)))
                                                (pos? (field line 60 63)) (assoc :atom-map (field line 60 63)))])))
        doc (reduce-kv (fn [document i line]
                         (read-hydrogen-query document (inc i) (v2000-hydrogen-query line)))
                       doc atom-lines)
        doc (reduce (fn [document i]
                      (let [line (nth lines (+ 4 na i) "")]
                        (read-bond document (+ na i 1)
                                   (bond (field line 0 3) (field line 3 6) (field line 6 9) (field line 9 12))
                                   (field line 15 18) (field line 18 21))))
                    doc (range nb))
        tail (drop (+ 4 na nb) lines)
        ;; Some native writers count an unsupported generic entry without writing a legacy record for it.
        legacy-count (count (take-while #(re-find #"^\s*\d+\s+[TF]\s" %) (take (field counts 6 9) tail)))
        [legacy tail] (split-at legacy-count tail)
        [doc properties] (v2000-properties doc tail)]
    (validate
     (reduce (fn [doc line]
               (if-let [[_ kind values] (re-matches #"M  (CHG|ISO|RAD|RBC|UNS|SUB)\b\s*(.*)" line)]
                 (let [values (map number-field (str/split (str/trim values) #"\s+"))
                       property (get {"CHG" :charge "ISO" :isotope "RAD" :radical} kind)
                       pairs (partition 2 (rest values))]
                   (case kind
                     "RBC" (reduce (fn [doc [id value]] (read-ring-bond-count doc id value)) doc pairs)
                     ("UNS" "SUB")
                     (let [unsaturation? (= kind "UNS")
                           read-query (if unsaturation? read-unsaturation read-substitution)]
                       (if (and (<= 1 (first values) 8) (= (* 2 (first values)) (dec (count values))))
                         (reduce (fn [doc [id value]] (read-query doc id value)) doc pairs)
                         (if unsaturation? (warn-atom-query doc nil :unsaturation "unsaturation")
                             (warn-atom-query doc nil :substitution-count "substitution count"))))
                     (reduce (fn [doc [id value]] (assoc-in doc [:nodes id property] value)) doc pairs)))
                 doc))
             (-> doc
                 (assoc :mol-sgroups (sgroups/read-v2000 properties na))
                 (read-v2000-lists legacy properties)
                 (update :warnings (fnil into []) (query-warnings (str/join "\n" properties))))
             properties))))

(defn v3000-lines [lines]
  (->> lines (filter #(str/starts-with? % "M  V30 "))
       (map #(subs % 7))
       (reduce (fn [result line]
                 (if (and (seq result) (str/ends-with? (peek result) "-"))
                   (conj (pop result) (str (subs (peek result) 0 (dec (count (peek result)))) line))
                   (conj result line))) [])))

(defn v3000-attributes [tokens]
  (into {} (keep (fn [token] (when-let [[_ name value] (re-matches #"([A-Z]+)=(-?[0-9]+)" token)]
                              [name (number-field value)])) tokens)))

(defn read-v3000-collections [document records]
  (let [lines (->> records (drop-while #(not= "BEGIN COLLECTION" (str/trim %))) rest
                   (take-while #(not= "END COLLECTION" (str/trim %))))
        nodes (:nodes document)
        warning {:kind :unsupported-mol
                 :message "Some V3000 collections are unsupported. Their annotations are retained in the original file."}]
    (reduce (fn [doc line]
              (if-let [[_ type group size members]
                       (re-matches #"\s*MDLV30/(STEABS|STEREL|STERAC)(\d*)\s+ATOMS\s*=\s*\(\s*(\d+)\s+([\d\s]+)\)\s*" line)]
                (let [kind ({"STEABS" :absolute "STEREL" :or "STERAC" :and} type)
                      number (number-field group)
                      ids (mapv number-field (str/split (str/trim members) #"\s+"))
                      stereo (if (= :absolute kind) [:absolute] [kind number])]
                  (when-not (and (if (= :absolute kind) (empty? group) (and (js/Number.isSafeInteger number) (pos? number)))
                                 (= (number-field size) (count ids) (count (set ids))) (every? nodes ids))
                    (fail "Invalid V3000 stereo collection" {:line line}))
                  (reduce (fn [doc id]
                            (when-let [previous (get-in doc [:nodes id :stereo-group])]
                              (when (not= previous stereo)
                                (fail "An atom belongs to conflicting V3000 stereo collections" {:atom id})))
                            (assoc-in doc [:nodes id :stereo-group] stereo)) doc ids))
                (update doc :warnings (fnil conj []) warning))) document lines)))

(defn- v3000-query-atom [line]
  ;; Both quoted and unquoted NOT lists occur in V3000 files.
  (when-let [[_ id quoted unquoted fields]
             (re-matches #"\s*(\d+)\s+(?:\"((?:NOT\s+)?\[[^\]]*\])\"|((?:NOT\s+)?\[[^\]]*\]))\s+(.*)" line)]
    (let [type (or quoted unquoted)]
      {:tokens (into [id type] (str/split fields #"\s+"))
       :query (atoms/parse-ctfile-atom-list type)})))

(defn read-v3000 [lines]
  (let [scale (scale-factor m/blank)
        records (v3000-lines lines)
        doc (loop [records records section nil doc (assoc m/blank :name (first lines))]
              (if-let [line (first records)]
                (let [tokens (str/split (str/trim line) #"\s+")]
                  (cond
                    (= "BEGIN" (first tokens)) (recur (rest records) (second tokens) doc)
                    (= "END" (first tokens)) (recur (rest records) nil doc)
                    (= "COUNTS" (first tokens)) (recur (rest records) section (assoc doc :mol-chiral (number-field (nth tokens 5 "0"))))
                    (= section "ATOM")
                    (let [query-atom (v3000-query-atom line)
                          [id element x y _ mapping & attributes] (or (:tokens query-atom) tokens)
                          id (number-field id)
                          query (:query query-atom)
                          attrs (v3000-attributes attributes)
                          attrs (cond (zero? (get attrs "VAL" -2)) (dissoc attrs "VAL")
                                      (= -1 (get attrs "VAL")) (assoc attrs "VAL" 0) :else attrs)
                          node (merge {:elem (cond query :* query-atom :L :else (keyword element))
                                       :pos [(* scale (number-field x)) (* (- scale) (number-field y))]}
                                      (into {} (for [[name key] {"CHG" :charge "MASS" :isotope "RAD" :radical "CFG" :mol-parity "VAL" :valence}
                                                     :when (contains? attrs name)] [key (get attrs name)]))
                                      (when (pos? (number-field mapping)) {:atom-map (number-field mapping)})
                                      (generic-atom-fields element)
                                      (when query {:element-list query}))]
                      (recur (rest records) section
                             (cond-> (assoc-in doc [:nodes id] node)
                               (some #(str/starts-with? % "RBCNT=") attributes)
                               (read-ring-bond-count id (get attrs "RBCNT" js/NaN))
                               (some #(str/starts-with? % "UNSAT=") attributes)
                               (read-unsaturation id (get attrs "UNSAT" js/NaN))
                               (some #(str/starts-with? % "SUBST=") attributes)
                               (read-substitution id (get attrs "SUBST" js/NaN))
                               (some #(str/starts-with? % "HCOUNT=") attributes)
                               (read-hydrogen-query id (get attrs "HCOUNT" js/NaN))
                               (or (and query-atom (not query)) (= element "L"))
                               (update :warnings (fnil conj []) (query-warning id)))))
                    (= section "BOND")
                    (let [[id order a b & attributes] tokens
                          order (number-field order)
                          attributes (v3000-attributes attributes)
                          cfg (get attributes "CFG" 0)
                          stereo (get {1 1 2 (if (= order 2) 3 4) 3 6} cfg 0)]
                      (recur (rest records) section
                             (read-bond doc (number-field id)
                                        (bond (number-field a) (number-field b) order stereo)
                                        (get attributes "TOPO" 0) (get attributes "RXCTR" 0))))
                    :else (recur (rest records) section doc))) doc))
        offset (reduce max 0 (keys (:nodes doc)))
        bond-ids (into {} (map-indexed (fn [i id] [id (+ offset i 1)]) (sort (keys (:bonds doc)))))]
    (when-not (some #{"END CTAB"} records) (fail "The V3000 connection table is incomplete" {}))
    ;; V3000 atom and bond ids have separate namespaces; the editor uses one.
    (validate (-> doc
                  (read-v3000-collections records)
                  (update :bonds #(into {} (map (fn [[id b]] [(bond-ids id) b])) %))
                  (assoc :mol-sgroups (sgroups/read-v3000 records bond-ids))))))

(defn import-warnings [document {:keys [unsupported? groups affected]}]
  (cond-> []
    unsupported?
    (conj (cond-> {:kind :unsupported-mol :feature :mol-sgroups
                   :message "Some MOL Sgroups could not be displayed. The original file retains their annotations."}
            (seq affected) (assoc :items (m/molecular-items document affected))))
    (some (comp seq :vectors) groups)
    (conj {:kind :mol-sgroup-label-placement
           :message "MOL/SDF export retains abbreviation bond vectors. The editor places these labels using the expanded atom coordinates."})))

(defn read [text]
  (let [lines (str/split (str/replace text "\r\n" "\n") #"\n" -1)
        version (cond (str/includes? (nth lines 3 "") "V3000") :v3000
                      (str/includes? (nth lines 3 "") "V2000") :v2000
                      :else (fail "Unsupported or missing MOL file version" {}))
        document ((if (= version :v3000) read-v3000 read-v2000) lines)
        {:keys [groups] :as supported} (sgroups/supported-groups document (:mol-sgroups document))
        document (cond-> (-> document (dissoc :mol-sgroups) (assoc :mol-scale 20 :mol-version version)
                             (update :warnings (fnil into []) (import-warnings document supported)))
                   (= version :v3000) (update :warnings into (query-warnings text)))]
    (assoc document :mol-source (cond-> {:text text :baseline document} (seq groups) (assoc :groups groups)))))

(defn bond-fields [mapping b]
  (cond
    (:query-order b)
    (let [[a z] (m/ends b)]
      [(mapping a) (mapping z) (query-order-codes (:query-order b)) 0])

    (m/dative-bond? b)
    (let [[donor acceptor] (m/dative-ends b)]
      [(mapping donor) (mapping acceptor) 9 0])
    :else (let [[a z] (m/ends b)
          [a z] (if (m/reversed-wedge? b) [z a] [a z])]
      [(mapping a) (mapping z) (if (= 1.5 (:order b)) 4 (:order b 1))
       (if (m/crossed-double? b) 3
         (get {:wedge 1 :wedge-end 1 :hollow 1 :hollow-end 1 :hash 6 :hash-end 6 :wavy 4}
              (:display b) (:mol-stereo b 0)))])))

(defn property-lines [nodes mapping value code]
  (for [entries (partition-all 8 (filter (fn [[_ node]] (some? (value node))) nodes))]
    (str "M  " code (pad (count entries) 3)
         (apply str (for [[id node] entries] (str (pad (mapping id) 4) (pad (value node) 4)))))))

(defn- aromatic-drawn-valence [document id node order]
  (let [aromatic-count (count (filter #(= 1.5 (:order %)) (m/incident-bonds document id)))
        minimum (- order (* 0.5 aromatic-count))]
    ;; CTfile readers can assign an integral valence to the aromatic bonds
    ;; before adding the written hydrogen count.
    (or (when (pos? aromatic-count)
          (last (filter #(<= (max minimum (- order 1.5)) % order)
                        (m/allowed-valences (dissoc node :valence)))))
        (js/Math.round order))))

(defn export-valence [document id]
  (let [{:keys [hydrogen-count valence] :as node} (get-in document [:nodes id])]
    (if (some? hydrogen-count)
      (+ (aromatic-drawn-valence document id node (m/bond-order document id)) hydrogen-count)
      valence)))

(defn- check-atom-query-export [document]
  (when (some #(and (atoms/generic-atom-list? %) (not (atoms/ctfile-generic-atom (:element-list %))))
              (vals (:nodes document)))
    (fail "Use CDX, CDXML or editable SVG to retain generic groups in atom lists."
          {:kind :generic-atom-list}))
  (when (some #(= :saturated (:unsaturation %)) (vals (:nodes document)))
    (fail "MOL and SDF cannot require saturated atoms. Use CDX, CDXML or editable SVG to retain this query."
          {:kind :unsaturation}))
  (when (some #(nil? (atom-query/substitution-mdl-code %)) (keep :substitution-count (vals (:nodes document))))
    (fail "MOL and SDF support exact substitution counts from 0 to 5, as drawn, and 6 or more. Use CDX, CDXML or editable SVG for this count."
          {:kind :substitution-count})))

(defn- unsaturation-code [node]
  (when (= :unsaturated (:unsaturation node)) 1))

(defn write-v2000 [document]
  (validate document)
  (check-atom-query-export document)
  (when (seq (m/stereo-groups document)) (fail "Use V3000 to retain enhanced stereo groups" {}))
  (when (some #(> (count (get-in % [:element-list :elements])) 16) (vals (:nodes document)))
    (fail "Use V3000 for atom lists with more than 16 elements" {}))
  (let [document (stereobonds/materialize document)
        nodes (sort-by key (:nodes document)) bonds (sort-by key (:bonds document))
        mapping (into {} (map-indexed (fn [i [id _]] [id (inc i)]) nodes))
        bond-ids (into {} (map-indexed (fn [i [id _]] [id (inc i)]) bonds))
        scale (scale-factor document)
        coordinate #(pad (.toFixed (/ % scale) 4) 10)]
    (when (or (> (count nodes) 999) (> (count bonds) 999)) (fail "Use V3000 for structures with more than 999 atoms or bonds" {}))
    (str/join "\n"
              (concat [(str/replace (:name document "molsketch") #"[\r\n]" " ") "  molsketch        2D" ""
                       (str (pad (count nodes) 3) (pad (count bonds) 3) "  0  0" (pad (:mol-chiral document 0) 3) "  0  0  0  0  0999 V2000")]
                      (for [[id {:keys [pos elem mass-difference mol-parity atom-map element-list hydrogen-query]}] nodes
                            :let [valence (export-valence document id)]]
                        (str (coordinate (first pos)) (coordinate (- (second pos))) (coordinate 0) " "
                             (.padEnd (or (atoms/ctfile-generic-atom element-list)
                                          (name (if element-list :L (or elem :C)))) 3 " ")
                             (pad (or mass-difference 0) 2) "  0"
                             (pad (or mol-parity 0) 3) (pad (if (some? hydrogen-query) (inc hydrogen-query) 0) 3)
                             "  0" (pad (if (= valence 0) 15 (or valence 0)) 3)
                             "  0  0  0" (pad (or atom-map 0) 3) "  0  0"))
                      (for [[_ b] bonds] (str (apply str (map #(pad % 3) (bond-fields mapping b)))
                                             "  0" (pad (topology-code (:topology b) 0) 3)
                                             (pad (reacting-centre-code b) 3)))
                      (property-lines nodes mapping :charge "CHG")
                      (property-lines nodes mapping :isotope "ISO")
                      (property-lines nodes mapping :radical "RAD")
                      (property-lines nodes mapping #(get-in atom-query/ring-bond-counts [(:ring-bond-count %) :mdl]) "RBC")
                      (property-lines nodes mapping unsaturation-code "UNS")
                      (property-lines nodes mapping (comp atom-query/substitution-mdl-code :substitution-count) "SUB")
                      (for [[id {{:keys [elements exclude?]} :element-list}] nodes :when (seq elements)]
                        (str "M  ALS " (pad (mapping id) 3) (pad (count elements) 3) (if exclude? " T " " F ")
                             (apply str (map #(.padEnd (name %) 4 " ") elements))))
                      (mapcat (fn [[id node]]
                                (when-let [alias (atoms/mol-alias (:mol-alias node))]
                                  [(str "A  " (pad (mapping id) 3)) alias])) nodes)
                      (sgroups/v2000-lines (:mol-sgroups document) mapping bond-ids)
                      ["M  END" ""]))))

(defn collection-lines [document mapping]
  (when-let [groups (seq (sort-by key (m/stereo-groups document)))]
    (concat ["M  V30 BEGIN COLLECTION"]
            (mapcat (fn [[[kind number] ids]]
                      (let [type ({:absolute "STEABS" :or "STEREL" :and "STERAC"} kind)]
                        (sgroups/continued-lines
                         (str "MDLV30/" type number " ATOMS=(" (count ids) " "
                              (str/join " " (sort (map mapping ids))) ")")))) groups)
            ["M  V30 END COLLECTION"])))

(defn write-v3000 [document]
  (when (some :mol-alias (vals (:nodes document)))
    (fail "Resolve the atom aliases before V3000 export, or save as editable SVG to retain them." {:kind :atom-alias}))
  (validate document)
  (check-atom-query-export document)
  (let [document (stereobonds/materialize document)
        nodes (sort-by key (:nodes document)) bonds (sort-by key (:bonds document))
        mapping (into {} (map-indexed (fn [i [id _]] [id (inc i)]) nodes))
        bond-ids (into {} (map-indexed (fn [i [id _]] [id (inc i)]) bonds))
        scale (scale-factor document)]
    (str/join "\n"
              (concat [(:name document "molsketch") "  molsketch        2D" "" "  0  0  0     0  0            999 V3000"
                       "M  V30 BEGIN CTAB" (str "M  V30 COUNTS " (count nodes) " " (count bonds) " "
                                              (count (:mol-sgroups document)) " 0 " (:mol-chiral document 0))
                       "M  V30 BEGIN ATOM"]
                      (mapcat sgroups/continued-lines
                              (for [[id {:keys [pos elem atom-map element-list] :as node}] nodes
                                    :let [valence (export-valence document id)
                                          props (assoc node :valence (if (= 0 valence) -1 valence)
                                                            :unsaturation (unsaturation-code node)
                                                            :substitution-count (atom-query/substitution-mdl-code (:substitution-count node))
                                                            :hydrogen-query (if (= 0 (:hydrogen-query node)) -1 (:hydrogen-query node))
                                                            :ring-bond-count (get-in atom-query/ring-bond-counts
                                                                                    [(:ring-bond-count node) :mdl]))
                                          atom-type (or (atoms/ctfile-generic-atom element-list)
                                                        (if element-list
                                                          (let [label (atoms/element-list-text element-list)]
                                                            (if (:exclude? element-list) (str "\"" label "\"") label))
                                                          (name (or elem :C))))]]
                                (str (mapping id) " " atom-type " " (/ (first pos) scale) " " (/ (- (second pos)) scale)
                                     " 0 " (or atom-map 0)
                                     (apply str (for [[key code] [[:charge "CHG"] [:isotope "MASS"] [:radical "RAD"]
                                                                 [:valence "VAL"] [:mol-parity "CFG"] [:ring-bond-count "RBCNT"]
                                                                 [:unsaturation "UNSAT"] [:substitution-count "SUBST"] [:hydrogen-query "HCOUNT"]]
                                                      :let [value (get props key)] :when (some? value)]
                                                  (str " " code "=" value))))))
                      ["M  V30 END ATOM" "M  V30 BEGIN BOND"]
                      (map-indexed (fn [i [_ b]]
                                     (let [[a z order stereo] (bond-fields mapping b)
                                           centre (reacting-centre-code b)]
                                       (str "M  V30 " (inc i) " " order " " a " " z
                                            (when (m/dative-bond? b) " DISP=DATIVE")
                                            (when-let [code (topology-code (:topology b))] (str " TOPO=" code))
                                            (when-not (zero? centre) (str " RXCTR=" centre))
                                            (when (pos? stereo) (str " CFG=" (get {1 1 4 2 6 3 3 2} stereo 0)))))) bonds)
                      ["M  V30 END BOND"]
                      (sgroups/v3000-lines (:mol-sgroups document) mapping bond-ids)
                      (collection-lines document mapping)
                      ["M  V30 END CTAB" "M  END" ""]))))

(defn source-matches? [document baseline]
  (and baseline
       (= (select-keys document [:name :mol-chiral]) (select-keys baseline [:name :mol-chiral]))
       (= (set (keys (:nodes document))) (set (keys (:nodes baseline))))
       (= (set (keys (:bonds document))) (set (keys (:bonds baseline))))
       (every? (fn [[id node]]
                 (let [before (get-in baseline [:nodes id])
                       properties [:elem :element-list :ring-bond-count :unsaturation :substitution-count :hydrogen-query
                                   :mol-alias :charge :isotope :radical :valence :hydrogen-count
                                   :mol-parity :mass-difference :atom-map :stereo-group :tetrahedral-order]]
                   (and (= (select-keys node properties) (select-keys before properties))
                        (every? #(< (abs %) 1e-10)
                                (map - (map #(/ % (scale-factor document)) (:pos node))
                                       (map #(/ % (scale-factor baseline)) (:pos before))))))) (:nodes document))
       (every? (fn [[id bond]]
                 (let [properties [:nodes :ends :order :query-order :display :mol-stereo :topology
                                   :reaction-center :reaction-center-explicit?]]
                   (= (select-keys bond properties)
                      (select-keys (get-in baseline [:bonds id]) properties)))) (:bonds document))))

(defn v3000-required? [document]
  (or (seq (m/stereo-groups document)) (> (count (:nodes document)) 999) (> (count (:bonds document)) 999)
      (some m/dative-bond? (vals (:bonds document)))
      (some #(> (:atom-map % 0) 999) (vals (:nodes document)))
      (some #(and (:element-list %)
                  (or (> (count (get-in % [:element-list :elements])) 16)
                      (some? (:charge %)) (some? (:isotope %))))
            (vals (:nodes document)))
      (some #(or (:generic-substituent? %) (seq (:head-bonds %)) (seq (:bond-pairs %)) (sgroups/v3000-vectors? %) (sgroups/v3000-data? %))
            (:mol-sgroups document))))

(defn original-text [document]
  (when (and (not (contains? document :mol-sgroups))
             (source-matches? document (get-in document [:mol-source :baseline])))
    (get-in document [:mol-source :text])))

(defn write [document]
  (or (original-text document)
      ((if (v3000-required? document) write-v3000 write-v2000) document)))

(defn sdf-properties [text]
  (let [finish (fn [result name lines] (if name (assoc result name (str/join "\n" lines)) result))]
    (loop [lines (str/split text #"\n" -1) name nil value [] result {}]
      (if-let [line (first lines)]
        (if-let [next-name (sdf-data/field-name line)]
          (recur (rest lines) next-name [] (finish result name value))
          (if (empty? line)
            (recur (rest lines) nil [] (finish result name value))
            (recur (rest lines) name (if name (conj value line) value) result)))
        (finish result name value)))))

(defn sdf-records [text]
  (mapv (fn [record]
          (let [end (re-find #"(?m)^M  END[^\S\n]*$" record)]
            (when-not end (fail "An SDF record has no connection table" {}))
            (let [offset (+ (str/index-of record end) (count end))
                  properties (sdf-properties (subs record offset))
                  document (assoc (read (subs record 0 offset)) :properties properties)]
              (assoc document :records [(m/drawing-record document)]))))
        (remove str/blank? (str/split (str/replace text "\r\n" "\n") #"(?m)^\$\$\$\$[^\S\n]*\n?"))))

(defn sdf-record [document mol]
  (str mol (when-not (str/ends-with? mol "\n") "\n")
       (apply str (for [[name value] (sort-by key (:properties document))]
                    (str ">  <" name ">\n" value "\n\n"))) "$$$$\n"))

(defn write-sdf [documents]
  (apply str (map #(sdf-record % (write %)) documents)))
