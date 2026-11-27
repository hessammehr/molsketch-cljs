(ns molsketch-cljs.formats.mol-sgroups
  "Read and write CTfile abbreviation, repeat-unit and text-data records."
  (:require [clojure.string :as str]
            [molsketch-cljs.model :as m]))

(defn tokens [text] (str/split (str/trim text) #"\s+"))

(defn counted [width [size & values]]
  (when (and size (re-matches #"\d+" size) (= (* width (js/Number size)) (count values)))
    (vec values)))

(defn indices [values]
  (when (and (some? values) (every? #(re-matches #"[1-9]\d*" %) values))
    (mapv js/Number values)))

(def connection-codes {"HT" :head-to-tail "HH" :head-to-head "EU" :either})
(def connection-values {:head-to-tail "HT" :head-to-head "HH" :either "EU"})

(defn numbers [values]
  (when (and (some? values) (every? #(re-matches #"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?" %) values))
    (let [result (mapv js/Number values)]
      (when (every? js/Number.isFinite result) result))))

(defn v2000-scalar [groups property parse fields]
  (when-let [entries (counted 2 fields)]
    (reduce (fn [result [id value]]
              (when-let [[id] (and result (indices [id]))]
                (when-let [parsed (parse value)]
                  (when-not (contains? (get result id) property)
                    (assoc-in result [id property] parsed)))))
            groups (partition 2 entries))))

(defn- add-vector [group bond fields]
  (when-let [[x y z] (numbers fields)]
    (when (and (some? y) (not (contains? (:vectors group) bond)))
      (assoc-in group [:vectors bond] [x y (or z 0)]))))

(defn- v2000-vector-fields [line value]
  (let [fields (tokens value)]
    (if (<= 4 (count fields) 5)
      fields
      (when (= 34 (count line))
        (mapv (fn [[from to]] (str/trim (subs line from to))) [[6 10] [10 14] [14 24] [24 34]])))))

(defn- remap-vectors [vectors bond-id]
  (into {} (map (fn [[bond xyz]] [(bond-id bond) xyz])) vectors))

(defn- detached-display [value]
  (let [fixed (when (>= (count value) 20)
                (numbers [(str/trim (subs value 0 10)) (str/trim (subs value 10 20))]))
        [pos fields] (if fixed [fixed (tokens (subs value 20))]
                         (let [[x y & rest] (tokens value)] [(when y (numbers [x y])) rest]))
        [mode extent lines anchor & extra] fields]
    (when (and pos (= "ALL" extent) (empty? extra)
               (case mode
                 "DA" (and (= "1" lines) (contains? #{nil "5"} anchor))
                 "DR" (and (#{"0" "1"} lines) (contains? #{nil "0" "5"} anchor))
                 false))
      (cond-> {:data-position pos} (= "DR" mode) (assoc :relative? true)))))

(defn- v2000-data-entry [groups kind line]
  (when-let [[id] (indices [(str/trim (subs line 6 (min 10 (count line))))])]
    (let [value (subs line (min 11 (count line)))
          group (get groups id)]
      (when (= "DAT" (:type group))
        (when-let [updated
                   (case kind
                     "SDT" (let [name-end (min 30 (count value))
                                 field (str/trim (subs value 0 name-end))
                                 info (str/trim (subs value name-end))]
                             (when (and (seq field) (#{"" "T"} info) (nil? (:data-field group)))
                               (assoc group :data-field field)))
                     "SDD" (when-let [display (and (nil? (:data-position group)) (detached-display value))]
                             (merge group display))
                     "SCD" (when (and (:data-field group) (= 69 (count value)))
                             (update group :data-chunk str value))
                     "SED" (when (and (:data-field group) (<= (count value) 69))
                             (let [row (str/trimr (str (:data-chunk group) value))]
                               (when (<= (count row) 200)
                                 (-> group (dissoc :data-chunk) (update :data-lines (fnil conj []) row))))))]
          (assoc groups id updated))))))

(defn v2000-entry [groups line]
  (let [[_ kind value] (re-matches #"M  (S[A-Z]{2})\s+(.*)" line)]
    (case kind
      "SUB" groups
      "STY" (v2000-scalar groups :type identity (tokens value))
      "SCN" (v2000-scalar groups :connectivity connection-codes (tokens value))
      "SBT" (v2000-scalar groups :shape {"0" :square "1" :round} (tokens value))
      "SDI" (let [[id & fields] (tokens value)]
              (when-let [[id] (indices [id])]
                (when-let [coordinates (numbers (counted 1 fields))]
                  (when (= 4 (count coordinates))
                    (update-in groups [id :brackets] (fnil conj []) (mapv vec (partition 2 coordinates)))))))
      ("SAL" "SBL") (let [[id & fields] (tokens value)
                          property (if (= "SAL" kind) :atoms :bonds)]
                      (when-let [[id] (indices [id])]
                        (when-let [members (indices (counted 1 fields))]
                          (update-in groups [id property] (fnil into []) members))))
      "SMT" (when-let [[_ id label] (re-matches #"([1-9]\d*)\s+(.+)" value)]
              (let [id (js/Number id)]
                (when-not (get-in groups [id :label])
                  (assoc-in groups [id :label] (str/trim label)))))
      "SBV" (when-let [[id bond & xyz] (v2000-vector-fields line value)]
              (when-let [[id bond] (indices [id bond])]
                (when-let [group (add-vector (get groups id) bond xyz)]
                  (assoc groups id group))))
      ("SDT" "SDD" "SCD" "SED") (v2000-data-entry groups kind line)
      nil)))

(defn- v2000-unsupported-group [line]
  ;; These records address one group. A broken membership or hierarchy line
  ;; leaves the scope unknown, so it cannot be isolated from the other groups.
  (when-let [[_ id] (re-find #"^M  (?:CRS|SDT|SDD|SCD|SED|SDI|SBL|SMT|SBV)\s+([1-9]\d*)\b" line)]
    (js/Number id)))

(defn read-v2000 [tail atom-count]
  (let [lines (filter #(re-find #"^M  (?:S[A-Z]{2}|CRS)\b" %) (take-while #(not (str/starts-with? % "M  END")) tail))]
    (when-let [groups (reduce (fn [groups line]
                               (when groups
                                 (or (v2000-entry groups line)
                                     (when-let [id (v2000-unsupported-group line)]
                                       (cond-> (assoc-in groups [id :unsupported?] true)
                                         (str/starts-with? line "M  SBL") (assoc-in [id :unknown-bonds?] true)))))) {} lines)]
      (mapv (fn [[_ group]]
              (cond-> group
                (:bonds group) (update :bonds #(mapv (partial + atom-count) %))
                (:vectors group) (update :vectors remap-vectors (partial + atom-count))))
            (sort-by key groups)))))

(def v3000-attribute #"\s+([A-Z]+)=(\([^()]*\)|\"(?:[^\"]|\"\")*\"|[^\s()\"]+)")

(defn v3000-label [value]
  (if (str/starts-with? value "\"")
    (str/replace (subs value 1 (dec (count value))) "\"\"" "\"")
    value))

(defn v3000-bracket [list]
  (when-let [values (numbers (counted 1 list))]
    (when (and (= 9 (count values)) (every? zero? (map values [2 5 6 7 8])))
      [(subvec values 0 2) (subvec values 3 5)])))

(defn- v3000-group [id type attributes]
  (reduce (fn [group [_ key value]]
            (when group
              (let [property (if (and (= type "DAT") (= key "CBONDS")) :bonds
                               ({"ATOMS" :atoms "XBONDS" :bonds "LABEL" :label "CONNECT" :connectivity
                                 "BRKTYP" :shape "XBHEAD" :head-bonds "XBCORR" :bond-pairs} key))
                    list (when (str/starts-with? value "(") (tokens (subs value 1 (dec (count value)))))]
                (cond
                  (and property (not (contains? group property)))
                  (when-let [parsed (case property
                                      :label (when-not list (v3000-label value))
                                      :connectivity (connection-codes value)
                                      :shape ({"BRACKET" :square "PAREN" :round} value)
                                      :bond-pairs (when-let [bonds (indices (counted 1 list))]
                                                    (when (even? (count bonds)) (mapv vec (partition 2 bonds))))
                                      (indices (counted 1 list)))]
                    (assoc group property parsed))
                  (and (= type "DAT") (not list))
                  (case key
                    "FIELDNAME" (when-not (:data-field group) (assoc group :data-field (v3000-label value)))
                    "FIELDINFO" (when (= "T" (v3000-label value)) group)
                    "FIELDDATA" (update group :data-lines (fnil conj []) (v3000-label value))
                    "FIELDDISP" (when-let [display (and (nil? (:data-position group))
                                                       (detached-display (v3000-label value)))]
                                  (merge group display))
                    nil)
                  (= key "BRKXYZ")
                  (when-let [bracket (v3000-bracket list)]
                    (update group :brackets (fnil conj []) bracket))
                  (= key "CSTATE")
                  (when-let [[bond & xyz] (counted 1 list)]
                    (when-let [[bond] (and (= 3 (count xyz)) (indices [bond]))]
                      (add-vector group bond xyz)))
                  :else nil))))
          {:id id :type type} attributes))

(defn- v3000-members [attributes tags]
  (let [[[_ _ locator] & duplicates] (filter #(tags (second %)) attributes)]
    (when (empty? duplicates)
      (if-not locator []
        (when (str/starts-with? locator "(")
          (indices (counted 1 (tokens (subs locator 1 (dec (count locator)))))))))))

(defn v3000-entry [line]
  (when-let [[_ id type fields] (re-matches #"([1-9]\d*)\s+([A-Z]+)\s+\d+\s+(.+)" (str/trim line))]
    (let [id (js/Number id)
          fields (str " " fields)
          attributes (re-seq v3000-attribute fields)]
      (when (= fields (apply str (map first attributes)))
        (or (v3000-group id type attributes)
            (let [dat? (= type "DAT")
                  unscoped? (some #(or (#{"PARENT" "PATOMS"} (second %))
                                       (and (not dat?) (= "CBONDS" (second %)))) attributes)
                  atoms (v3000-members attributes #{"ATOMS"})
                  bonds (when dat? (v3000-members attributes #{"CBONDS" "XBONDS"}))]
              (cond-> {:id id :type type :unsupported? true}
                (and (not unscoped?) (some? atoms) (or (not dat?) (some? bonds)))
                (assoc :atoms atoms :bonds bonds))))))))

(defn read-v3000 [records bond-ids]
  (let [records (map str/trim records)
        [_ block] (split-with #(not= "BEGIN SGROUP" %) records)
        [lines after] (split-with #(not= "END SGROUP" %) (rest block))
        groups (mapv v3000-entry lines)
        count-field (some #(when (str/starts-with? % "COUNTS ") (nth (tokens %) 3 nil)) records)]
    (when (and (= (js/Number count-field) (count groups))
               (or (empty? block) (seq after))
               (not-any? #{"BEGIN SGROUP" "END SGROUP"} (rest after))
               (every? some? groups) (= (count groups) (count (set (map :id groups)))))
      (mapv (fn [group]
              (cond-> group
                (:bonds group) (update :bonds #(mapv bond-ids %))
                (:vectors group) (update :vectors remap-vectors bond-ids)
                (:head-bonds group) (update :head-bonds #(mapv bond-ids %))
                (:bond-pairs group) (update :bond-pairs #(mapv (fn [pair] (mapv bond-ids pair)) %))))
            groups))))

(defn crossing-bonds [document atoms]
  (into #{} (keep (fn [[id {:keys [nodes]}]]
                   (when (= 1 (count (filter atoms nodes))) id))) (:bonds document)))

(defn display-label? [label]
  (and (string? label) (seq (str/trim label)) (<= (count label) 40)
       (not (re-find #"[\r\n\t]" label))))

(defn data-text? [value]
  (and (string? value) (not (re-find #"[\x00-\x1f\x7f]" value))))

(defn member-atoms [document group]
  (if (= "DAT" (:type group)) (m/mol-data-atoms document group) (set (:atoms group))))

(defn- known-members? [document {:keys [type atoms bonds unknown-bonds?] :as group}]
  (and (seq (member-atoms document group)) (every? (:nodes document) atoms)
       (or (not= "DAT" type) (and (not unknown-bonds?) (every? (:bonds document) bonds)))))

(defn- supported-group? [document {:keys [type atoms bonds vectors label brackets connectivity shape head-bonds bond-pairs
                                          data-field data-lines data-chunk relative? unsupported?] :as group}]
  (let [ids (set atoms) crossing (when-not (= "DAT" type) (crossing-bonds document ids))]
    (and (not unsupported?) (known-members? document group) (= (count atoms) (count ids))
         (or (nil? bonds) (and (= (count bonds) (count (set bonds)))
                               (or (= "DAT" type) (= (set bonds) crossing))))
         (case type
           "SUP" (and (display-label? label) (every? crossing (keys vectors))
                      (not-any? some? [brackets connectivity shape head-bonds bond-pairs]))
           "SRU" (and (<= 2 (count crossing)) (nil? vectors)
                      (or (nil? label) (display-label? label))
                      (or (nil? brackets) (= 2 (count brackets)))
                      (every? crossing head-bonds) (= (count head-bonds) (count (set head-bonds)))
                      (every? crossing (mapcat identity bond-pairs))
                      (= (* 2 (count bond-pairs)) (count (set (mapcat identity bond-pairs)))))
           "DAT" (and (not (str/blank? data-field)) (data-text? data-field)
                      (or (not relative?) (seq atoms))
                      (some (complement str/blank?) data-lines) (every? data-text? data-lines)
                      (not-any? some? [vectors label brackets connectivity shape head-bonds bond-pairs data-chunk]))
           false))))

(defn supported-groups [document groups]
  (let [structural (remove #(= "DAT" (:type %)) groups)
        counts (frequencies (mapcat :atoms structural))
        condensed (into #{} (comp (filter #(= "SUP" (:type %))) (mapcat :atoms)) structural)
        members (partial member-atoms document)
        independent? (fn [{:keys [type atoms] :as group}]
                       (and (supported-group? document group)
                            (if (= "DAT" type) (not-any? condensed (members group))
                                (every? #(= 1 (counts %)) atoms))))
        {valid true invalid false} (group-by (comp boolean independent?) groups)
        unsupported? (or (nil? groups) (seq invalid))
        scoped? (and unsupported? (seq invalid) (every? (partial known-members? document) invalid))
        affected (when scoped?
                   (let [seeds (into #{} (mapcat members) invalid)
                         parts (m/coalesce-components (m/components document) (map members valid))]
                     (into #{} cat (filter #(some seeds %) parts))))]
    {:groups (cond (not unsupported?) valid
                   scoped? (filterv #(not-any? affected (members %)) valid))
     :unsupported? (boolean unsupported?) :affected affected}))

(defn- v2000-coordinate [value]
  (let [text (.toFixed value 4)]
    (when (and (<= (count text) 10) (re-matches #"-?\d+\.\d{4}" text))
      (.padStart text 10 " "))))

(defn- exact-v2000-coordinate? [value]
  (when-let [text (v2000-coordinate value)]
    (< (abs (- value (js/Number text))) 1e-9)))

(defn v3000-vectors? [group]
  (some (fn [[x y z]] (or (not (zero? z)) (not (every? exact-v2000-coordinate? [x y]))))
        (vals (:vectors group))))

(defn v3000-data? [{:keys [data-field data-lines]}]
  (or (> (count data-field) 30)
      (some #(or (> (count %) 200) (not= % (str/trimr %))) data-lines)))

(defn- data-display [position anchor]
  (let [fields (mapv v2000-coordinate position)]
    (when-not (every? some? fields)
      (throw (ex-info "The MOL data label is outside the supported display coordinate range" {})))
    (str (apply str fields) (if anchor "    DR" "    DA") "    ALL  1       5")))

(defn- v2000-data-lines [id {:keys [data-field data-position data-lines data-anchor]}]
  (when data-field
    (let [prefix (str (.padStart (str id) 4 " ") " ")]
      (concat [(str "M  SDT" prefix (.padEnd data-field 30 " ") "T")]
              (when data-position [(str "M  SDD" prefix (data-display data-position data-anchor))])
              (mapcat (fn [row]
                        (let [parts (mapv #(apply str %) (partition-all 69 row))]
                          (concat (map #(str "M  SCD" prefix %) (butlast parts))
                                  [(str "M  SED" prefix (last parts))])))
                      data-lines)))))

(defn rescale-coordinates [group factor]
  (if (= factor 1) group
    (let [point #(mapv (partial * factor) %)]
      (cond-> group
        (:vectors group) (update :vectors update-vals point)
        (:data-position group) (update :data-position point)
        (:brackets group) (update :brackets #(mapv (fn [bracket] (mapv point bracket)) %))))))

(defn- group-atom-indices [{:keys [atoms data-anchor]} atom-ids]
  (let [ordered (sort (map atom-ids atoms))]
    (if-let [anchor (when data-anchor (atom-ids data-anchor))]
      (cons anchor (remove #{anchor} ordered))
      ordered)))

(defn v2000-lines [groups atom-ids bond-ids]
  (let [pad #(.padStart (str %1) %2 " ")
        indexed (map-indexed (fn [i group] [(inc i) group]) groups)
        list-lines (fn [code id values]
                     (for [entries (partition-all 15 values)]
                       (str "M  " code (pad id 4) (pad (count entries) 3) (apply str (map #(pad % 4) entries)))))]
    (when (some :generic-substituent? groups)
      (throw (ex-info "Use V3000 to retain generic substituents" {})))
    (when (some #(or (seq (:head-bonds %)) (seq (:bond-pairs %))) groups)
      (throw (ex-info "Use V3000 to retain the repeat bond correspondence" {})))
    (when (some v3000-vectors? groups)
      (throw (ex-info "Use V3000 to retain the abbreviation bond vectors" {})))
    (when (some v3000-data? groups)
      (throw (ex-info "Use V3000 to retain the MOL data label text" {})))
    (concat
     (for [batch (partition-all 8 indexed)]
       (str "M  STY" (pad (count batch) 3)
            (apply str (for [[id {:keys [type] :or {type "SUP"}}] batch] (str (pad id 4) " " type)))))
     (mapcat (fn [[id {:keys [bonds label brackets connectivity shape vectors] :as group}]]
               (concat (list-lines "SAL" id (group-atom-indices group atom-ids))
                       (list-lines "SBL" id (sort (map bond-ids bonds)))
                       (when label [(str "M  SMT" (pad id 4) " " label)])
                       (for [[bond [x y]] (sort-by (comp bond-ids key) vectors)]
                         (str "M  SBV" (pad id 4) (pad (bond-ids bond) 4) (v2000-coordinate x) (v2000-coordinate y)))
                       (when connectivity [(str "M  SCN  1" (pad id 4) " " (connection-values connectivity))])
                       (when (= :round shape) [(str "M  SBT  1" (pad id 4) "   1")])
                       (v2000-data-lines id group)
                       (for [bracket brackets]
                         (str "M  SDI" (pad id 4) "  4"
                              (apply str (map #(pad (.toFixed % 4) 10) (mapcat identity bracket)))))))
             indexed))))

(defn continued-lines [text]
  (if (<= (count text) 73)
    [(str "M  V30 " text)]
    (cons (str "M  V30 " (subs text 0 72) "-") (continued-lines (subs text 72)))))

(defn v3000-list [values]
  (str "(" (count values) " " (str/join " " values) ")"))

(defn- v3000-quoted [value]
  (str "\"" (str/replace value "\"" "\"\"") "\""))

(defn v3000-lines [groups atom-ids bond-ids]
  (when (seq groups)
    (concat ["M  V30 BEGIN SGROUP"]
            (mapcat continued-lines
                    (map-indexed
                     (fn [i {:keys [type atoms bonds label brackets connectivity shape head-bonds bond-pairs vectors
                                    data-field data-position data-lines data-anchor] :or {type "SUP"} :as group}]
                       (str (inc i) " " type " 0"
                            (when (seq atoms) (str " ATOMS=" (v3000-list (group-atom-indices group atom-ids))))
                            (when (seq bonds) (str (if (= "DAT" type) " CBONDS=" " XBONDS=")
                                                    (v3000-list (sort (map bond-ids bonds)))))
                            (when connectivity (str " CONNECT=" (connection-values connectivity)))
                            (when label (str " LABEL=" (v3000-quoted label)))
                            (when data-field (str " FIELDNAME=" (v3000-quoted data-field)))
                            (when data-position (str " FIELDDISP=" (v3000-quoted (data-display data-position data-anchor))))
                            (apply str (map #(str " FIELDDATA=" (v3000-quoted %)) data-lines))
                            (apply str (for [[bond xyz] (sort-by (comp bond-ids key) vectors)]
                                         (str " CSTATE=" (v3000-list (into [(bond-ids bond)] xyz)))))
                            (when (= :round shape) " BRKTYP=PAREN")
                            (apply str (for [[[x1 y1] [x2 y2]] brackets]
                                         (str " BRKXYZ=" (v3000-list [x1 y1 0 x2 y2 0 0 0 0]))))
                            (when (seq head-bonds) (str " XBHEAD=" (v3000-list (map bond-ids head-bonds))))
                            (when (seq bond-pairs) (str " XBCORR=" (v3000-list (map bond-ids (mapcat identity bond-pairs)))))))
                     groups))
            ["M  V30 END SGROUP"])))
