(ns molsketch-cljs.formats.mol-sgroups
  "Read and write the supported CTfile abbreviation and repeat-unit records."
  (:require [clojure.string :as str]))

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
      "SBV" (let [[id bond & vector] (tokens value)]
              (when-let [[id bond] (and (<= 2 (count vector) 3)
                                        (every? #(js/Number.isFinite (js/Number %)) vector)
                                        (indices [id bond]))]
                (update-in groups [id :vectors] (fnil conj []) bond)))
      nil)))

(defn read-v2000 [tail atom-count]
  (let [lines (filter #(re-find #"^M  (?:S[A-Z]{2}|CRS)\b" %) (take-while #(not (str/starts-with? % "M  END")) tail))]
    (when-let [groups (reduce (fn [groups line] (when groups (v2000-entry groups line))) {} lines)]
      (mapv (fn [[_ group]]
              (cond-> group
                (:bonds group) (update :bonds #(mapv (partial + atom-count) %))
                (:vectors group) (update :vectors #(mapv (partial + atom-count) %))))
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

(defn v3000-entry [line]
  (when-let [[_ id type fields] (re-matches #"([1-9]\d*)\s+([A-Z]+)\s+\d+\s+(.+)" (str/trim line))]
    (let [fields (str " " fields)
          attributes (re-seq v3000-attribute fields)]
      (when (= fields (apply str (map first attributes)))
        (reduce (fn [group [_ key value]]
                  (when group
                    (let [property ({"ATOMS" :atoms "XBONDS" :bonds "LABEL" :label "CONNECT" :connectivity
                                     "BRKTYP" :shape "XBHEAD" :head-bonds "XBCORR" :bond-pairs} key)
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
                        (= key "BRKXYZ")
                        (when-let [bracket (v3000-bracket list)]
                          (update group :brackets (fnil conj []) bracket))
                        (= key "CSTATE")
                        (when-let [[bond & xyz] (counted 1 list)]
                          (when-let [[bond] (and (= 3 (count xyz))
                                                (every? #(js/Number.isFinite (js/Number %)) xyz)
                                                (indices [bond]))]
                            (update group :vectors (fnil conj []) bond)))
                        :else nil))))
                {:id (js/Number id) :type type} attributes)))))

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
                (:vectors group) (update :vectors #(mapv bond-ids %))
                (:head-bonds group) (update :head-bonds #(mapv bond-ids %))
                (:bond-pairs group) (update :bond-pairs #(mapv (fn [pair] (mapv bond-ids pair)) %))))
            groups))))

(defn crossing-bonds [document atoms]
  (into #{} (keep (fn [[id {:keys [nodes]}]]
                   (when (= 1 (count (filter atoms nodes))) id))) (:bonds document)))

(defn display-label? [label]
  (and (string? label) (seq (str/trim label)) (<= (count label) 40)
       (not (re-find #"[\r\n\t]" label))))

(defn supported? [document groups]
  (and groups
       (let [members (mapcat :atoms groups)] (= (count members) (count (set members))))
       (every? (fn [{:keys [type atoms bonds vectors label brackets connectivity shape head-bonds bond-pairs]}]
                 (let [ids (set atoms) crossing (crossing-bonds document ids)]
                   (and (seq ids) (every? (:nodes document) ids)
                        (or (nil? bonds) (and (= (count bonds) (count crossing)) (= (set bonds) crossing)))
                        (case type
                          "SUP" (and (display-label? label) (every? crossing vectors)
                                     (not-any? some? [brackets connectivity shape head-bonds bond-pairs]))
                          "SRU" (and (<= 2 (count crossing)) (nil? vectors)
                                     (or (nil? label) (display-label? label))
                                     (or (nil? brackets) (= 2 (count brackets)))
                                     (every? crossing head-bonds) (= (count head-bonds) (count (set head-bonds)))
                                     (every? crossing (mapcat identity bond-pairs))
                                     (= (* 2 (count bond-pairs)) (count (set (mapcat identity bond-pairs)))))
                          false))))
               groups)))

(defn v2000-lines [groups atom-ids bond-ids]
  (let [pad #(.padStart (str %1) %2 " ")
        indexed (map-indexed (fn [i group] [(inc i) group]) groups)
        list-lines (fn [code id values]
                     (for [entries (partition-all 15 values)]
                       (str "M  " code (pad id 4) (pad (count entries) 3) (apply str (map #(pad % 4) entries)))))]
    (when (some #(or (seq (:head-bonds %)) (seq (:bond-pairs %))) groups)
      (throw (ex-info "Use V3000 to retain the repeat bond correspondence" {})))
    (concat
     (for [batch (partition-all 8 indexed)]
       (str "M  STY" (pad (count batch) 3)
            (apply str (for [[id {:keys [type] :or {type "SUP"}}] batch] (str (pad id 4) " " type)))))
     (mapcat (fn [[id {:keys [atoms bonds label brackets connectivity shape]}]]
               (concat (list-lines "SAL" id (sort (map atom-ids atoms)))
                       (list-lines "SBL" id (sort (map bond-ids bonds)))
                       (when label [(str "M  SMT" (pad id 4) " " label)])
                       (when connectivity [(str "M  SCN  1" (pad id 4) " " (connection-values connectivity))])
                       (when (= :round shape) [(str "M  SBT  1" (pad id 4) "   1")])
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

(defn v3000-lines [groups atom-ids bond-ids]
  (when (seq groups)
    (concat ["M  V30 BEGIN SGROUP"]
            (mapcat continued-lines
                    (map-indexed
                     (fn [i {:keys [type atoms bonds label brackets connectivity shape head-bonds bond-pairs] :or {type "SUP"}}]
                       (str (inc i) " " type " 0 ATOMS=" (v3000-list (sort (map atom-ids atoms)))
                            (when (seq bonds) (str " XBONDS=" (v3000-list (sort (map bond-ids bonds)))))
                            (when connectivity (str " CONNECT=" (connection-values connectivity)))
                            (when label (str " LABEL=\"" (str/replace label "\"" "\"\"") "\""))
                            (when (= :round shape) " BRKTYP=PAREN")
                            (apply str (for [[[x1 y1] [x2 y2]] brackets]
                                         (str " BRKXYZ=" (v3000-list [x1 y1 0 x2 y2 0 0 0 0]))))
                            (when (seq head-bonds) (str " XBHEAD=" (v3000-list (map bond-ids head-bonds))))
                            (when (seq bond-pairs) (str " XBCORR=" (v3000-list (map bond-ids (mapcat identity bond-pairs)))))))
                     groups))
            ["M  V30 END SGROUP"])))
