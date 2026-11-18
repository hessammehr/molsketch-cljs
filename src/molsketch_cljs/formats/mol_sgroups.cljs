(ns molsketch-cljs.formats.mol-sgroups
  "CTfile abbreviation groups whose complete graphs are in the connection table."
  (:require [clojure.string :as str]))

(defn tokens [text] (str/split (str/trim text) #"\s+"))

(defn counted [width [size & values]]
  (when (and size (re-matches #"\d+" size) (= (* width (js/Number size)) (count values)))
    (vec values)))

(defn indices [values]
  (when (and (some? values) (every? #(re-matches #"[1-9]\d*" %) values))
    (mapv js/Number values)))

(defn v2000-entry [groups line]
  (let [[_ kind value] (re-matches #"M  (S[A-Z]{2})\s+(.*)" line)]
    (case kind
      "STY" (when-let [entries (counted 2 (tokens value))]
              (reduce (fn [result [id type]]
                        (when-let [[id] (and result (indices [id]))]
                          (when-not (get-in result [id :type])
                            (assoc-in result [id :type] type))))
                      groups (partition 2 entries)))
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
  (let [lines (filter #(re-find #"^M  S[A-Z]{2}\b" %) (take-while #(not (str/starts-with? % "M  END")) tail))]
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

(defn v3000-entry [line]
  (when-let [[_ id type fields] (re-matches #"([1-9]\d*)\s+([A-Z]+)\s+\d+\s+(.+)" (str/trim line))]
    (let [fields (str " " fields)
          attributes (re-seq v3000-attribute fields)]
      (when (= fields (apply str (map first attributes)))
        (reduce (fn [group [_ key value]]
                  (when group
                    (let [property ({"ATOMS" :atoms "XBONDS" :bonds "LABEL" :label} key)
                          list (when (str/starts-with? value "(") (tokens (subs value 1 (dec (count value)))))]
                      (cond
                        (and property (not (contains? group property)))
                        (when-let [parsed (if (= property :label)
                                           (when-not list (v3000-label value))
                                           (indices (counted 1 list)))]
                          (assoc group property parsed))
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
                (:vectors group) (update :vectors #(mapv bond-ids %))))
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
       (every? (fn [{:keys [type atoms bonds vectors label]}]
                 (let [ids (set atoms) crossing (crossing-bonds document ids)]
                   (and (= "SUP" type) (seq ids) (every? (:nodes document) ids)
                        (display-label? label)
                        (or (nil? bonds) (and (= (count bonds) (count crossing)) (= (set bonds) crossing)))
                        (every? crossing vectors))))
               groups)))

(defn v2000-lines [groups atom-ids bond-ids]
  (let [pad #(.padStart (str %1) %2 " ")
        indexed (map-indexed (fn [i group] [(inc i) group]) groups)
        list-lines (fn [code id values]
                     (for [entries (partition-all 15 values)]
                       (str "M  " code (pad id 4) (pad (count entries) 3) (apply str (map #(pad % 4) entries)))))]
    (concat
     (for [batch (partition-all 8 indexed)]
       (str "M  STY" (pad (count batch) 3) (apply str (for [[id] batch] (str (pad id 4) " SUP")))))
     (mapcat (fn [[id {:keys [atoms bonds label]}]]
               (concat (list-lines "SAL" id (sort (map atom-ids atoms)))
                       (list-lines "SBL" id (sort (map bond-ids bonds)))
                       [(str "M  SMT" (pad id 4) " " label)]))
             indexed))))

(defn continued-lines [text]
  (if (<= (count text) 73)
    [(str "M  V30 " text)]
    (cons (str "M  V30 " (subs text 0 72) "-") (continued-lines (subs text 72)))))

(defn v3000-lines [groups atom-ids bond-ids]
  (when (seq groups)
    (let [list-field (fn [values] (str "(" (count values) " " (str/join " " (sort values)) ")"))]
      (concat ["M  V30 BEGIN SGROUP"]
              (mapcat continued-lines
                      (map-indexed (fn [i {:keys [atoms bonds label]}]
                                     (str (inc i) " SUP 0 ATOMS=" (list-field (map atom-ids atoms))
                                          (when (seq bonds) (str " XBONDS=" (list-field (map bond-ids bonds))))
                                          " LABEL=\"" (str/replace label "\"" "\"\"") "\""))
                                   groups))
              ["M  V30 END SGROUP"]))))
