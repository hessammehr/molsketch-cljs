(ns molsketch-cljs.formats.rxn
  "MDL reaction files contain connection tables and map numbers for one step."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-smiles :as smiles]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(defn- require! [condition message]
  (when-not condition (throw (ex-info message {}))))

(defn- counts [fields]
  (require! (and (<= 2 (count fields) 3) (every? #(re-matches #"[0-9]+" %) fields))
            "Invalid RXN participant counts")
  (let [[left right agents] (mapv js/Number fields)]
    (require! (and (pos? (+ left right)) (every? js/Number.isSafeInteger [left right (or agents 0)]))
              "An RXN file needs at least one reactant or product")
    [left right (or agents 0)]))

(defn- read-v2000 [[line & body]]
  (let [line (str/trimr (or line ""))
        _ (require! (#{6 9} (count line)) "Invalid V2000 RXN counts line")
        [left right agents] (counts (mapv #(str/trim (apply str %)) (partition 3 line)))
        [prefix & records] (str/split (str/join "\n" body) #"(?m)^\$MOL[ \t]*\n" -1)]
    (require! (and (str/blank? prefix) (= (+ left right agents) (count records))
                   (every? #(re-find #"(?m)^M  END[ \t]*$" %) records))
              "RXN participant counts do not match the molecule records")
    (let [[reactants rest] (split-at left records)
          [products reagents] (split-at right rest)]
      [reactants products reagents])))

(defn- take-block [lines marker]
  (let [end (str "END " marker)
        [body tail] (split-with (complement #{end}) (next lines))]
    (require! (and (= (first lines) (str "BEGIN " marker)) (seq tail)) (str "Invalid RXN " marker " block"))
    [body (next tail)]))

(defn- v3000-molecules [lines]
  (loop [records [] remaining lines]
    (if (empty? remaining) records
      (let [[body tail] (take-block remaining "CTAB")]
        (recur (conj records (str/join "\n" (concat [" " "  molsketch        2D" ""
                                                       "  0  0  0     0  0            999 V3000"]
                                                      (map #(str "M  V30 " %) (concat ["BEGIN CTAB"] body ["END CTAB"]))
                                                      ["M  END" ""]))) tail)))))

(defn- read-v3000 [lines]
  (require! (every? #(or (str/blank? %) (= "M  END" (str/trim %)) (str/starts-with? % "M  V30 ")) lines)
            "Unexpected content in the V3000 RXN records")
  (let [[line & body] (map str/trim (molfile/v3000-lines lines))
        _ (require! (and line (str/starts-with? line "COUNTS ")) "Missing V3000 RXN counts line")
        sizes (counts (str/split (subs line 7) #"\s+"))
        [groups tail] (reduce
                        (fn [[groups remaining] tags]
                          (let [tag (some #(when (= (first remaining) (str "BEGIN " %)) %) tags)]
                            (if tag
                              (let [[records tail] (take-block remaining tag)]
                                [(conj groups (v3000-molecules records)) tail])
                              [(conj groups []) remaining]))) [[] body]
                        [["REACTANT"] ["PRODUCT"] ["REAGENT" "AGENT"]])]
    (require! (and (empty? tail) (= sizes (mapv count groups)))
              "RXN participant counts or role blocks are unsupported or incomplete")
    groups))

(defn- reaction-centre-data? [text]
  (or (re-find #"\b(?:RXCTR|INVRET|EXACHG|STBOX|COMMENTS|NAME)=" text)
      (let [[_ _ _ header & records] (str/split-lines text)]
        (when (str/includes? (or header "") "V2000")
          (let [[atoms bonds] (map #(molfile/field header % (+ % 3)) [0 3])
                entries (split-at atoms records)]
            (or (some #(or (not= 0 (molfile/field % 63 66)) (not= 0 (molfile/field % 66 69))) (first entries))
                (some #(not= 0 (molfile/field % 18 21)) (take bonds (second entries)))))))))

(defn- read-tables [text]
  (let [[signature title _ comment & body] (str/split (str/replace (str/replace text #"^\uFEFF" "") #"\r\n?" "\n") #"\n" -1)
        version (str/trim signature)]
    (require! (#{"$RXN" "$RXN V3000"} version) "Expected an MDL RXN file")
    {:header {:name (str/trim title) :comment (str/trim comment)}
     :version (if (= version "$RXN V3000") :v3000 :v2000)
     :tables ((if (= version "$RXN V3000") read-v3000 read-v2000) body)}))

(defn- length-scale [documents length]
  (let [values (sort (for [document documents [_ bond] (:bonds document)
                           :let [distance (apply v/distance (map #(get-in document [:nodes % :pos]) (m/ends bond)))]
                           :when (> distance 1e-6)] distance))
        n (count values)]
    (if (pos? n)
      (/ length (* 0.5 (+ (nth values (quot n 2)) (nth values (quot (dec n) 2))))) 1)))

(defn- role-drawing [parts scale]
  (when (seq parts)
    (reduce (fn [[canvas groups] raw]
              (let [length (* scale (or (m/median-bond-length raw) (:bond-length m/default-style)))
                    document (chemistry/display-mol raw length)
                    [canvas _ ids] (m/append-document canvas document [0 0])]
                [canvas (conj groups (into #{} (map #(ids [:nodes %])) (keys (:nodes document))))]))
            [m/blank []] parts)))

(defn read [text style]
  (let [{:keys [header version tables]} (read-tables text)
        parts (mapv #(mapv molfile/read %) tables)
        _ (require! (every? #(seq (:nodes %)) (mapcat identity parts)) "An empty RXN participant is unsupported")
        scale (length-scale (mapcat identity parts) (:bond-length style (:bond-length m/default-style)))
        [left right agents] (mapv #(role-drawing % scale) parts)
        document (smiles/reaction-drawing (mapv first [left agents right]) style (mapv second [left agents right]))]
    (cond-> (m/map-scheme-steps document #(assoc % :rxn-header header :rxn-version version :follow-participants? true))
      (some reaction-centre-data? (mapcat identity tables))
      (update :warnings (fnil conj [])
              {:kind :rxn-annotation :message "RXN reaction-centre flags and reagent annotations are not editable and are omitted on export."}))))

(defn- participants [document step]
  (let [[left right :as sides] (reactions/atom-roles step)
        agents (map :atoms (mapcat step m/reaction-condition-roles))
        agents (into [] (comp (filter seq) (remove #(some (set/union left right) %)) (distinct)) agents)
        numbers (smiles/step-numbers document sides (reactions/mapped-pairs step))]
    (mapv (fn [groups]
            (mapv (fn [ids]
                    (let [ids (set ids)
                          record (some #(when (= ids (:nodes %)) %) (m/drawing-records document))]
                      (-> (smiles/molecule-doc document ids)
                          (assoc :mol-chiral (m/component-chiral-flag document ids) :name (or (:name record) ""))
                          (update :nodes (fn [nodes]
                                           (reduce-kv (fn [result id node]
                                                        (assoc result id (cond
                                                                           (numbers id) (assoc node :atom-map (numbers id))
                                                                           (or (left id) (right id)) (dissoc node :atom-map)
                                                                           :else node))) {} nodes))))))
                  groups))
          [(:reactants step) (:products step) agents])))

(defn- header-line [text]
  (str/replace (or text "") #"[\r\n]" " "))

(defn- ctab [document]
  (let [lines (str/split-lines (molfile/write-v3000 document))]
    (take-while (complement #{"M  END"}) (drop 4 lines))))

(defn- encode [groups {:keys [name comment]} v3000?]
  (let [sizes (mapv count groups)
        sizes (if (zero? (peek sizes)) (pop sizes) sizes)
        header [(if v3000? "$RXN V3000" "$RXN") (header-line name) "  molsketch" (header-line comment)]]
    (str/join "\n"
              (if v3000?
                (concat header [(str "M  V30 COUNTS " (str/join " " sizes))]
                        (mapcat (fn [tag documents]
                                  (when (seq documents)
                                    (concat [(str "M  V30 BEGIN " tag)] (mapcat ctab documents) [(str "M  V30 END " tag)])))
                                ;; AGENT is the spelling read by both RDKit and ChemDraw.
                                ["REACTANT" "PRODUCT" "AGENT"] groups)
                        ["M  END" ""])
                (concat header [(apply str (map #(molfile/pad % 3) sizes))]
                        (mapcat (fn [document] ["$MOL" (str/trimr (molfile/write-v2000 document))])
                                (mapcat identity groups)) [""])))))

(defn write [document]
  (let [[step & more] (smiles/steps document)]
    (require! step "Link a reaction step before saving RXN")
    (require! (not more) "RXN holds one step. Select a step and use Save selection as RXN.")
    (when-let [error (reactions/step-error document step)] (throw (ex-info error {})))
    (let [groups (participants document step)
          parts (vec (mapcat identity groups))
          covered (set (mapcat #(keys (:nodes %)) parts))
          sizes (mapv count groups)
          graphs (mapv chemistry/mol-graph parts)
          warnings (into ["RXN retains molecular coordinates and atom maps. Arrows, separators and condition text are regenerated or omitted."]
                         (distinct (mapcat #(chemistry/mol-warnings % :mol) parts)))]
      (require! (every? (fn [group]
                         (some #(set/subset? group (set (keys (:nodes %)))) parts))
                       (m/correlated-stereo-groups document))
                "RXN cannot retain enhanced stereo groups that span participants. Use CDXML.")
      (-> (js/Promise.all (into-array (map #(chemistry/retain-legacy-stereo % :mol) graphs)))
          (.then #(chemistry/prepare-ctfile-graphs (vec %)))
          (.then (fn [prepared]
                   (let [v3000? (or (= :v3000 (:rxn-version step)) (some #(> % 999) sizes)
                                   (some molfile/v3000-required? prepared))
                         [left rest] (split-at (first sizes) prepared)
                         [right agents] (split-at (second sizes) rest)]
                     {:text (encode [left right agents] (:rxn-header step) v3000?)
                      :warnings (cond-> warnings
                                  (not= covered (set (keys (:nodes document))))
                                  (conj "Unassigned molecules were omitted from the RXN step."))})))))))
