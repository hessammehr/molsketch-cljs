(ns molsketch-cljs.mol-sgroups-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.mol-sgroups :as sgroups]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def fixture "test/fixtures/transfer/ctfile-abbreviations.sdf")

(defn labels [document]
  (set (keep (fn [node] (when (:abbreviation node) (:label node))) (vals (:nodes document)))))

(deftest text-data-groups-survive-edits-selection-and-id-remapping
  (let [[ester ketone] (molfile/sdf-records (fs/readFileSync "test/fixtures/transfer/atom-data-labels.sdf" "utf8"))
        ester (chemistry/display-mol ester)
        ketone (chemistry/display-mol ketone)
        [id caption] (first (:objects ester))
        data (:mol-data caption)
        long-line (str "shift: " (apply str (repeat 70 "a")) "  next value")
        text (str long-line "\n  observed twice")
        edited (assoc-in ester [:objects id :text] text)
        [x y] (:pos caption)
        scale (molfile/scale-factor ester)
        groups (fn [document] (get-in document [:mol-source :groups]))]
    (is (= "carbonyl resonance" (:text caption)))
    (is (= [(* 1.05 scale) (* 2 scale)] [x y]))
    (is (= {:field "Assignment" :atoms #{4 6}} data))
    (is (= 2 (count (:objects ketone))))
    (is (empty? (concat (:warnings ester) (:warnings ketone))))
    (is (= data (get-in (-> edited svg/write svg/read) [:objects id :mol-data])))
    (doseq [write [molfile/write-v2000 molfile/write-v3000]]
      (let [reopened (-> edited chemistry/mol-graph write molfile/read groups first)]
        (is (= ["Assignment" [long-line "  observed twice"] [4 6]]
               ((juxt :data-field :data-lines :atoms) reopened)))))
    (let [selected (m/copy-document edited (m/molecular-items edited (set (keys (:nodes edited)))))
          [duplicated _ ids] (m/append-document ketone selected [90 0])
          copied (get-in duplicated [:objects (ids [:objects id])])
          target (ids [:nodes 4])
          fused (m/join-atoms duplicated target 2)
          deleted (m/delete-selection duplicated #{[:nodes target]})]
      (is (= text (:text copied)))
      (is (= (into #{} (map #(ids [:nodes %])) [4 6]) (get-in copied [:mol-data :atoms])))
      (is (= #{2 (ids [:nodes 6])} (get-in fused [:objects (ids [:objects id]) :mol-data :atoms])))
      (is (= text (get-in deleted [:objects (ids [:objects id]) :text])))
      (is (nil? (get-in deleted [:objects (ids [:objects id]) :mol-data])))
      (is (nil? (get-in (m/copy-document ester #{[:objects id]}) [:objects id :mol-data])))
      (is (= {"Assignment" 2 "Assignment provenance and notes" 1}
             (frequencies (map :data-field (:mol-sgroups (chemistry/mol-graph duplicated)))))))))

(deftest relative-data-labels-retain-the-first-listed-atom-as-anchor
  (let [source (fs/readFileSync "test/fixtures/transfer/relative-data-labels.sdf" "utf8")
        records (mapv chemistry/display-mol (molfile/sdf-records source))
        shift #(v/translate % [32 15])
        position (fn [document id] (get-in document [:objects id :pos]))]
    (doseq [[document anchor other offset] (map vector records [6 2] [4 1] [[0.6 2] [1.7 2]])]
      (let [[id caption] (first (sort-by key (:objects document)))
            data (:mol-data caption)
            scale (molfile/scale-factor document)
            [dx dy] offset
            expected (v/translate (get-in document [:nodes anchor :pos]) [(* dx scale) (* (- dy) scale)])
            moved (m/transform-selection document #{[:nodes anchor]} shift)
            unchanged (m/transform-selection document #{[:nodes other]} shift)
            nudged (m/transform-selection document #{[:objects id]} shift)
            graph (chemistry/mol-graph nudged)
            [group] (:mol-sgroups graph)]
        (is (empty? (:warnings document)))
        (is (= anchor (:anchor data)))
        (is (< (v/distance expected (:pos caption)) 1e-9))
        (is (= (shift expected) (position moved id) (position nudged id)))
        (is (= expected (position unchanged id)))
        (is (= data (get-in (-> moved svg/write svg/read) [:objects id :mol-data])))
        (is (= anchor (:data-anchor group)))
        (is (< (v/distance [(+ dx (/ 32 scale)) (- dy (/ 15 scale))] (:data-position group)) 1e-9))
        (doseq [write [molfile/write-v2000 molfile/write-v3000]]
          (let [raw (-> (assoc graph :mol-sgroups [group]) write molfile/read :mol-source :groups first)]
            (is (:relative? raw))
            (is (= [anchor other] (:atoms raw)))))
        (let [selected (m/copy-document document (m/molecular-items document (set (keys (:nodes document)))))
              first-molecule (-> m/blank (m/add-atom [300 300]) first)
              [combined _ ids] (m/append-document first-molecule selected [90 0])
              new-note (ids [:objects id])
              new-anchor (ids [:nodes anchor])
              shifted (m/transform-selection combined #{[:nodes new-anchor]} shift)
              deleted (m/delete-selection combined #{[:nodes new-anchor]})]
          (is (= new-anchor (get-in combined [:objects new-note :mol-data :anchor])))
          (is (= (shift (position combined new-note)) (position shifted new-note)))
          (is (= (:text caption) (get-in deleted [:objects new-note :text])))
          (is (nil? (get-in deleted [:objects new-note :mol-data]))))))))

(deftest data-labels-retain-bond-and-atom-memberships-independently
  (let [[ester ketone] (mapv chemistry/display-mol
                             (molfile/sdf-records (fs/readFileSync "test/fixtures/transfer/bond-data-labels.sdf" "utf8")))
        [id caption] (first (:objects ester))
        data (:mol-data caption)
        bond (first (:bonds data))
        combined (chemistry/combine-records [ester ketone])
        parts (chemistry/sdf-documents (chemistry/mol-graph combined))
        rebonded (-> m/blank (m/add-atom [0 0]) first (m/add-atom [14 0]) first (m/connect 1 2 {:order 2}))]
    (is (= {:field "IR band" :atoms #{} :bonds #{11}} data))
    (is (= #{:C :O} (into #{} (map #(get-in ester [:nodes % :elem])) (m/mol-data-atoms ester data))))
    (is (= ["ester carbonyl" "ketone carbonyl" "verified separately"]
           (map :text (concat (vals (:objects ester)) (map val (sort-by key (:objects ketone)))))))
    (is (= [0 2 1] (map #(count (get-in % [:mol-data :atoms]))
                       (concat [caption] (map val (sort-by key (:objects ketone)))))))
    (is (every? #(= 1 (count (get-in % [:mol-data :bonds]))) (vals (:objects ketone))))
    (is (empty? (:warnings combined)))
    (is (= [1 2] (mapv #(count (:mol-sgroups %)) parts)))
    (is (= data (get-in (-> ester svg/write svg/read) [:objects id :mol-data])))
    (let [source (-> combined chemistry/mol-graph molfile/write-v3000
                     (str/replace-first "    DA" "    AR"))
          opened (chemistry/read-mol source)
          warning (first (filter #(= :unsupported-mol (:kind %)) (:warnings opened)))]
      (is (= #{"ketone carbonyl" "verified separately"} (set (map :text (vals (:objects opened))))))
      (is (seq (:items warning)) "The unsupported bond-only label is scoped to its own molecule")
      (is (= source (chemistry/write-mol opened))))
    (doseq [write [molfile/write-v2000 molfile/write-v3000]]
      (let [restored (-> ester chemistry/mol-graph write chemistry/read-mol)]
        (is (= [data] (mapv :mol-data (vals (:objects restored)))))))
    (let [selected (m/copy-document ester #{[:bonds bond]})
          [added _ ids] (m/append-document rebonded selected [35 0])
          [a b] (m/ends (get-in ester [:bonds bond]))
          shared (ids [:bonds bond])
          note (ids [:objects id])
          joined (m/merge-atom-pairs added {(ids [:nodes a]) 1 (ids [:nodes b]) 2} {shared 3})
          removed (m/delete-selection added #{[:bonds shared]})]
      (is (= {:nodes #{a b} :bonds #{bond}}
             {:nodes (set (keys (:nodes selected))) :bonds (set (keys (:bonds selected)))}))
      (is (= #{shared} (get-in added [:objects note :mol-data :bonds])))
      (is (= #{3} (get-in joined [:objects note :mol-data :bonds])))
      (is (= "ester carbonyl" (get-in removed [:objects note :text])))
      (is (nil? (get-in removed [:objects note :mol-data])))
      (is (nil? (get-in (m/copy-document ester #{[:objects id]}) [:objects id :mol-data]))))
    (let [graph (dissoc (chemistry/mol-graph combined) :records)
          bonds (into #{} (mapcat :bonds) (:mol-sgroups graph))
          pooled {:type "DAT" :atoms #{} :bonds bonds :data-field "Comparison" :data-lines ["two bands"]}
          [only & other] (chemistry/sdf-documents (assoc graph :mol-sgroups [pooled]))]
      (is (= 2 (count bonds)))
      (is (empty? other))
      (is (= [pooled] (:mol-sgroups only)))
      (is (= 12 (count (:bonds only)))))))

(deftest mixed-groups-keep-independent-abbreviations-and-the-original-file
  (doseq [[version label chloride field overlap] [["2000" "Boc" 14 "M  SAL   2  1  14" "M  SAL   2  1   1"]
                                                ["3000" "OCH2CH2O" 7 "ATOMS=(1 7)" "ATOMS=(1 2)"]]
          :let [source (fs/readFileSync (str "test/fixtures/transfer/mixed-v" version "-groups.mol") "utf8")
                document (chemistry/read-mol source)
                unsupported (first (filter #(= :unsupported-mol (:kind %)) (:warnings document)))
                valid-atoms (into #{} (remove #{chloride}) (keys (:nodes document)))
                selection (m/molecular-items document valid-atoms)
                selected (m/selected-document document selection)
                moved (m/transform-selection document selection #(v/translate % [10 0]))]]
    (is (= #{label} (labels document)))
    (is (= #{[:nodes chloride]} (:items unsupported)))
    (is (= source (chemistry/write-mol document)))
    (is (= #{label} (labels (-> document svg/write svg/read))))
    (is (= #{label} (labels (-> selected chemistry/write-mol chemistry/read-mol))))
    (is (= #{label} (labels (-> selected chemistry/write-sdf molfile/sdf-records first chemistry/display-mol))))
    (is (empty? (filter #(= :unsupported-mol (:kind %)) (:warnings selected))))
    (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol moved)))
    (is (empty? (labels (chemistry/read-mol (str/replace source field overlap)))))))

(deftest linked-components-share-unsupported-group-scope
  (let [graph (->> (fs/readFileSync fixture "utf8") molfile/sdf-records (mapv chemistry/display-mol)
                   chemistry/combine-records chemistry/mol-graph)
        [left right] (m/components graph)
        ends #(sort (filter (fn [id] (= 1 (count (m/neighbours graph id)))) %))
        [a b] (ends left)
        [c d] (ends right)
        unsupported {:type "DAT" :atoms [a]}
        shared {:type "SRU" :atoms [b c]}
        other {:type "SUP" :label "OMe" :atoms [d]}
        {:keys [groups affected unsupported?]} (sgroups/supported-groups graph [unsupported shared other])]
    (is (= [shared other] (:groups (sgroups/supported-groups graph [shared other]))))
    (is unsupported?)
    (is (empty? groups))
    (is (= (set (keys (:nodes graph))) affected))))

(deftest a-display-failure-keeps-all-groups-on-that-molecule-expanded
  (let [members (->> (fs/readFileSync fixture "utf8") molfile/sdf-records (mapv chemistry/display-mol))
        graph (-> members chemistry/combine-records chemistry/mol-graph)
        [boc linker] (:mol-sgroups graph)
        boc-atoms (set (:atoms boc))
        mapped (apply min boc-atoms)
        same (m/component graph mapped)
        acid (first (for [carbon (sort same)
                          :let [oxygens (filter #(= :O (get-in graph [:nodes % :elem])) (m/neighbours graph carbon))]
                          :when (and (not (boc-atoms carbon)) (= 2 (count oxygens)))]
                      (into #{carbon} oxygens)))
        acid-group {:type "SUP" :atoms acid :label "COOH"}
        source (-> graph (assoc-in [:nodes mapped :atom-map] 35)
                   (assoc :mol-sgroups [acid-group boc linker]) molfile/write-v3000)
        displayed (chemistry/read-mol source)
        unknown (first (filter #(= :unsupported-mol (:kind %)) (:warnings displayed)))]
    (is (seq acid))
    (is (= #{"OCH2CH2O"} (labels displayed)))
    (is (seq (:items unknown)))
    (is (= 35 (some :atom-map (vals (:nodes displayed)))))
    (is (= source (chemistry/write-mol displayed)))))

(deftest grouped-sdf-preserves-labels-chemistry-and-record-data
  (async done
    (let [text (fs/readFileSync fixture "utf8")
          [boc linker] (molfile/sdf-records text)
          boc-text (str (get-in boc [:mol-source :text]) "\n")
          expected "COCCOC.C[C@H](NC(=O)OC(C)(C)C)C(=O)O"]
      (-> (js/Promise.all #js [(transfer/read-text boc-text "boc.mol") (transfer/read-text text fixture)])
          (.then (fn [[single document]]
                   (let [moved (m/transform-selection document #{} #(v/translate % [35 25]))
                         sdf (chemistry/write-sdf moved)
                         rows (molfile/sdf-records sdf)
                         reopened (chemistry/combine-records (mapv chemistry/display-mol rows))
                         expanded (abbreviations/expand-all document)
                         xml (cdxml/read (cdxml/write moved))]
                     (is (= boc-text (chemistry/write-mol single)))
                     (is (= 7 (count (get-in single [:nodes 6 :abbreviation :nodes]))))
                     (is (= #{"Boc" "OCH2CH2O"} (labels document) (labels reopened) (labels xml)))
                     (is (= 2 (count (get-in (chemistry/display-mol linker) [:nodes 2 :abbreviation :ports]))))
                     (is (= 19 (count (:nodes expanded))))
                     (is (= ["N-Boc-L-alanine" "Ethylene glycol linker"] (mapv :name rows)))
                     (is (= ["Boc amino acid" "Two attachments"] (mapv #(get-in % [:properties "sample"]) rows)))
                     (is (= [1 0] (mapv :mol-chiral rows)))
                     (is (= document (svg/read (svg/write document))))
                     (js/Promise.all (into-array (map chemistry/write-smiles [document moved reopened expanded xml]))))))
          (.then (fn [results] (is (every? #{expected} (array-seq results))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest v3000-sgroup-uses-bond-ids-and-preserves-expanded-coordinates
  (let [[_ linker] (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        text (-> (get-in linker [:mol-source :text])
                 (str/replace #"(?m)^M  V30 1 1 1 2$" "M  V30 70 1 1 2")
                 (str/replace "XBONDS=(2 1 5)" "XBONDS=(2 70 5)")
                 (str/replace "CSTATE=(4 1 " "CSTATE=(4 70 "))
        original (molfile/read text)
        display (chemistry/read-mol text)
        expanded (abbreviations/expand-all display)
        axis (fn [mol] (sort (map :pos (vals (:nodes mol)))))
        normalized (chemistry/normalize-display original (get-in m/blank [:style :bond-length]))
        edited (assoc-in display [:nodes (first (abbreviations/expandable-ids display (m/all-items display))) :label]
                         "Ethylene glycol linker (two attachments)")
        output (molfile/write-v3000 (chemistry/mol-graph edited))
        restored (chemistry/read-mol output)]
    (is (= [:mol-sgroup-label-placement] (mapv :kind (:warnings display))))
    (is (= #{"OCH2CH2O"} (labels display)))
    (is (= text (chemistry/write-mol display)))
    (is (= 6 (count (axis normalized)) (count (axis expanded))))
    (is (every? #(< % 1e-6) (map v/distance (axis normalized) (axis expanded))))
    (is (every? #(<= (count %) 80) (filter #(str/starts-with? % "M  V30 ") (str/split-lines output))))
    (is (= #{"Ethylene glycol linker (two attachments)"} (labels restored)))))

(deftest malformed-superatom-keeps-its-full-table
  (let [text (get-in (first (molfile/sdf-records (fs/readFileSync fixture "utf8"))) [:mol-source :text])]
    (doseq [source [(str/replace text "M  SBL   1  1   7" "M  SBL   1  1   4")
                    (str/replace text "M  STY  1   1 SUP" "M  STY  1   1 SRU")
                    (str/replace text "M  SAL   1  7" "M  SAL   1  8")]]
      (let [document (chemistry/read-mol source)]
        (is (= 13 (count (:nodes document))))
        (is (empty? (labels document)))
        (is (= [:unsupported-mol] (mapv :kind (:warnings document))))
        (is (= source (molfile/write document)))
        (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol document)))))))

(defn- attachment-vectors [document]
  (into {} (for [{:keys [atoms label vectors]} (get-in document [:mol-source :groups])
                 [bond xyz] vectors
                 :let [outer (first (remove (set atoms) (get-in document [:bonds bond :ends])))]]
             [[label (get-in document [:nodes outer :isotope])] xyz])))

(defn- check-vectors [before after transform]
  (is (= (set (keys before)) (set (keys after))))
  (doseq [[side xyz] before]
    (let [result (after side)]
      (is (and (= 3 (count result)) (every? #(< (abs %) 1e-8) (map - (transform xyz) result))) (str side)))))

(deftest abbreviation-vectors-follow-their-attachments-through-edits
  (let [[boc linker] (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        linker-text (str/replace (get-in linker [:mol-source :text]) #"(?m)^M  V30 6 C .+$" #(str % " MASS=13"))
        boc-text (get-in boc [:mol-source :text])
        [boc linker :as documents] (mapv chemistry/read-mol [boc-text linker-text])
        combined (chemistry/combine-records documents)]
    (is (= boc-text (chemistry/write-mol boc)))
    (is (= linker-text (chemistry/write-mol linker)))
    (doseq [[doc expected] [[boc {["Boc" nil] [1.125 -0.875 0]}]
                            [linker {["OCH2CH2O" nil] [1.25 0.5 0.125] ["OCH2CH2O" 13] [-2.5 -0.75 0]}]]]
      (let [selection (m/all-items doc)
            [link] (abbreviations/expandable-ids doc selection)
            moved (m/transform-selection doc selection #(v/translate % [3 4]))
            turned (arrange/rotate moved selection 90 [0 0])
            reflected (arrange/reflect doc selection :x)
            scaled (arrange/scale doc selection 2 [0 0])]
        (doseq [[drawing transform] [[moved identity] [turned (fn [[x y z]] [(- y) x z])]
                                     [reflected (fn [[x y z]] [(- x) y z])] [scaled #(mapv (partial * 2) %)]]]
          (let [restored (svg/read (svg/write drawing))
                rewritten (molfile/read (chemistry/write-mol restored))]
            (is (seq (get-in restored [:nodes link :abbreviation :mol-display-vectors])))
            (is (= (:mol-version doc) (:mol-version rewritten)))
            (is (empty? (chemistry/mol-warnings drawing :mol)))
            (check-vectors expected (attachment-vectors rewritten) transform)))))
    (doseq [drawing [combined (templates/match-import-style (assoc-in m/blank [:style :bond-length] 23) combined)]]
      (let [[boc linker] (molfile/sdf-records (chemistry/write-sdf drawing))]
        (check-vectors {["Boc" nil] [1.125 -0.875 0]} (attachment-vectors boc) identity)
        (check-vectors {["OCH2CH2O" nil] [1.25 0.5 0.125] ["OCH2CH2O" 13] [-2.5 -0.75 0]}
                       (attachment-vectors linker) identity)))))

(deftest abbreviation-vector-validation
  (let [[_ linker] (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        text (get-in linker [:mol-source :text])]
    (doseq [bad ["CSTATE=(4 5 1.25 0.5 0.125)" "CSTATE=(4 2 1.25 0.5 0.125)"
                 "CSTATE=(4 88 1.25 0.5 0.125)" "CSTATE=(4 1 1.25 0.5 NaN)"]]
      (let [source (str/replace text "CSTATE=(4 1 1.25 0.5 0.125)" bad)
            document (chemistry/read-mol source)]
        (is (empty? (labels document)))
        (is (= [:unsupported-mol] (mapv :kind (:warnings document))))
        (is (= source (molfile/write document)))))))

(deftest abbreviation-vectors-use-fixed-width-fields-or-promote-to-v3000
  (let [[source] (molfile/sdf-records (fs/readFileSync fixture "utf8"))
        graph (chemistry/mol-graph (chemistry/display-mol source))
        bond (first (get-in graph [:mol-sgroups 0 :bonds]))
        path [:mol-sgroups 0 :vectors bond]
        wide [-9999.9999 99999.9999 0]
        written (molfile/write (assoc-in graph path wide))]
    (is (str/includes? written "V2000"))
    (is (= {["Boc" nil] wide} (attachment-vectors (molfile/read written))))
    (doseq [vector [[-10000 0 0] [1.12345678 -0.875 0] [0 1 0.125]]]
      (let [graph (assoc-in graph path vector)
            text (molfile/write graph)]
        (is (str/includes? text "V3000"))
        (is (= {["Boc" nil] vector} (attachment-vectors (molfile/read text))))
        (is (thrown-with-msg? js/Error #"Use V3000 to retain the abbreviation bond vectors"
                              (molfile/write-v2000 graph)))))))
