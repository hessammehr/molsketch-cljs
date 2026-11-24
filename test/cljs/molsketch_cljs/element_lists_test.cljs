(ns molsketch-cljs.element-lists-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as cdx-text]
            [molsketch-cljs.formats.cdxml-schema :as schema]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            ["fs" :as fs]))

(defn fixture []
  (fs/readFileSync "test/fixtures/transfer/atom-lists.mol" "utf8"))

(defn lists [document]
  (into #{} (keep :element-list) (vals (:nodes document))))

(deftest wide-element-lists-display-a-short-complement-without-changing-the-query
  (let [query (atoms/element-list (remove #{:N :O} (rest atoms/elements)) false)
        document (-> (assoc m/blank :nodes {1 {:elem :C :pos [0 0]}
                                            2 {:elem :C :pos [14.4 0] :element-list query}})
                     (m/connect 1 2))
        state (-> (editor/create document)
                  (assoc :hover [:nodes 2])
                  (editor/begin-atom-edit [14.4 0]))
        same (editor/change-atom-field state :label "NOT [N,O]")
        changed (editor/change-atom-field state :label "NOT [N,S]")
        native (cdxml/write document)]
    (is (= "NOT [N,O]" (:text (first (drawing/atom-runs document 2)))))
    (is (= "NOT [N,O]" (get-in state [:atom-edit :fields :label])))
    (is (= query (get-in same [:atom-edit :preview :nodes 2 :element-list])))
    (is (= (atoms/element-list [:N :S] true) (get-in changed [:atom-edit :preview :nodes 2 :element-list])))
    (is (= query (get-in (molfile/read (molfile/write-v3000 document)) [:nodes 2 :element-list])))
    (is (str/includes? native (atoms/element-list-text query)))
    (is (= #{query} (lists (cdxml/read native))))))

(deftest atom-unsaturation-round-trips-without-weakening-the-query
  (let [document (assoc m/blank :nodes {1 {:pos [30 65] :elem :C :unsaturation :unsaturated}})
        mode #(get-in % [:nodes 1 :unsaturation])
        v2000 (molfile/write-v2000 document)
        v3000 (molfile/write-v3000 document)
        native-xml (cdxml/write document)
        native-binary #(-> % chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (str/includes? v2000 "M  UNS  1   1   1"))
    (is (str/includes? v3000 "UNSAT=1"))
    (is (str/includes? native-xml "UnsaturatedBonds=\"MustBePresent\""))
    (doseq [readback [(chemistry/read-mol v2000) (chemistry/read-mol v3000)
                      (cdxml/read native-xml) (native-binary document)]]
      (is (= :unsaturated (mode readback)))
      (is (empty? (:warnings readback))))
    (let [readback (chemistry/read-mol v3000)
          unrestricted (update-in readback [:nodes 1] dissoc :unsaturation)]
      (is (nil? (mode (chemistry/read-mol (chemistry/write-mol unrestricted))))))
    (let [saturated (assoc-in (cdxml/read native-xml) [:nodes 1 :unsaturation] :saturated)
          cleared (update-in (cdxml/read (cdxml/write saturated)) [:nodes 1] dissoc :unsaturation)]
      (is (str/includes? (cdxml/write saturated) "UnsaturatedBonds=\"MustBeAbsent\""))
      (is (= :saturated (mode (native-binary saturated))))
      (is (nil? (mode (native-binary cleared))))
      (is (nil? (mode (cdxml/read (cdxml/write cleared)))))
      (doseq [write [molfile/write-v2000 molfile/write-v3000 chemistry/write-sdf]]
        (is (thrown-with-msg? js/Error #"cannot require saturated atoms" (write saturated)))))
    (doseq [source [(str/replace v3000 "UNSAT=1" "UNSAT=2")
                    (str/replace v2000 "M  UNS  1   1   1" "M  UNS  2   1   1")]]
      (let [unsupported (chemistry/read-mol source)]
        (is (nil? (mode unsupported)))
        (is (= :unsaturation (:feature (first (:warnings unsupported)))))))
    (is (thrown-with-msg? js/Error #"retain atom unsaturation" (chemistry/write-smiles document)))))

(deftest substitution-count-query-transfer-preserves-format-semantics
  (let [count-at #(get-in % [:nodes 1 :substitution-count])
        document (assoc m/blank :nodes {1 {:pos [15 15] :elem :C}})
        with-count #(assoc-in document [:nodes 1 :substitution-count] %)
        native-binary #(-> % chemdraw/write cdx/write cdx/read chemdraw/read)]
    (doseq [[query code] [[{:exact 0} -1] [{:exact 2} 2] [{:as-drawn true} -2] [{:minimum 6} 6]]]
      (let [v2 (molfile/write-v2000 (with-count query))
            v3 (molfile/write-v3000 (with-count query))]
        (is (str/includes? v2 (str "M  SUB  1   1" (molfile/pad code 4))))
        (is (str/includes? v3 (str "SUBST=" code)))
        (doseq [source [v2 v3]]
          (let [readback (chemistry/read-mol source)
                cleared (update-in readback [:nodes 1] dissoc :substitution-count)]
            (is (= query (count-at readback)))
            (is (empty? (:warnings readback)))
            (is (nil? (count-at (chemistry/read-mol (chemistry/write-mol cleared)))))))))
    (doseq [query [{:exact 0} {:exact 7} {:maximum 0} {:maximum 2} {:exact 3 :maximum 2}]]
      (let [xml (cdxml/read (cdxml/write (with-count query)))
            cleared (update-in xml [:nodes 1] dissoc :substitution-count)]
        (is (= query (count-at xml)))
        (is (= query (count-at (native-binary (with-count query)))))
        (is (nil? (count-at (cdxml/read (cdxml/write cleared)))))
        (is (nil? (count-at (native-binary cleared))))))
    (let [drawn (-> (with-count {:as-drawn true}) (assoc-in [:nodes 2] {:pos [30 15] :elem :O})
                    (m/connect 1 2))]
      (is (= {:exact 1} (count-at (native-binary drawn))))
      (is (some #(str/includes? % "current exact count") (chemdraw/export-warnings drawn))))
    (let [invalid (str/replace (molfile/write-v3000 (with-count {:exact 1})) "SUBST=1" "SUBST=bad")]
      (is (= :substitution-count (:feature (first (:warnings (chemistry/read-mol invalid)))))))
    (is (thrown-with-msg? js/Error #"cannot require six or more" (cdxml/write (with-count {:minimum 6}))))
    (doseq [query [{:maximum 2} {:exact 6} {:exact 3 :maximum 2}]]
      (is (thrown-with-msg? js/Error #"support exact substitution counts from 0 to 5"
                            (chemistry/write-sdf (with-count query)))))
    (is (thrown-with-msg? js/Error #"retain substitution count constraints"
                          (chemistry/write-smiles (with-count {:exact 2}))))))

(deftest hydrogen-count-query-transfer-is-independent-of-label-hydrogens
  (let [count-at #(get-in % [:nodes 1 :hydrogen-query])
        document (assoc m/blank :nodes {1 {:pos [15 15] :elem :C}})
        with-count #(assoc-in document [:nodes 1 :hydrogen-query] %)
        native-binary #(-> % chemdraw/write cdx/write cdx/read chemdraw/read)]
    (doseq [n (range 5)]
      (let [v2 (molfile/write-v2000 (with-count n))
            v3 (molfile/write-v3000 (with-count n))]
        (is (= (str "  " (inc n)) (subs (nth (str/split-lines v2) 4) 42 45)))
        (is (str/includes? v3 (str "HCOUNT=" (if (zero? n) -1 n))))
        (doseq [source [v2 v3]]
          (let [readback (chemistry/read-mol source)
                cleared (update-in readback [:nodes 1] dissoc :hydrogen-query)]
            (is (= n (count-at readback)))
            (is (nil? (get-in readback [:nodes 1 :hydrogen-count])))
            (is (empty? (:warnings readback)))
            (is (nil? (count-at (chemistry/read-mol (chemistry/write-mol cleared)))))))
        (is (= n (count-at (first (molfile/sdf-records (chemistry/write-sdf (with-count n)))))))))
    (let [v2 (str/split-lines (molfile/write-v2000 document))
          line (nth v2 4)
          legacy (str (subs line 0 51) "  1" (subs line 54))
          invalid (str (subs line 0 42) "  6" (subs line 45))]
      (is (= 0 (count-at (chemistry/read-mol (str/join "\n" (assoc v2 4 legacy))))))
      (is (= :hydrogen-query (:feature (first (:warnings (chemistry/read-mol
                                                         (str/join "\n" (assoc v2 4 invalid)))))))))
    (let [native (-> (with-count 0) (assoc-in [:nodes 1 :elem] :N) (assoc-in [:nodes 1 :hydrogen-count] 2))
          xml (cdxml/write native)]
      (is (str/includes? xml "ImplicitHydrogens=\"yes\""))
      (doseq [[readback write-read] [[(cdxml/read xml) #(cdxml/read (cdxml/write %))]
                                     [(native-binary native) native-binary]]]
        (is (= 0 (count-at readback)))
        (is (= 2 (get-in readback [:nodes 1 :hydrogen-count])))
        (is (= 0 (count-at (write-read (assoc-in readback [:nodes 1 :pos] [20 20])))))
        (is (nil? (count-at (write-read (update-in readback [:nodes 1] dissoc :hydrogen-query)))))))
    (is (thrown-with-msg? js/Error #"only support H0" (cdxml/write (with-count 1))))
    (is (thrown-with-msg? js/Error #"retain hydrogen count queries" (chemistry/write-smiles (with-count 0))))))

(deftest reads-h0-from-a-chemdraw-resave
  (let [document (-> (js/Uint8Array. (fs/readFileSync "test/fixtures/native/hydrogen-count-query.cdx"))
                     cdx/read chemdraw/read)
        nodes (filter (comp :hydrogen-query val) (:nodes document))]
    (is (= 17 (count (:bonds document))))
    (is (= [0] (mapv (comp :hydrogen-query val) nodes)))
    (is (= "H0" (get-in (drawing/atom-query-layouts document) [(ffirst nodes) :runs 0 :text])))))

(deftest ctfile-element-lists-have-query-semantics
  (async done
    (let [source (fixture)
          document (chemistry/read-mol source)
          expected #{{:elements [:F :Cl :Br] :exclude? false} {:elements [:N :O] :exclude? true}}
          v3000 (molfile/write-v3000 (chemistry/mol-graph document))
          moved (m/transform-selection document #{} #(mapv + % [10 20]))
          v2000 (chemistry/write-mol moved)
          sdf (chemistry/write-sdf (assoc moved :properties {"Purpose" "Aromatic query"}))]
      (is (empty? (:warnings document)))
      (is (= source (chemistry/write-mol document)))
      (is (str/includes? v3000 "\"NOT [N,O]\""))
      (is (str/includes? v2000 "M  ALS   8  2 T N   O"))
      (is (every? #(= expected (lists (chemistry/read-mol %))) [source v2000 v3000]))
      (let [[row] (molfile/sdf-records sdf)]
        (is (= "Aromatic query" (get-in row [:properties "Purpose"])))
        (is (= expected (lists row))))
      (is (thrown-with-msg? js/Error #"export query atom lists" (chemistry/write-smiles document)))
      (is (thrown-with-msg? js/Error #"Resolve the atom lists" (chemistry/checked-graph document :geometry)))
      (-> (js/Promise.all (into-array (map #(chemistry/with-molecule % (fn [^js molecule] (.get_smarts molecule)))
                                          [source v2000 v3000])))
          (.then (fn [output]
                   (is (apply = (array-seq output)))
                   (is (str/includes? (aget output 0) "[#9,#17,#35]"))
                   (is (str/includes? (aget output 0) "[!#7&!#8]"))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest older-atom-list-blocks-and-unsupported-constraints
  (let [source (fixture)
        legacy (-> source
                   (str/replace "  8  8  0" "  8  8  2")
                   (str/replace #"(?m)^M  ALS.*\n" "")
                   (str/replace "M  END" "  7 F    3   9  17  35\n  8 T    2   7   8\nM  END"))
        unsupported (chemistry/read-mol (str/replace source "Cl  Br" "Cl  Zzz"))
        other-query (chemistry/read-mol (str/replace source "M  END" "M  LIN  1   7   2   6   1\nM  END"))
        auto-v3000 (molfile/write
                    (assoc-in (chemistry/read-mol source) [:nodes 7 :element-list :elements]
                              (subvec atoms/elements 1 31)))]
    (is (= (lists (chemistry/read-mol source)) (lists (chemistry/read-mol legacy))))
    (is (= 30 (count (get-in (molfile/read auto-v3000) [:nodes 7 :element-list :elements]))))
    (is (every? #(<= (count %) 80) (rest (str/split-lines auto-v3000))))
    (is (= :v3000 (:mol-version (molfile/read auto-v3000))))
    (is (= #{[:nodes 7]} (:items (first (:warnings unsupported)))))
    (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol unsupported)))
    (is (thrown-with-msg? js/Error #"unsupported MOL" (chemistry/write-mol other-query)))))

(deftest native-atom-list-properties-are-editable
  (let [source (str "<CDXML><page id=\"1\"><fragment id=\"2\"><n id=\"3\" p=\"40 40\"/>"
                    "<n id=\"4\" p=\"54.4 40\" NodeType=\"ElementList\" ElementList=\"NOT 9 17 35\"/>"
                    "<b id=\"5\" B=\"3\" E=\"4\"/></fragment></page></CDXML>")
        document (cdxml/read source)
        original (get-in document [:nodes 4])
        edited (m/edit-atom document 4 (atoms/update-node original (atoms/parse-label "[N,O,S]")))
        resolved (m/edit-atom edited 4 (atoms/choose-element (get-in edited [:nodes 4]) :F))
        tree (chemdraw/write edited)
        bytes (:properties (first (filter #(= 4 (:id %)) (tree-seq :children :children tree))))
        binary (-> tree cdx/write cdx/read chemdraw/read)
        mixed-query (cdxml/read (str/replace source "NOT 9 17 35\"" "NOT 9 17 35\" GenericList=\"A\""))
        malformed-source (str/replace source "NOT 9 17 35" "NOT ???")
        malformed (cdxml/read malformed-source)
        corrected (m/edit-atom malformed 4 (atoms/choose-element (get-in malformed [:nodes 4]) :O))]
    (is (empty? (:warnings document)))
    (is (= "NOT [F,Cl,Br]" (:label (atoms/fields original)) (:text (first (drawing/atom-runs document 4)))))
    (is (= [3 0 7 0 8 0 16 0] (bytes 0x403)))
    (is (= #{(atoms/element-list [:N :O :S] false)}
           (lists binary) (lists (cdxml/read (cdxml/write edited))) (lists (svg/read (svg/write edited)))))
    (is (= [253 255 9 0 17 0 35 0] (cdx/element-list {:numbers [9 17 35] :exclude? true})))
    (is (not (str/includes? (cdxml/write resolved) "ElementList")))
    (is (= :F (get-in (cdxml/read (cdxml/write resolved)) [:nodes 4 :elem])))
    (is (some #(= :atom-query (:feature %)) (:warnings mixed-query)))
    (is (thrown-with-msg? js/Error #"discard unsupported source chemistry" (chemistry/write-mol mixed-query)))
    (is (= malformed-source (cdxml/write malformed)))
    (is (some :chemical? (:warnings malformed)))
    (is (not (str/includes? (cdxml/write corrected) "ElementList")))))

(deftest browser-query-survives-both-chemdraw-resaves
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/atom-lists-edited.cdxml" "utf8"))
        xml (cdxml/read (fs/readFileSync "test/fixtures/native/atom-lists-resaved.cdxml" "utf8"))
        binary (-> (fs/readFileSync "test/fixtures/native/atom-lists-resaved.cdx") cdx/read chemdraw/read)
        coords #(map :pos (vals (into (sorted-map) (:nodes %))))]
    (is (= #{{:elements [:F :Cl :Br] :exclude? true} {:elements [:N :O :S] :exclude? false}}
           (lists source) (lists xml) (lists binary)))
    (is (= (coords source) (coords binary)))
    (doseq [reopened [xml binary]]
      (is (= 8 (count (:nodes reopened)) (count (:bonds reopened))))
      (is (not-any? :chemical? (:warnings reopened)))
      (is (every? #(< (abs %) 0.005) (map - (mapcat identity (coords source)) (mapcat identity (coords reopened)))))
      (is (= (lists reopened) (lists (chemistry/read-mol (chemistry/write-mol reopened))))))))

(deftest generic-list-binary-and-xml-use-the-native-signed-count-and-lengths
  (let [entry (schema/by-name "GenericList")]
    (doseq [[prefix n] [["" 3] ["NOT " 253]]]
      (let [data [n (if (= n 3) 0 255) 3 0 0 0 82 3 0 0 0 88 3 0 0 0 65]]
        (is (= data (schema/encode entry (str prefix "R X A"))))
        (is (= (str prefix "R X A") (schema/decode entry data 65001)))
        (is (nil? (cdx-text/read-generic-list (pop data))))
        (is (nil? (cdx-text/read-generic-list (conj data 0))))))))

(deftest mixed-generic-atom-lists-stay-editable-through-native-and-svg-reopens
  (let [source (fn [attrs]
                 (str "<CDXML><page id=\"1\"><fragment id=\"2\"><n id=\"3\" p=\"40 40\"/>"
                      "<n id=\"4\" p=\"54.4 40\" " attrs "/>"
                      "<b id=\"5\" B=\"3\" E=\"4\"/></fragment></page></CDXML>"))
        node #(get-in % [:nodes 4])
        read-binary #(-> % chemdraw/write cdx/write cdx/read chemdraw/read)
        edit (fn [doc text] (m/edit-atom doc 4 (atoms/update-node (node doc) (atoms/parse-label text))))
        document (cdxml/read (source "NodeType=\"ElementList\" ElementList=\"NOT 9 17\" GenericList=\"NOT X A\""))
        with-label (cdxml/read (str/replace (source "NodeType=\"ElementList\" GenericList=\"X\"")
                                           "GenericList=\"X\"/>" "GenericList=\"X\"><t><s>[X]</s></t></n>"))
        relabelled (m/edit-atom with-label 4 (atoms/update-node (node with-label)
                                                              {:label nil :element-list (:element-list (node with-label))}))
        corrected (edit document "[@Ac]")
        resolved (edit corrected "[Cl,Br]")]
    (is (= {:elements [:F :Cl] :generic-names ["X" "A"] :exclude? true} (:element-list (node document))))
    (is (= "NOT [F,Cl,X,A]" (:label (atoms/fields (node document))) (:text (first (drawing/atom-runs document 4)))))
    (is (= "[@Ac]" (:label (atoms/fields (node corrected)))))
    (doseq [doc [(m/transform-selection document #{[:nodes 4]} #(mapv + % [10 20])) relabelled corrected resolved]
            reopen [read-binary #(cdxml/read (cdxml/write %)) #(svg/read (svg/write %))]
            :let [readback (reopen doc)]]
      (is (= (lists doc) (lists readback)))
      (is (empty? (:warnings readback))))
    (is (str/includes? (cdxml/write corrected) "GenericList=\"Ac\""))
    (is (not (str/includes? (cdxml/write corrected) "ElementList=\"")))
    (is (not (str/includes? (cdxml/write resolved) "GenericList=")))
    (doseq [write [molfile/write-v2000 molfile/write-v3000 chemistry/write-mol chemistry/write-sdf chemistry/write-smiles]]
      (is (thrown-with-msg? js/Error #"retain generic groups" (write document))))
    (doseq [attrs ["ElementList=\"9 999\" GenericList=\"X\""
                   "ElementList=\"NOT 9\" GenericList=\"X\""
                   "ElementList=\"9\" GenericList=\"NOT ???\""]]
      (let [xml (source (str "NodeType=\"ElementList\" " attrs))
            doc (cdxml/read xml)]
        (is (nil? (:element-list (node doc))))
        (is (some #(= :atom-query (:feature %)) (:warnings doc)))
        (is (= xml (cdxml/write doc)))
        (is (not (str/includes? (cdxml/write (edit doc "Cl")) "GenericList=")))))))

(deftest element-list-nicknames-keep-their-label-and-alternatives
  (let [doc (cdxml/read (str "<CDXML><page id=\"1\"><fragment id=\"2\"><n id=\"3\" p=\"40 40\"/>"
                            "<n id=\"4\" p=\"54.4 40\" NodeType=\"ElementListNickname\" "
                            "ElementList=\"9 17\" GenericList=\"X\"><t><s>HAL</s></t></n>"
                            "<b id=\"5\" B=\"3\" E=\"4\"/></fragment></page></CDXML>"))
        moved (m/transform-selection doc #{[:nodes 4]} #(mapv + % [7 2]))
        xml (cdxml/read (cdxml/write moved))
        binary (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)]
    (doseq [copy [doc xml binary]]
      (is (empty? (:warnings copy)))
      (is (= {:elements [:F :Cl] :generic-names ["X"] :exclude? false :nickname? true}
             (get-in copy [:nodes 4 :element-list])))
      (is (= "HAL" (:text (first (drawing/atom-runs copy 4))))))))

(deftest mixed-generic-atom-list-survives-both-chemdraw-resaves
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/mixed-generic-atom-list.cdxml" "utf8"))
        native "test/fixtures/native/mixed-generic-atom-list"
        xml (cdxml/read (fs/readFileSync (str native ".cdxml") "utf8"))
        binary (-> (fs/readFileSync (str native ".cdx")) cdx/read chemdraw/read)
        position (fn [doc] (some (fn [[_ node]] (when (:element-list node) (:pos node))) (:nodes doc)))]
    (is (= #{{:elements [:F :Cl] :generic-names ["X"] :exclude? true}}
           (lists source) (lists xml) (lists binary)))
    (doseq [doc [xml binary]]
      (is (= 7 (count (:nodes doc)) (count (:bonds doc))))
      (is (not-any? #(= :unsupported-chemistry (:kind %)) (:warnings doc)))
      (is (every? #(< (abs %) 0.0051) (map - (position source) (position doc)))))))

(deftest mol-reads-generic-atom-lists-written-by-chemdraw
  (doseq [version ["v2000" "v3000"]]
    (let [source (fs/readFileSync (str "test/fixtures/native/generic-atom-lists-" version ".mol") "utf8")
          doc (chemistry/read-mol source)
          query #(get-in doc [:nodes % :element-list])]
      (is (= 7 (count (:bonds doc))))
      (is (= (mapv #(atoms/element-list [] [%] false) ["A" "Q" "X"])
             (mapv query [2 4 8])))
      (is (= (atoms/element-list [:O] ["X"] false) (query 10)))
      (is (= (atoms/element-list [:F] ["X"] false) (query 12)))
      (is (= (atoms/element-list [:C] false) (query 14)))
      ;; This ChemDraw export omitted the generic metal condition and left a bare L.
      (is (= #{[:nodes 6]} (:items (first (:warnings doc)))))
      (is (nil? (query 6))))))

(deftest standalone-ctfile-classes-reopen-as-native-nicknames
  (let [doc (cdxml/read (fs/readFileSync "test/fixtures/native/generic-singletons-from-mol.cdxml" "utf8"))
        names (fn [document]
                (into #{} (keep (comp atoms/ctfile-generic-atom :element-list)) (vals (:nodes document))))
        shifted (m/transform-selection doc #{} #(mapv + % [8 3]))
        native-xml (cdxml/write shifted)
        binary (-> shifted chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= #{"A" "M" "Q" "X"} (names doc) (names (cdxml/read native-xml)) (names binary)))
    (is (= [96 117] (sort (keep #(when (> (count (:elements %)) 1) (count (:elements %))) (lists doc)))))
    (is (str/includes? native-xml "GenericNickname=\"M\""))
    (is (not-any? #(= :unsupported-chemistry (:kind %)) (:warnings doc)))))

(deftest chemdraw-retains-the-element-set-of-a-mixed-query-sdf
  (let [doc (cdxml/read (fs/readFileSync "test/fixtures/native/mixed-generic-list-from-sdf.cdxml" "utf8"))
        queries (lists doc)
        query (first queries)]
    (is (= 7 (count (:nodes doc)) (count (:bonds doc))))
    (is (= 1 (count queries)))
    (is (false? (:exclude? query)))
    (is (= (disj atoms/element-set :F :Cl :Br :I :At) (set (:elements query))))))

(deftest chemdraw-retains-both-ordinary-element-lists-from-sdf
  (let [doc (cdxml/read (fs/readFileSync "test/fixtures/native/element-lists-from-sdf.cdxml" "utf8"))]
    (is (= 8 (count (:nodes doc)) (count (:bonds doc))))
    (is (= #{{:elements [:N :O :S] :exclude? false}
             (atoms/element-list (remove #{:F :Cl :Br} (rest atoms/elements)) false)}
           (lists doc)))
    (is (not-any? #(= :unsupported-chemistry (:kind %)) (:warnings doc)))))

(deftest mol-and-sdf-export-single-and-mixed-generic-classes
  (async done
    (let [document (fn [label properties]
                     (-> (assoc m/blank :nodes {1 {:elem :C :pos [30 50]}
                                                 2 (merge (atoms/parse-label label) {:pos [44.4 50]} properties)})
                         (m/connect 1 2)))
          variants (for [format [:mol :sdf]
                         [label properties] [["[M]" {}] ["[O,X]" {}] ["NOT [O,X]" {:charge 1 :isotope 13}]]
                         :let [doc (document label properties)]]
                     (-> (chemistry/export-ctfile doc format)
                         (.then (fn [{:keys [text warnings]}]
                                  (let [parsed (if (= :mol format) (molfile/read text) (first (molfile/sdf-records text)))
                                        {:keys [element-list charge isotope]} (get-in parsed [:nodes 2])
                                        selected (set (:elements element-list))]
                                    (case label
                                      "[M]" (do (is (= "M" (atoms/ctfile-generic-atom element-list)))
                                                (is (empty? warnings)))
                                      "[O,X]" (is (= #{:O :F :Cl :Br :I :At} selected))
                                      (do (is (= (disj atoms/element-set :O :F :Cl :Br :I :At) selected))
                                          (is (false? (:exclude? element-list)))
                                          (is (= [1 13] [charge isotope]))))
                                    (when-not (= "[M]" label)
                                      (is (some #(str/includes? % "equivalent element lists") warnings)))
                                    (is (= 1 (count (:bonds parsed))))
                                    (chemistry/with-molecule (molfile/write parsed)
                                      (fn [^js molecule]
                                        (is (str/includes? (.get_smarts molecule) (if (= "[M]" label) "!#6" "#"))))))))))
          rejects (for [[label kind] [["[C,R]" :generic-atom-list] ["NOT [A,H]" :empty-atom-list]]]
                    (-> (chemistry/export-ctfile (document label {}) :mol)
                        (.then #(is false (str "An unrepresentable list was exported: " (:text %)))
                               #(is (= kind (:kind (ex-data %)))))))]
      (-> (js/Promise.all (into-array (concat variants rejects)))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))

(deftest sdf-chooses-the-connection-table-format-per-record
  (async done
    (let [query (assoc (chemistry/read-mol (fixture)) :properties {"Sample" "Query"})
          alias (assoc m/blank :name "Alias" :properties {"Sample" "Alias"}
                      :nodes {1 {:elem :O :pos [0 0] :mol-alias "site B"}})
          drawing (chemistry/combine-records [query alias])]
      (-> (chemistry/export-ctfile drawing :sdf)
          (.then (fn [{:keys [text warnings]}]
                   (let [[query alias :as records] (molfile/sdf-records text)]
                     (is (= ["Query" "Alias"] (mapv #(get-in % [:properties "Sample"]) records)))
                     (is (str/includes? (get-in query [:mol-source :text]) "V3000"))
                     (is (str/includes? (get-in alias [:mol-source :text]) "V2000"))
                     (is (= "site B" (get-in alias [:nodes 1 :mol-alias])))
                     (is (not-any? #(str/includes? % "ChemDraw 18 may display") warnings)))))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))

(deftest export-element-lists-with-their-queries-and-isotopes
  (async done
    (let [source (fixture)
          original (chemistry/read-mol source)
          edited (-> original
                     (assoc-in [:nodes 1 :mass-difference] 1)
                     (assoc-in [:nodes 8 :hydrogen-query] 0))
          expected #{{:elements [:F :Cl :Br] :exclude? false}
                     (atoms/element-list (remove #{:N :O} (rest atoms/elements)) false)}
          alias (assoc-in edited [:nodes 2 :mol-alias] "site B")
          outcomes (for [format [:mol :sdf]]
                     (-> (chemistry/export-ctfile edited format)
                         (.then (fn [{:keys [text warnings]}]
                                  (let [mol (first (str/split text #"\$\$\$\$"))
                                        doc (molfile/read mol)]
                                    (is (str/includes? text "V3000"))
                                    (is (= expected (lists doc)))
                                    (is (= 8 (count (:bonds doc))))
                                    (is (= 13 (get-in doc [:nodes 1 :isotope])))
                                    (is (= 0 (get-in doc [:nodes 8 :hydrogen-query])))
                                    (is (some #(str/includes? % "equivalent lists of allowed elements") warnings))
                                    (chemistry/with-molecule mol
                                      (fn [^js molecule]
                                        (is (str/includes? (.get_smarts molecule) "[#9,#17,#35]")))))))))]
      (-> (js/Promise.all
           (into-array
            (concat outcomes
                    [(-> (chemistry/export-ctfile original :mol)
                         (.then #(is (= source (:text %)))))
                     (-> (chemistry/export-ctfile alias :mol)
                         (.then (fn [{:keys [text warnings]}]
                                  (let [doc (molfile/read text)]
                                    (is (str/includes? text "V2000"))
                                    (is (= (lists edited) (lists doc)))
                                    (is (= "site B" (get-in doc [:nodes 2 :mol-alias])))
                                    (is (some #(str/includes? % "ChemDraw 18 may display") warnings))))))
                     (-> (chemistry/export-ctfile
                          (assoc-in edited [:nodes 8 :element-list] (atoms/element-list (rest atoms/elements) true))
                          :mol)
                         (.then #(is false (str "An empty list was exported: " (:text %)))
                                #(is (= :empty-atom-list (:kind (ex-data %))))))])))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))
