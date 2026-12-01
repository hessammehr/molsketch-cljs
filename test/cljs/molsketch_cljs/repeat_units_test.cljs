(ns molsketch-cljs.repeat-units-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.repeat-units :as repeat-units]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(def chain
  (assoc m/blank :nodes {1 {:pos [48 72]} 2 {:pos [60.47 64.8]} 3 {:pos [72.94 72]} 4 {:pos [85.41 64.8]}}
                 :bonds {5 {:nodes #{1 2} :ends [1 2]} 6 {:nodes #{2 3} :ends [2 3]} 7 {:nodes #{3 4} :ends [3 4]}}))

(def unit #{[:nodes 2] [:nodes 3]})

(deftest repeat-preview-uses-the-selected-chain-and-a-single-history-entry
  (let [state (assoc (editor/create chain) :selection unit)
        draft (-> state editor/begin-repeat (editor/preview-repeat {:shape :curly :label "n₁"}))
        invalid (editor/preview-repeat draft {:label " "})
        preview (editor/document draft)
        applied (editor/apply-repeat draft)]
    (is (= chain (get-in draft [:history :present]) (editor/document (editor/cancel draft))))
    (is (= chain (editor/document invalid)))
    (is (= invalid (editor/apply-repeat invalid)))
    (is (= [:curly :curly] (mapv :bracket-type (vals (:objects preview)))))
    (is (= [5 7] (mapv #(get-in preview [:objects % :bracket-crossings 0 0 1]) [8 9])))
    (is (= chain (editor/document (editor/undo applied))))
    (is (= preview (editor/document (editor/redo (editor/undo applied)))))
    (is (thrown-with-msg? js/Error #"at least two bonds leaving" (repeat-units/create chain #{[:nodes 1]} :square "n")))))

(deftest new-repeat-units-reopen-with-their-external-bond-links
  (let [document (repeat-units/create chain unit :square "n₁")
        [copied _ ids] (m/append-document document document [0 60])
        native-tree (chemdraw/write copied)
        members [[2 3 6] (mapv ids [[:nodes 2] [:nodes 3] [:bonds 6]])]
        crossings [[[5 2] [7 3]] (mapv #(mapv ids %) [[[:bonds 5] [:nodes 2]] [[:bonds 7] [:nodes 3]]])]
        groups #(filter (fn [object] (= 0x8017 (:tag object))) (source/objects %))]
    (is (= document (-> document svg/write svg/read)))
    (is (empty? (cdxml/export-warnings document)))
    (is (empty? (chemdraw/export-warnings document)))
    (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/require-chemical-graph document)))
    (doseq [restored [(cdxml/read (cdxml/write copied)) (-> native-tree cdx/write cdx/read chemdraw/read)]
            :let [tree (chemdraw/write restored) units (groups tree)]]
      (is (= 4 (count (:objects restored))))
      (is (every? #(= "n₁" (:repeat-label %)) (vals (:objects restored))))
      (is (= members (mapv source/bracket-members units)))
      (is (= crossings (mapv #(mapv (fn [attachment] (vec (source/references (first (:children attachment))))) (:children %)) units)))
      (is (= 4 (count (source/bracket-graphics tree)))))
    (let [cut (m/selected-document document unit)]
      (is (empty? (:objects cut)))
      (is (empty? (groups (chemdraw/write cut))))
      (is (seq (cdxml/export-warnings cut)))
      (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/require-chemical-graph cut))))
    (let [[extra id] (m/add-atom document [60 46])
          branched (-> extra (m/connect 2 id) m/retain-brackets)]
      (is (empty? (:objects branched)))
      (is (empty? (groups (chemdraw/write branched))))
      (is (seq (cdxml/export-warnings branched))))))

(def branched
  (assoc m/blank
         :nodes {1 {:pos [36 104.8]} 2 {:pos [36 119.2]} 3 {:pos [48.47 112]}
                 4 {:pos [60.94 104.8] :elem :O} 5 {:pos [73.41 112]}}
         :bonds {6 {:nodes #{1 3}} 7 {:nodes #{2 3}} 8 {:nodes #{3 4}} 9 {:nodes #{4 5}}}))

(def four-exits
  (assoc m/blank
         :nodes {1 {:pos [38 62]} 2 {:pos [38 76.4]} 3 {:pos [50.47 69.2]}
                 4 {:pos [62.94 76.4]} 5 {:pos [75.41 69.2]} 6 {:pos [75.41 83.6]}}
         :bonds {7 {:nodes #{1 3}} 8 {:nodes #{2 3}} 9 {:nodes #{3 4}}
                 10 {:nodes #{4 5}} 11 {:nodes #{4 6}}}))

(def branch-unit #{[:nodes 3] [:nodes 4]})

(defn crossing-counts [document]
  (sort (map (comp count m/bracket-crossings) (filter :bracket-peers (vals (:objects document))))))

(deftest preview-and-apply-a-branched-repeat
  (doseq [[base expected] [[branched [1 2]]
                           [(m/transform-selection four-exits #{} #(v/rotate-degrees % 58)) [2 2]]]
          shape [:square :round :curly]]
    (let [state (assoc (editor/create base) :selection branch-unit)
          draft (-> state editor/begin-repeat (editor/preview-repeat {:shape shape :label "nᵦ"}))
          drawing (editor/document draft)
          applied (editor/apply-repeat draft)
          imported (cdxml/read (cdxml/write drawing))
          binary (-> drawing chemdraw/write cdx/write cdx/read chemdraw/read)
          restored (-> drawing svg/write svg/read)]
      (is (= expected (crossing-counts drawing) (crossing-counts imported) (crossing-counts binary)))
      (is (= (m/crossing-bonds base #{3 4})
             (into {} (map (fn [[[_ bond] [_ inner]]] [bond inner]))
                   (mapcat m/bracket-crossings (vals (:objects drawing))))))
      (is (= #{shape} (set (map :bracket-type (vals (:objects drawing))))))
      (is (= drawing restored (editor/document applied)))
      (is (= base (editor/document (editor/cancel draft)) (editor/document (editor/undo applied))))
      (is (= drawing (editor/document (editor/redo (editor/undo applied)))))
      (is (empty? (chemdraw/export-warnings drawing)))
      (is (thrown-with-msg? js/Error #"bracketed chemistry" (chemistry/require-chemical-graph drawing))))))

(deftest native-branch-links-follow-copy-and-topology
  (let [authored (repeat-units/create branched branch-unit :square "n")
        opened (cdxml/read (cdxml/write authored))
        original (mapv m/bracket-crossings (map val (sort-by key (:objects opened))))
        [combined _ ids] (m/append-document opened opened [100 0])
        moved (m/transform-selection combined #{} #(v/translate % [14 27]))
        reopened (-> moved chemdraw/write cdx/write cdx/read chemdraw/read)
        repeats (filter #(= 0x8017 (:tag %)) (source/objects (chemdraw/write reopened)))
        [one two] (sort-by :id repeats)
        crossings (fn [group]
                    (mapv #(mapv (comp vec source/references) (:children %)) (:children group)))
        expected [[[6 3] [7 3]] [[9 4]]]
        copy-expected (mapv (fn [links]
                              (mapv (fn [[bond atom]] [(ids [:bonds bond]) (ids [:nodes atom])]) links)) expected)
        broken (m/delete-selection opened #{[:bonds 6]})
        cut (m/selected-document opened branch-unit)]
    (is (= [[[:bonds 6] [:nodes 3]] [[:bonds 7] [:nodes 3]]] (first original)))
    (is (= [1 1 2 2] (crossing-counts reopened)))
    (is (= expected (crossings one)))
    (is (= copy-expected (crossings two)))
    (is (every? #(and (empty? (:objects %)) (seq (chemdraw/export-warnings %))) [broken cut]))))

(deftest legacy-single-crossing-drawings-still-write-and-copy
  (let [document (repeat-units/create chain unit :square "n")
        legacy (update document :objects update-vals #(-> % (assoc :bracket-crossing (first (:bracket-crossings %)))
                                                            (dissoc :bracket-crossings)))
        [copied] (m/append-document legacy legacy [45 0])]
    (is (= [1 1] (crossing-counts (cdxml/read (cdxml/write legacy)))))
    (is (= [1 1 1 1] (crossing-counts (cdxml/read (cdxml/write copied)))))
    (is (= legacy (-> legacy svg/write svg/read)))))

(deftest revising-a-native-repeat-retains-its-members-and-attachments
  (let [authored (repeat-units/create branched branch-unit :square "n")
        xml (str/replace-first (cdxml/write authored) "<bracketedgroup "
                               "<bracketedgroup fixtureAnnotation=\"retained\" ")
        opened (cdxml/read xml)
        group (fn [document]
                (first (filter #(= 0x8017 (:tag %)) (source/objects (chemdraw/write document)))))
        state (assoc (editor/create opened) :selection branch-unit)
        draft (editor/begin-repeat state)
        editing (editor/preview-repeat draft {:shape :round :label "m₂" :connectivity :head-to-head})
        applied (editor/apply-repeat editing)
        changed (editor/document applied)
        re-xml (cdxml/write changed)]
    (is (get-in draft [:repeat-edit :editing?]))
    (is (= opened (editor/document draft) (editor/document (editor/cancel editing))))
    (is (= (:history state) (:history (editor/apply-repeat draft))))
    (is (= "Repeat unit updated" (:message applied)))
    (is (= opened (editor/document (editor/undo applied))))
    (is (= changed (editor/document (editor/redo (editor/undo applied)))))
    (is (= (:nodes opened) (:nodes changed)))
    (is (= (:bonds opened) (:bonds changed)))
    (is (= (select-keys (group opened) [:id :children]) (select-keys (group changed) [:id :children])))
    (is (= (source/bracket-members (group opened)) (source/bracket-members (group changed))))
    (is (str/includes? re-xml "fixtureAnnotation=\"retained\""))
    (doseq [restored [(cdxml/read re-xml) (-> changed chemdraw/write cdx/write cdx/read chemdraw/read)
                      (-> changed svg/write svg/read)]]
      (is (= [1 2] (crossing-counts restored)))
      (is (every? #(= [:round "m₂" :head-to-head]
                      ((juxt :bracket-type :repeat-label :repeat-connectivity) %)) (vals (:objects restored)))))))

(deftest repeat-command-edits-a-bracket-without-resetting-omitted-options
  (let [created (:document (agent/execute {:document chain :selection unit}
                                         {:op "repeat-unit" :shape "round" :connectivity "either"}))
        mark-id (apply min (keys (:objects created)))
        edited (:document (agent/execute {:document created :selection #{}}
                                         {:op "repeat-unit" :items [["objects" mark-id]] :label "k"}))
        opaque (update created :objects update-vals #(dissoc % :bracket-crossings))]
    (is (= (keys (:objects created)) (keys (:objects edited))))
    (is (every? #(= [:round "k" :either] ((juxt :bracket-type :repeat-label :repeat-connectivity) %))
                (vals (:objects edited))))
    (is (thrown-with-msg? js/Error #"unsupported native annotations"
                          (repeat-units/save opaque unit {:label "k"})))))

(deftest repeat-removal-command-preserves-chemistry-and-other-annotations
  (let [input (fs/readFileSync "test/fixtures/native/annotated-repeat-unit.cdxml" "utf8")
        document (cdxml/read input)
        [id mark] (first (filter #(= "m" (:repeat-label (second %))) (:objects document)))
        [other _] (first (filter #(= "n" (:repeat-label (second %))) (:objects document)))
        interior (mapv #(vector "nodes" %) (sort (repeat-units/inside-atoms mark)))
        selection #{[:objects id] [:objects other]}
        context {:document document :selection selection}
        command {:op "remove-repeat-unit" :items interior}
        result (agent/execute context command)
        removed (:document result)]
    (is (= removed (:document (agent/execute context (assoc command :items [["objects" id]])))))
    (is (= removed (-> (editor/create document)
                       (assoc :selection #{[:objects id]})
                       editor/remove-repeat
                       editor/document)))
    (is (= (select-keys document [:nodes :bonds]) (select-keys removed [:nodes :bonds])))
    (is (= (apply dissoc (:objects document) (:bracket-peers mark)) (:objects removed)))
    (is (= #{[:objects other]} (:selection result)))
    (is (thrown-with-msg? js/Error #"single repeat unit"
                          (agent/execute context {:op "remove-repeat-unit"})))
    (is (thrown-with-msg? js/Error #"existing repeat unit"
                          (agent/execute {:document chain :selection unit} {:op "remove-repeat-unit"})))))

(deftest whole-molecule-selection-only-resolves-an-unambiguous-repeat
  (let [authored (repeat-units/create chain unit :square "n")
        whole (m/molecular-items authored (set (keys (:nodes authored))))
        removed (repeat-units/remove-unit authored whole)
        [copied _ ids] (m/append-document authored authored [70 0])
        connected (m/connect copied 4 (ids [:nodes 1]))
        both (m/molecular-items connected (set (keys (:nodes connected))))]
    (is (= :edit (repeat-units/selection-mode authored whole)))
    (is (= 1 (count (repeat-units/removable-units authored whole))))
    (is (= chain (dissoc removed :warnings)))
    (is (empty? (:warnings removed)))
    (is (= (:nodes chain) (:nodes (chemistry/require-chemical-graph removed))))
    (is (nil? (repeat-units/selection-mode connected both)))
    (is (nil? (repeat-units/removable-units connected both)))
    (is (thrown-with-msg? js/Error #"single repeat unit" (repeat-units/remove-unit connected both)))))

(deftest removed-native-repeats-stay-removed-after-svg-reopen
  (let [opened (cdxml/read (fs/readFileSync "test/fixtures/native/annotated-repeat-unit.cdxml" "utf8"))
        ids (map (comp ffirst val) (group-by (comp :bracket-peers val) (:objects opened)))
        removed (reduce (fn [document id] (repeat-units/remove-unit document #{[:objects id]})) opened ids)
        ;; Preserve a warning for a separate source group with no rendered marks.
        opaque-warning {:kind :unsupported-chemistry :feature :bracketed-group :unrendered-brackets? true}
        restored (-> removed (update :warnings conj opaque-warning) svg/write svg/read)]
    (is (= (select-keys opened [:nodes :bonds]) (select-keys restored [:nodes :bonds])))
    (is (empty? (:objects restored)))
    (is (= [opaque-warning] (filter #(= :bracketed-group (:feature %)) (:warnings restored))))))

(deftest a-label-only-edit-keeps-mixed-bracket-shapes
  (let [square (repeat-units/create chain unit :square "n")
        round (repeat-units/create chain unit :round "n")
        mixed (assoc-in square [:objects 9] (get-in round [:objects 9]))
        revised (repeat-units/save mixed unit {:label "m"})]
    (is (= (update mixed :objects update-vals #(assoc % :repeat-label "m")) revised))))

(deftest editing-a-native-resaved-repeat-updates-the-visible-label-and-pattern
  (let [input (fs/readFileSync "test/fixtures/native/repeat-units-roundtrip.cdxml" "utf8")
        document (cdxml/read input)
        edited (repeat-units/save document #{[:objects 22]} {:label "k" :connectivity :head-to-tail})
        xml (cdxml/write edited)
        crossings #(update-vals (:objects %) m/bracket-crossings)
        binary (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]
    (is (= input (cdxml/write document)))
    (is (= [1 1 1 2] (crossing-counts document)))
    (is (= :head-to-head (get-in document [:objects 22 :repeat-connectivity])))
    (is (str/includes? input "Name=\"polymerrepeat\""))
    (is (not (str/includes? xml "polymerrepeat")))
    (is (= 2 (count (re-seq #"Name=\"bracketusage\"" xml))))
    (is (str/includes? xml ">k</s>"))
    (doseq [reopened [(cdxml/read xml) binary]]
      (is (= "k" (get-in reopened [:objects 22 :repeat-label])))
      (is (= :head-to-tail (get-in reopened [:objects 22 :repeat-connectivity])))
      (is (= (crossings document) (crossings reopened))))))
